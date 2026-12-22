module Domain.Action.UI.PersonDefaultEmergencyContact
  ( getDriverPersonDefaultEmergencyContacts,
    putDriverPersonDefaultEmergencyContacts,
  )
where

import qualified API.Types.UI.PersonDefaultEmergencyContact as API
import qualified Domain.Action.UI.Person as DAPerson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import Domain.Types.TranslationKeys (DriverPushKey (DriverPush_Safety_EmergencyContactAdded))
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions (runInReplica)
import Kernel.External.Encryption (decrypt, encrypt, getDbHash)
import qualified Kernel.External.Notification as Notification
import Kernel.Prelude (UTCTime)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Id (cast)
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EncFlow, EsqDBFlow, MonadFlow, fork, fromMaybeM, getCurrentTime, logError, logInfo, logWarning, withTryCatch)
import qualified Safety.Domain.Action.UI.PersonDefaultEmergencyNumber as LibPDEN
import qualified Safety.Domain.Types.PersonDefaultEmergencyNumber as SafetyPDEN
import qualified Safety.Storage.Queries.PersonDefaultEmergencyNumber as LibQPDEN
import qualified Safety.Storage.Queries.SafetySettings as QSafetySettings
import qualified Safety.Storage.Queries.SafetySettingsExtra as Lib
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified SharedLogic.PersonDefaultEmergencyNumber as SPDEN
import Storage.Beam.Sos ()
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PersonExtra as QPersonExtra
import Tools.Error

getDriverPersonDefaultEmergencyContacts ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Environment.Flow [API.PersonDefaultEmergencyContact]
  )
getDriverPersonDefaultEmergencyContacts (mbPersonId, _, _) = do
  personId <- mbPersonId & fromMaybeM (PersonDoesNotExist "No person found")
  LibPDEN.getEmergencyContacts
    (runInReplica . LibQPDEN.findAllByPersonId . cast)
    decrypt
    toAPIContact
    personId
  where
    toAPIContact :: SafetyPDEN.DecryptedPersonDefaultEmergencyNumber -> API.PersonDefaultEmergencyContact
    toAPIContact pden =
      API.PersonDefaultEmergencyContact
        { name = pden.name,
          mobileCountryCode = pden.mobileCountryCode,
          mobileNumber = pden.mobileNumber,
          priority = pden.priority,
          contactPersonId = cast <$> pden.contactPersonId,
          merchantId = cast <$> pden.merchantId,
          enableForFollowing = pden.enableForFollowing,
          enableForShareRide = pden.enableForShareRide,
          shareTripWithEmergencyContactOption = pden.shareTripWithEmergencyContactOption
        }

putDriverPersonDefaultEmergencyContacts ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.UpdatePersonDefaultEmergencyContactsReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
putDriverPersonDefaultEmergencyContacts (mbPersonId, merchantId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonDoesNotExist "No person found")
  now <- getCurrentTime
  -- Read before the save to tell newly added contacts apart; a failure here must not fail the save, it only skips
  -- the notifications (an empty list would re-notify every saved contact).
  previousContactsResult <- withTryCatch "findPreviousEmergencyContacts" $ LibQPDEN.findAllByPersonId (cast personId)
  LibPDEN.putEmergencyContacts
    personId
    req.emergencyContacts
    (buildPersonDefaultEmergencyNumber now personId merchantId)
    (LibQPDEN.replaceAll . cast)
    (\pid -> Lib.findSafetySettingsWithFallback (cast pid) (Lib.getDefaultSafetySettings (cast pid) Nothing))
    QSafetySettings.updateByPrimaryKey
    SafetyPDEN.shareTripWithEmergencyContactOption
  case previousContactsResult of
    Left err -> logError $ "Failed to read previous emergency contacts of driver " <> personId.getId <> ", skipping emergency contact added notifications: " <> show err
    Right previousContacts ->
      fork "Send Emergency Contact Added Notifications" $
        sendEmergencyContactAddedNotifications personId merchantId previousContacts req.emergencyContacts
  pure Kernel.Types.APISuccess.Success
  where
    buildPersonDefaultEmergencyNumber ::
      (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
      UTCTime ->
      Kernel.Types.Id.Id Domain.Types.Person.Person ->
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
      API.PersonDefaultEmergencyContact ->
      m SafetyPDEN.PersonDefaultEmergencyNumber
    buildPersonDefaultEmergencyNumber now personId mId apiContact = do
      encMobile <- encrypt apiContact.mobileNumber
      mobileNumberHash <- getDbHash apiContact.mobileNumber
      mbContactPerson <- QPersonExtra.findByMobileNumberAndMerchantAndRole apiContact.mobileCountryCode mobileNumberHash mId Domain.Types.Person.DRIVER
      return $
        SafetyPDEN.PersonDefaultEmergencyNumber
          { personId = cast personId,
            name = apiContact.name,
            mobileNumber = encMobile,
            mobileCountryCode = apiContact.mobileCountryCode,
            createdAt = now,
            contactPersonId = (cast . (.id)) <$> mbContactPerson,
            enableForFollowing = apiContact.enableForFollowing,
            enableForShareRide = apiContact.enableForShareRide,
            merchantId = Just (cast mId),
            priority = apiContact.priority,
            shareTripWithEmergencyContactOption = apiContact.shareTripWithEmergencyContactOption
          }

-- | Notifies the contacts whose number was not saved before, at most
-- 'SPDEN.maxAddedAsEmergencyContactNotificationsPerSave' per save, in request order (the rest are saved without a
-- notification), like the rider app: a contact who is a driver of the same merchant and city with a device token
-- gets the DriverPush.Safety.EmergencyContactAdded push when the city has that row, any other contact gets the
-- ADDED_AS_EMERGENCY_CONTACT SMS when the city has that merchant_message row. The driver behind a contact is looked
-- up the way the save does (the request's contactPersonId is not trusted). Runs in a fork, so the previous rows are
-- decrypted here, off the request path; each contact is notified on its own, so one failure never stops the others
-- or fails the save.
sendEmergencyContactAddedNotifications ::
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  [SafetyPDEN.PersonDefaultEmergencyNumber] ->
  [API.PersonDefaultEmergencyContact] ->
  Environment.Flow ()
sendEmergencyContactAddedNotifications personId merchantId previousContacts savedContacts = do
  decryptedPreviousContacts <- mapM decrypt previousContacts
  let newlyAddedContacts = SPDEN.selectNewlyAddedContacts ((.mobileNumber) <$> decryptedPreviousContacts) (toContactEntity <$> savedContacts)
      (recipients, droppedCount) = SPDEN.capAddedAsEmergencyContactNotifications newlyAddedContacts
  when (droppedCount > 0) $
    logWarning $
      "Driver " <> personId.getId <> " added " <> show (length newlyAddedContacts) <> " emergency contacts in one save; notifying the first "
        <> show (length recipients)
        <> ", skipping "
        <> show droppedCount
  unless (null recipients) $ do
    person <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
    userName <- DAPerson.getPersonFullName person & fromMaybeM (PersonFieldNotPresent "firstName")
    -- A failure to build the SMS must not stop the pushes: driver contacts are still notified, the rest get no SMS.
    mbBuildSmsReq <-
      withTryCatch "buildAddedAsEmergencyContactMessage" (MessageBuilder.buildAddedAsEmergencyContactMessage person.merchantOperatingCityId $ MessageBuilder.BuildAddedAsEmergencyContactMessageReq {userName}) >>= \case
        Left err -> do
          logError $ "Failed to build ADDED_AS_EMERGENCY_CONTACT message for merchant operating city " <> person.merchantOperatingCityId.getId <> ", only driver contacts can be notified (by push): " <> show err
          pure Nothing
        Right Nothing -> do
          logInfo $ "No ADDED_AS_EMERGENCY_CONTACT message for merchant operating city " <> person.merchantOperatingCityId.getId <> ", only driver contacts can be notified (by push)"
          pure Nothing
        Right buildSmsReq -> pure buildSmsReq
    forM_ recipients $ \recipient -> do
      result <- withTryCatch "sendEmergencyContactAddedNotification" $ do
        mobileNumberHash <- getDbHash recipient.mobileNumber
        mbContactDriver <- QPersonExtra.findByMobileNumberAndMerchantAndRole recipient.mobileCountryCode mobileNumberHash merchantId Domain.Types.Person.DRIVER
        SPDEN.notifyEmergencyContactsWithKey
          "ADDED_AS_EMERGENCY_CONTACT"
          person
          DriverPush_Safety_EmergencyContactAdded
          Notification.EMERGENCY_CONTACT_ADDED
          [("userName", userName)]
          mbBuildSmsReq
          True
          [ SPDEN.DriverEmergencyContactEntity
              { name = recipient.name,
                mobileCountryCode = recipient.mobileCountryCode,
                mobileNumber = recipient.mobileNumber,
                contactPersonId = (.id) <$> mbContactDriver
              }
          ]
          Nothing
      case result of
        Left err -> logError $ "Failed to notify emergency contact " <> recipient.name <> " added by driver " <> personId.getId <> ": " <> show err
        Right () -> pure ()
  where
    toContactEntity :: API.PersonDefaultEmergencyContact -> SPDEN.DriverEmergencyContactEntity
    toContactEntity apiContact =
      SPDEN.DriverEmergencyContactEntity
        { name = apiContact.name,
          mobileCountryCode = apiContact.mobileCountryCode,
          mobileNumber = apiContact.mobileNumber,
          contactPersonId = Nothing
        }
