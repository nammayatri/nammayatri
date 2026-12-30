{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Customer
  ( deleteCustomerDelete,
    postCustomerBlock,
    postCustomerUnblock,
    getCustomerLoginLimit,
    postCustomerLoginLimitReset,
    getCustomerList,
    getCustomerInfo,
    getCustomerCancellationDuesDetails,
    postCustomerUpdateSafetyCenterBlocking,
    postCustomerPersonNumbers,
    postCustomerPersonId,
    postCustomerUpdatePaymentMode,
    postCustomerOffersList,
    postCustomerApplyOffer,
    postCustomerEnsureExists,
    postCustomerBulkApplyOffer,
  )
where

import qualified "this" API.Types.RiderPlatform.Management.Customer as Common
import qualified "this" API.Types.RiderPlatform.Management.Customer as CommonC
import API.Types.UI.DeletedPerson (DeletedPersonReq (..))
import qualified Dashboard.Common as Common
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Csv
import Data.List (sortOn)
import Data.List.Split (chunksOf)
import Data.Ord (Down (..))
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Domain.Action.UI.Cancel as DCancel
import qualified Domain.Action.UI.DeletedPerson as DDeletedPerson
import qualified Domain.Action.UI.Registration as Registration
import qualified Domain.Types.CustomerBlockTransactions as DCBT
import qualified Domain.Types.Journey as DJ
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantConfig as Fields
import qualified Domain.Types.Person as DP
import Environment
import Kernel.Beam.Functions
import Kernel.External.Encryption (EncryptedHashed (..), decrypt, getDbHash)
import Kernel.External.Types (Language)
import Kernel.Prelude
import Kernel.Storage.Hedis (withCrossAppRedis)
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id
import qualified Kernel.Types.SlidingWindowCounters as SWT
import Kernel.Utils.Common
import qualified Kernel.Utils.SlidingWindowCounters as SWC
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Yudhishthira.Tools.Utils as LYTU
import qualified Lib.Yudhishthira.Types as LYT
import qualified LoginLimit.Counters as LoginLimit
import qualified Safety.Domain.Types.SafetySettings as Fields
import qualified Safety.Storage.Queries.SafetySettingsExtra as Lib
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.MerchantConfig as SMC
import qualified SharedLogic.Offer as SOffer
import qualified SharedLogic.Person as SLP
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Person as CQPerson
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.Clickhouse.Sos as CHSos
import Storage.ConfigPilot.Config.MerchantConfig (MerchantConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.CustomerBlockTransactions as QCBT
import qualified Storage.Queries.Journey as QJourney
import qualified Storage.Queries.Person as QP
import qualified Tools.Fields as Fields

---------------------------------------------------------------------
deleteCustomerDelete ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Customer ->
  Flow APISuccess
deleteCustomerDelete merchantShortId opCity customerId = do
  let personId = cast @Common.Customer @DP.Person customerId
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  person <- runInReplica $ QP.findById personId >>= fromMaybeM (PersonNotFound $ getId personId)
  unless (merchant.id == person.merchantId && person.merchantOperatingCityId == merchantOpCity.id) $ throwError (PersonDoesNotExist $ getId personId)
  ongoingRide <- QRB.findAssignedByRiderId personId
  ongoingJourneys <- filter ((== DJ.INPROGRESS) . (.status)) <$> QJourney.findAllActiveByRiderId personId
  when (isJust ongoingRide || not (null ongoingJourneys)) $ throwError (InvalidRequest "Can't delete customer, has an ongoing ride or journey.")
  _ <- DDeletedPerson.postDeletedPerson (Just personId, merchant.id) (DeletedPersonReq {reasonToDelete = Nothing})
  QPFS.clearCache personId
  pure Success

---------------------------------------------------------------------
postCustomerBlock :: ShortId DM.Merchant -> Context.City -> Id Common.Customer -> Text -> Common.BlockCustomerReq -> Flow APISuccess
postCustomerBlock merchantShortId opCity customerId dashboardUserName req = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let personId = cast @Common.Customer @DP.Person customerId
  customer <-
    runInReplica $
      QP.findById personId
        >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- merchant access checking
  let merchantId = customer.merchantId
  unless (merchant.id == merchantId && customer.merchantOperatingCityId == merchantOpCity.id) $ throwError (PersonDoesNotExist personId.getId)

  SMC.blockCustomer personId Nothing req.blockedReason DCBT.Dashboard (Just dashboardUserName)
  logTagInfo "dashboard -> blockCustomer : " (show personId)
  pure Success

---------------------------------------------------------------------
postCustomerUnblock :: ShortId DM.Merchant -> Context.City -> Id Common.Customer -> Text -> Flow APISuccess
postCustomerUnblock merchantShortId opCity customerId dashboardUserName = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let personId = cast @Common.Customer @DP.Person customerId
  customer <-
    runInReplica $
      QP.findById personId
        >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- merchant access checking
  let merchantId = customer.merchantId
  unless (merchant.id == merchantId && customer.merchantOperatingCityId == merchantOpCity.id) $ throwError (PersonDoesNotExist personId.getId)
  merchantConfigs <- getConfig (MerchantConfigDimensions {merchantOperatingCityId = customer.merchantOperatingCityId.getId}) Nothing
  mapM_
    ( \mc -> withCrossAppRedis $ do
        SWC.deleteCurrentWindowValues (SMC.mkCancellationKey mc.id.getId personId.getId) mc.fraudBookingCancellationCountWindow
        SWC.deleteCurrentWindowValues (SMC.mkCancellationByDriverKey mc.id.getId personId.getId) mc.fraudBookingCancelledByDriverCountWindow
    )
    merchantConfigs
  void $ QP.updatingEnabledAndBlockedState personId Nothing False Nothing DCBT.Dashboard (Just dashboardUserName)
  logTagInfo "dashboard -> unblockCustomer : " (show personId)
  pure Success

---------------------------------------------------------------------
getCustomerInfo :: ShortId DM.Merchant -> Context.City -> Id Common.Customer -> Flow Common.CustomerInfoRes
getCustomerInfo merchantShortId opCity customerId = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let personId = cast @Common.Customer @DP.Person customerId
  customer <-
    runInReplica $
      QP.findById personId
        >>= fromMaybeM (PersonDoesNotExist personId.getId)
  safetySettings <- Lib.findSafetySettingsWithFallback (cast personId) (Lib.getDefaultSafetySettings (cast personId) (Just $ SLP.riderPersonToSafetySettingsPersonDefaults customer))
  -- merchant access checking
  let merchantId = customer.merchantId
  unless (merchant.id == merchantId && customer.merchantOperatingCityId == merchantOpCity.id) $ throwError (PersonDoesNotExist personId.getId)

  numberOfRides <- fromMaybe 0 <$> runInReplica (QRB.fetchRidesCount personId)
  sos <- CHSos.findAllByPersonId personId
  let totalSosCount = length sos
  blockHistory <- runInReplica $ QCBT.findByCustomerId personId
  -- Most-recent-first; findAllWithKV has no inherent ordering.
  let blockedInfo = map buildCustomerBlockedListEntity $ sortOn (Down . (.reportedAt)) blockHistory
  -- Use the authoritative counter on the person so it can't diverge from the audit rows
  -- (and stays correct for customers blocked before this ledger existed).
  let blockCount = customer.blockedCount
  pure $
    Common.CustomerInfoRes
      { numberOfRides,
        falseSafetyAlarmCount = safetySettings.falseSafetyAlarmCount,
        safetyCenterDisabledOnDate = safetySettings.safetyCenterDisabledOnDate,
        paymentMode = customer.paymentMode,
        blockedReason = customer.blockedReason,
        blockedInfo,
        blockCount,
        ..
      }

buildCustomerBlockedListEntity :: DCBT.CustomerBlockTransactions -> Common.CustomerBlockTransactions
buildCustomerBlockedListEntity DCBT.CustomerBlockTransactions {..} =
  Common.CustomerBlockTransactions
    { blockedBy = show blockedBy,
      actionType = toCommonActionType <$> actionType,
      ..
    }

toCommonActionType :: DCBT.ActionType -> Common.ActionType
toCommonActionType DCBT.BLOCK = Common.BLOCK
toCommonActionType DCBT.UNBLOCK = Common.UNBLOCK

---------------------------------------------------------------------
getCustomerList :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Maybe Bool -> Maybe Bool -> Maybe Text -> Maybe Text -> Maybe (Id Common.Customer) -> Flow Common.CustomerListRes
getCustomerList merchantShortId opCity mbLimit mbOffset mbEnabled mbBlocked mbSearchPhone mbCountryCode mbPersonId = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let limit = min maxLimit . fromMaybe defaultLimit $ mbLimit
      offset = fromMaybe 0 mbOffset
  mbSearchPhoneDBHash <- getDbHash `traverse` mbSearchPhone
  customers <- runInReplica $ QP.findAllCustomers merchant merchantOpCity limit offset mbEnabled mbBlocked mbSearchPhoneDBHash mbCountryCode (cast @Common.Customer @DP.Person <$> mbPersonId)
  items <- mapM buildCustomerListItem customers
  let count = length items
  let summary = Common.Summary {totalCount = 10000, count}
  pure Common.CustomerListRes {totalItems = count, summary, customers = items}
  where
    maxLimit = 20
    defaultLimit = 10

buildCustomerListItem :: EncFlow m r => DP.Person -> m Common.CustomerListItem
buildCustomerListItem person = do
  phoneNo <- mapM decrypt person.mobileNumber
  pure $
    Common.CustomerListItem
      { customerId = cast @DP.Person @Common.Customer person.id,
        firstName = person.firstName,
        middleName = person.middleName,
        lastName = person.lastName,
        phoneNo,
        countryCode = person.mobileCountryCode,
        enabled = person.enabled,
        blocked = person.blocked,
        paymentMode = person.paymentMode
      }

getCustomerCancellationDuesDetails ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Customer ->
  Flow Common.CancellationDuesDetailsRes
getCustomerCancellationDuesDetails merchantShortId _ personId = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  res <- DCancel.getCancellationDuesDetails (cast personId, merchant.id) True
  return $
    Common.CancellationDuesDetailsRes
      { cancellationDues = res.cancellationDues,
        cancellationDuesPaid = res.cancellationDuesPaid,
        noOfTimesCancellationDuesPaid = res.noOfTimesCancellationDuesPaid,
        waivedOffAmount = res.waivedOffAmount,
        noOfTimesWaiveOffUsed = res.noOfTimesWaiveOffUsed,
        duesBreakup = fmap (map mkCommonBreakup) res.duesBreakup
      }
  where
    mkCommonBreakup b =
      Common.CancellationDueBreakup
        { rideId = cast b.rideId,
          dueAmount = b.dueAmount,
          dueStatus = toCommonStatus b.dueStatus
        }
    toCommonStatus CallBPPInternal.PENDING = CommonC.PENDING
    toCommonStatus CallBPPInternal.PAID = CommonC.PAID
    toCommonStatus CallBPPInternal.WAIVED = CommonC.WAIVED

postCustomerUpdateSafetyCenterBlocking ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Customer ->
  Common.UpdateSafetyCenterBlockingReq ->
  Flow APISuccess
postCustomerUpdateSafetyCenterBlocking _ _ personId req = do
  let personId' = cast @Common.Customer @DP.Person personId
  customer <-
    runInReplica $
      QP.findById personId'
        >>= fromMaybeM (PersonDoesNotExist personId'.getId)
  safetySettings <- Lib.findSafetySettingsWithFallback (cast personId') (Lib.getDefaultSafetySettings (cast personId') (Just $ SLP.riderPersonToSafetySettingsPersonDefaults customer))
  case req.resetCount of
    Just True -> do
      Lib.updateSafetyCenterBlockingCounter (cast personId') (Just 0) Nothing
    _ -> pure ()
  case req.incrementCount of
    Just True -> do
      now <- getCurrentTime
      Lib.updateSafetyCenterBlockingCounter (cast personId') (Just $ safetySettings.falseSafetyAlarmCount + 1) $ blockingDate now safetySettings.falseSafetyAlarmCount
    _ -> pure ()
  return Success
  where
    blockingDate now count = if (count + 1) == 3 || count + 1 >= 6 then Just now else Nothing

postCustomerPersonNumbers :: ShortId DM.Merchant -> Context.City -> Common.PersonIdsReq -> Flow [Common.PersonRes]
postCustomerPersonNumbers merchantShortId _ req = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  csvData <- readCsvAndGetPersonIds req.file
  let chunks = chunksOf 100 csvData
  decryptedNumbers <- forM chunks (processChunk merchant.id)
  return $ concat decryptedNumbers
  where
    readCsvAndGetPersonIds :: FilePath -> Flow [Text]
    readCsvAndGetPersonIds csvFile = do
      csvData <- liftIO $ BS.readFile csvFile
      case decodeByName (LBS.fromStrict csvData) of
        Left err -> throwError (InvalidRequest $ show err)
        Right (_, v) -> pure $ map Common.personId $ V.toList v

    processChunk :: Id DM.Merchant -> [Text] -> Flow [Common.PersonRes]
    processChunk merchantId chunk = do
      persons <- QP.findAllByPersonIdsAndMerchantId merchantId chunk
      forM persons $ \p -> do
        decPerson <- decrypt p
        pure $ Common.PersonRes decPerson.id.getId decPerson.mobileNumber Nothing decPerson.merchantOperatingCityId.getId

postCustomerPersonId :: ShortId DM.Merchant -> Context.City -> Common.PersonMobileNoReq -> Flow [Common.PersonRes]
postCustomerPersonId merchantShortId _ req = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  csvData <- readCsvAndGetPersonIds req.file
  let chunks = chunksOf 100 csvData
  decryptedNumbers <- forM chunks (processChunk merchant.id)
  return $ concat decryptedNumbers
  where
    readCsvAndGetPersonIds :: FilePath -> Flow [Text]
    readCsvAndGetPersonIds csvFile = do
      csvData <- liftIO $ BS.readFile csvFile
      case decodeByName (LBS.fromStrict csvData) of
        Left err -> throwError (InvalidRequest $ show err)
        Right (_, v) -> pure $ mapMaybe ((.mobileNumber) :: Common.PersonMobileNumberIdsCsvRow -> Maybe Text) $ V.toList v
    processChunk :: Id DM.Merchant -> [Text] -> Flow [Common.PersonRes]
    processChunk merchantId chunk = do
      mobile <- QP.findPersonIdsByPhoneNumberAndMerchantId merchantId chunk
      forM mobile $ \p -> do
        decMobile <- decrypt p
        pure $ Common.PersonRes decMobile.id.getId decMobile.mobileNumber Nothing decMobile.merchantOperatingCityId.getId

---------------------------------------------------------------------
postCustomerUpdatePaymentMode :: ShortId DM.Merchant -> Context.City -> Id Common.Customer -> Common.UpdatePaymentModeReq -> Flow APISuccess
postCustomerUpdatePaymentMode merchantShortId opCity customerId req = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let personId = cast @Common.Customer @DP.Person customerId
  customer <-
    runInReplica $
      QP.findById personId
        >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == customer.merchantId && customer.merchantOperatingCityId == merchantOpCity.id) $ throwError (PersonDoesNotExist personId.getId)
  whenJust customer.paymentMode $ \existingMode ->
    unless (existingMode == req.paymentMode) $
      throwError (InvalidRequest $ "Payment mode is already set to " <> show existingMode <> " and cannot be changed")
  QP.updatePaymentMode (Just req.paymentMode) personId
  pure Success

---------------------------------------------------------------------
findCustomerByMobile :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Text -> Flow (DM.Merchant, DP.Person)
findCustomerByMobile merchantShortId opCity mbCountryCode mobileNumber = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let countryCode = fromMaybe "+91" mbCountryCode
  mobileNumberHash <- getDbHash mobileNumber
  person <- QP.findByMobileNumberAndMerchantId countryCode mobileNumberHash merchant.id >>= fromMaybeM (PersonDoesNotExist mobileNumber)
  unless (person.merchantOperatingCityId == merchantOpCity.id) $ throwError (PersonDoesNotExist mobileNumber)
  pure (merchant, person)

-- | The offers in the dashboard user's language, else in the customer's.
postCustomerOffersList :: ShortId DM.Merchant -> Context.City -> Maybe Language -> Common.CustomerOffersListReq -> Flow [Common.CustomerOfferEntity]
postCustomerOffersList merchantShortId opCity mbDashboardLanguage req = do
  (merchant, person) <- findCustomerByMobile merchantShortId opCity req.mobileCountryCode req.mobileNumber
  offers <- SOffer.listOffersForPerson' mbDashboardLanguage merchant.id person req.amount
  pure $ map mkCustomerOfferEntity offers

-- Eligibility check + tag application, shared by single-apply and bulk-apply so the
-- "who qualifies for this offer" decision only ever lives in one place.
applyOfferToPerson :: DM.Merchant -> DP.Person -> Text -> Int -> Maybe HighPrecMoney -> Flow ()
applyOfferToPerson merchant person offerCode validityHours amount = do
  offers <- SOffer.listOffersForPerson merchant.id person amount
  unless (any ((== offerCode) . (.offerCode)) offers) $
    throwError (InvalidRequest $ "Offer code " <> offerCode <> " is not eligible for customer")
  now <- getCurrentTime
  let tag = LYTU.mkTagNameValueExpiry (LYT.TagName SOffer.autoApplyOfferTagName) (LYT.TextValue offerCode) (Just $ Hours validityHours) now
      newTags = LYTU.removeTagNameValue person.customerNammaTags tag ++ [tag]
  CQPerson.updateCustomerTags (Just newTags) person.id
  logTagInfo "dashboard -> applyOffer : " (show person.id <> " offerCode: " <> offerCode)

postCustomerApplyOffer :: ShortId DM.Merchant -> Context.City -> Common.ApplyCustomerOfferReq -> Flow APISuccess
postCustomerApplyOffer merchantShortId opCity req = do
  (merchant, person) <- findCustomerByMobile merchantShortId opCity req.mobileCountryCode req.mobileNumber
  applyOfferToPerson merchant person req.offerCode req.validityHours req.amount
  pure Success

postCustomerEnsureExists :: ShortId DM.Merchant -> Context.City -> Common.CustomerEnsureExistsReq -> Flow APISuccess
postCustomerEnsureExists merchantShortId _opCity req = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  _ <- Registration.createPersonWithPhoneNumber merchant.id req.mobileNumber req.mobileCountryCode
  pure Success

-- Same lookup as findCustomerByMobile, but auto-creates the Person (no OTP) on a miss and retries once.
-- Inherits createPersonWithPhoneNumber's known caveat: the created person's city comes from the
-- merchant's defaultCity, not opCity, so the retry can still fail if the dashboard's selected city differs.
findOrCreateCustomerByMobile :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Text -> Flow (DM.Merchant, DP.Person)
findOrCreateCustomerByMobile merchantShortId opCity mbCountryCode mobileNumber =
  findCustomerByMobile merchantShortId opCity mbCountryCode mobileNumber
    `catch` \(_ :: SomeException) -> do
      merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
      _ <- Registration.createPersonWithPhoneNumber merchant.id mobileNumber mbCountryCode
      findCustomerByMobile merchantShortId opCity mbCountryCode mobileNumber

postCustomerBulkApplyOffer :: ShortId DM.Merchant -> Context.City -> Common.BulkApplyCustomerOfferReq -> Flow [Common.BulkApplyCustomerOfferRes]
postCustomerBulkApplyOffer merchantShortId opCity req = do
  when (length req.customers > 500) $ throwError (InvalidRequest "Too many customers in one bulk apply request (max 500)")
  forM req.customers $ \customer -> do
    result <- withTryCatch "bulkApplyOffer" $ do
      (merchant, person) <- findOrCreateCustomerByMobile merchantShortId opCity customer.mobileCountryCode customer.mobileNumber
      applyOfferToPerson merchant person req.offerCode req.validityHours req.amount
    case result of
      Left err -> pure $ Common.BulkApplyCustomerOfferRes customer.mobileNumber False (Just $ T.pack (displayException err))
      Right () -> pure $ Common.BulkApplyCustomerOfferRes customer.mobileNumber True Nothing

mkCustomerOfferEntity :: SOffer.OfferRespAPIEntity -> Common.CustomerOfferEntity
mkCustomerOfferEntity SOffer.OfferRespAPIEntity {..} =
  Common.CustomerOfferEntity
    { offerId = offerId,
      offerCode = offerCode,
      offerTitle = offerTitle,
      offerDescription = offerDescription,
      autoApply = autoApply,
      isHidden = isHidden,
      amountSaved = amountSaved,
      postOfferAmount = postOfferAmount
    }

findCustomerForLoginLimit :: ShortId DM.Merchant -> Context.City -> Id Common.Customer -> Flow (DP.Person, [(CommonC.LoginLimitKind, Text, SWT.SlidingWindowOptions, Int)])
findCustomerForLoginLimit merchantShortId opCity customerId = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let personId = cast @Common.Customer @DP.Person customerId
  customer <- runInReplica $ QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == customer.merchantId && customer.merchantOperatingCityId == merchantOpCity.id) $ throwError (PersonDoesNotExist personId.getId)
  merchantConfigs <- getConfig (MerchantConfigDimensions {merchantOperatingCityId = customer.merchantOperatingCityId.getId}) Nothing
  let phoneLimits = case (.hash) <$> customer.mobileNumber >>= LoginLimit.phoneHashText of
        Nothing -> []
        Just phoneHash ->
          [ (kind, SMC.mkPhoneAuthCounterKey windowTag phoneHash, window, threshold)
            | Just merchantConfig <- [listToMaybe merchantConfigs],
              (kind, windowTag, Just window, Just threshold) <-
                [ (CommonC.PHONE_LIMIT_1, "W1", merchantConfig.authPhoneNumberCountWindow1, merchantConfig.authPhoneNumberCountThreshold1),
                  (CommonC.PHONE_LIMIT_2, "W2", merchantConfig.authPhoneNumberCountWindow2, merchantConfig.authPhoneNumberCountThreshold2)
                ]
          ]
  pure (customer, phoneLimits)

getCustomerLoginLimit :: ShortId DM.Merchant -> Context.City -> Id Common.Customer -> Flow CommonC.LoginLimitStatusRes
getCustomerLoginLimit merchantShortId opCity customerId = do
  (customer, phoneLimits) <- findCustomerForLoginLimit merchantShortId opCity customerId
  options <- asks (.apiRateLimitOptions)
  phoneUsage <- forM phoneLimits $ \(kind, key, window, threshold) ->
    mkLoginLimitInfo kind <$> LoginLimit.readPhoneLimit key window threshold
  requestUsage <- LoginLimit.readOtpLimit (Registration.authHitsCountKey customer) options
  verifyUsage <- LoginLimit.readOtpLimit (Registration.verifyHitsCountKey customer.id) options
  pure $
    CommonC.LoginLimitStatusRes
      { limits = phoneUsage <> [mkLoginLimitInfo CommonC.OTP_REQUEST_LIMIT requestUsage, mkLoginLimitInfo CommonC.OTP_VERIFY_LIMIT verifyUsage]
      }

postCustomerLoginLimitReset :: ShortId DM.Merchant -> Context.City -> Id Common.Customer -> Flow APISuccess
postCustomerLoginLimitReset merchantShortId opCity customerId = do
  (customer, phoneLimits) <- findCustomerForLoginLimit merchantShortId opCity customerId
  forM_ phoneLimits $ \(_, key, window, _) -> LoginLimit.resetPhoneLimit key window
  LoginLimit.resetOtpLimit (Registration.authHitsCountKey customer)
  LoginLimit.resetOtpLimit (Registration.verifyHitsCountKey customer.id)
  logTagInfo "dashboard -> resetCustomerLoginLimit : " customer.id.getId
  pure Success

mkLoginLimitInfo :: CommonC.LoginLimitKind -> LoginLimit.LimitUsage -> CommonC.LoginLimitInfo
mkLoginLimitInfo kind usage =
  CommonC.LoginLimitInfo
    { kind = kind,
      used = usage.used,
      maxAllowed = usage.maxAllowed,
      blocked = usage.blocked,
      resetsAt = usage.resetsAt,
      periodType = maybe CommonC.PER_SECOND castLoginLimitPeriod usage.periodType,
      periodValue = usage.periodValue
    }

castLoginLimitPeriod :: SWT.PeriodType -> CommonC.LoginLimitPeriod
castLoginLimitPeriod = \case
  SWT.Minutes -> CommonC.PER_MINUTE
  SWT.Hours -> CommonC.PER_HOUR
  SWT.Days -> CommonC.PER_DAY
  SWT.Months -> CommonC.PER_MONTH
  SWT.Years -> CommonC.PER_YEAR
