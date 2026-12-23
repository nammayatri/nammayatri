module Domain.Action.Dashboard.Operator.FleetManagement
  ( getFleetManagementFleets,
    postFleetManagementFleetRegister,
    postFleetManagementFleetCreate,
    postFleetManagementFleetUnlink,
    postFleetManagementFleetLinkSendOtp,
    postFleetManagementFleetLinkVerifyOtp,
    postFleetManagementFleetLinkSendOtpUtil,
    isFleetsOwnNumber,
    fleetsSharingNumber,
    postFleetManagementFleetMemberAssociationCreate,
  )
where

import qualified API.Types.ProviderPlatform.Fleet.RegistrationV2 as Common
import qualified API.Types.ProviderPlatform.Operator.FleetManagement as Common
import Data.List.Extra (notNull, nub)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.Common as DCommon
import Domain.Action.Dashboard.Fleet.Onboarding
import qualified Domain.Action.Dashboard.Fleet.RegistrationV2 as DRegistrationV2
import qualified Domain.Action.Internal.DriverMode as DriverMode
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as DomainRC
import qualified Domain.Types.FleetMemberAssociation as DFMA
import qualified Domain.Types.FleetOperatorAssociation as Fields
import qualified Domain.Types.FleetOwnerInformation as FOI
import qualified Domain.Types.FleetOwnership as FOI
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person as DP
import qualified Environment
import EulerHS.Prelude hiding (any, elem, find, forM_, id, length, map, notElem, null, whenJust)
import Kernel.Beam.Functions as B
import Kernel.External.Encryption (DbHash, EncryptedHashed (..), getDbHash)
import qualified Kernel.External.SMS as Sms
import Kernel.Prelude
import Kernel.Sms.Config (useFakeSms)
import qualified Kernel.Sms.Config as Fields
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Fields
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Id
import qualified Kernel.Types.Id as ID
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified SharedLogic.DriverFleetOperatorAssociation as SA
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import qualified SharedLogic.FleetContact as SFleetContact
import SharedLogic.Merchant (findMerchantByShortId)
import SharedLogic.MessageBuilder
  ( BuildFleetLinkUnlinkSuccessMessageReq (..),
    BuildOperatorJoiningMessageReq (..),
    buildFleetLinkSuccessMessage,
    buildFleetUnlinkSuccessMessage,
    buildOperatorJoiningMessage,
  )
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.FleetMemberAssociation as QFMA
import qualified Storage.Queries.FleetOperatorAssociation as QFOA
import Storage.Queries.FleetOperatorAssociationExtra (findAllActiveByOperatorIdWithLimitOffsetSearch)
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Image as IQuery
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.VehicleRegistrationCertificateExtra as VRCQuery
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.SMS as SMSHelper

---------------------------------------------------------------------
getFleetManagementFleets ::
  ID.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Text ->
  Environment.Flow Common.FleetInfoRes
getFleetManagementFleets merchantShortId opCity mbIsActive mbVerified mbEnabled mbLimit mbOffset mbSearchString requestorId = do
  person <- QP.findById (ID.Id requestorId) >>= fromMaybeM (PersonNotFound requestorId)
  unless (person.role == DP.OPERATOR) $ throwError (InvalidRequest "Requestor role is not OPERATOR")
  foaPersonFleetOwnerInfo <- findAllActiveByOperatorIdWithLimitOffsetSearch requestorId mbLimit mbOffset mbSearchString mbIsActive mbEnabled mbVerified
  listItem <- mapM createFleetInfo foaPersonFleetOwnerInfo
  let count = length listItem
  let summary = Common.Summary {totalCount = 10000, count}
  pure Common.FleetInfoRes {..}
  where
    createFleetInfo (foa, person, FOI.FleetOwnerInformation {..}) = do
      now <- getCurrentTime
      totalVehicle <- VRCQuery.countAllRCForFleet fleetOwnerPersonId.getId merchantId
      contact <- SFleetContact.contactOf person
      decryptedMobileNumber <-
        contact.mobileNumber
          & fromMaybeM (InvalidRequest $ "Person do not have a mobile number " <> person.id.getId)
      merchant <- findMerchantByShortId merchantShortId
      merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
      let entity = IQuery.PersonEntity person
      entityImages <- IQuery.findAllByEntityId transporterConfig entity
      let entityImagesInfo = IQuery.EntityImagesInfo {entity, merchantOperatingCity = merchantOpCity, entityImages, transporterConfig, now, enableDocumentMetadata = False}
      let shouldActivateRc = False
          skipMessages = False -- Need translations for API response
      statusRes <-
        castStatusRes
          <$> SStatus.statusHandler' Nothing person entityImagesInfo Nothing Nothing Nothing Nothing (Just True) shouldActivateRc Nothing skipMessages Nothing
      pure $
        Common.FleetInfo
          { id = ID.cast fleetOwnerPersonId,
            name = person.firstName,
            fleetName = fleetName,
            isActive = foa.isActive,
            enabled = enabled,
            mobileCountryCode = fromMaybe "+91" contact.mobileCountryCode,
            mobileNumber = decryptedMobileNumber,
            vehicleCount = totalVehicle,
            fleetType = Just $ DRegistrationV2.castFleetTypeToDomain fleetType,
            verified = verified,
            documents = statusRes,
            registeredAt = registeredAt
          }

---------------------------------------------------------------------
postFleetManagementFleetCreate ::
  ID.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Text ->
  Common.FleetOwnerLoginReqV2 ->
  Environment.Flow Common.FleetOwnerLoginResV2
postFleetManagementFleetCreate merchantShortId opCity mbEnabled mbDashboardPersonId requestorId req = do
  DRegistrationV2.fleetOwnerLogin merchantShortId opCity (Just requestorId) mbEnabled (Id <$> mbDashboardPersonId) req

---------------------------------------------------------------------
-- TODO should we remove?
postFleetManagementFleetRegister ::
  ID.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Common.FleetOwnerRegisterReqV2 ->
  Environment.Flow Common.FleetOwnerRegisterResV2
postFleetManagementFleetRegister = DRegistrationV2.postRegistrationV2Register

---------------------------------------------------------------------
checkOperator :: Text -> Environment.Flow DP.Person
checkOperator requestorId = do
  operator <- B.runInReplica $ QP.findById (Id requestorId :: Id DP.Person) >>= fromMaybeM (PersonNotFound requestorId)
  unless (operator.role == DP.OPERATOR) $
    throwError AccessDenied
  pure operator

postFleetManagementFleetUnlink ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Text ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postFleetManagementFleetUnlink merchantShortId opCity fleetOwnerId requestorId = do
  operator <- checkOperator requestorId
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  fleetOperatorAssocList <- QFOA.findAllByFleetIdAndOperatorId (Id fleetOwnerId :: Id DP.Person) operator.id
  when (null fleetOperatorAssocList) $ throwError (InvalidRequest $ "Fleet id " <> fleetOwnerId <> " is not associated with operator")

  fleetOwner <- B.runInReplica $ QP.findById (Id fleetOwnerId :: Id DP.Person) >>= fromMaybeM (FleetOwnerNotFound fleetOwnerId)
  unless (DCommon.checkFleetOwnerRole fleetOwner.role) $
    throwError (InvalidRequest "Invalid fleet owner")

  let activeAssociations = filter (\assoc -> assoc.isActive) fleetOperatorAssocList

  QFOA.endFleetOperatorAssociation fleetOwner.id operator.id
  let allowCacheDriverFlowStatus = transporterConfig.analyticsConfig.allowCacheDriverFlowStatus
  when allowCacheDriverFlowStatus $ do
    forM_ activeAssociations $ \assoc ->
      DriverMode.decrementOperatorStatusKeyForFleetOwner assoc.operatorId assoc.fleetOwnerId

  contact <- SFleetContact.contactOf fleetOwner
  decryptedMobileNumber <-
    contact.mobileNumber
      & fromMaybeM (InvalidRequest $ "Person does not have a mobile number " <> getId fleetOwner.id)
  let phoneNumber = fromMaybe "+91" contact.mobileCountryCode <> decryptedMobileNumber
  smsCfg <- asks (.smsCfg)
  (mbSender, message, templateId, messageType) <-
    buildFleetUnlinkSuccessMessage merchantOpCityId fleetOwner.language $
      BuildFleetLinkUnlinkSuccessMessageReq
        { operatorName = operator.firstName <> maybe "" (" " <>) operator.lastName
        }
  let sender = fromMaybe smsCfg.sender mbSender
  SMSHelper.sendSMS merchant.id merchantOpCityId (SMSHelper.SendSMSReq message phoneNumber sender templateId messageType) >>= Sms.checkSmsResult

  pure Kernel.Types.APISuccess.Success

---------------------------------------------------------------------
postFleetManagementFleetLinkSendOtp ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Text ->
  Common.FleetOwnerSendOtpReq ->
  Environment.Flow Common.FleetOwnerSendOtpRes
postFleetManagementFleetLinkSendOtp merchantShortId opCity mbDashboardPersonId requestorId req = postFleetManagementFleetLinkSendOtpUtil merchantShortId opCity requestorId req False (Id <$> mbDashboardPersonId)

postFleetManagementFleetLinkSendOtpUtil ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Common.FleetOwnerSendOtpReq ->
  Bool ->
  Kernel.Prelude.Maybe (Id DP.Person) ->
  Environment.Flow Common.FleetOwnerSendOtpRes
postFleetManagementFleetLinkSendOtpUtil merchantShortId opCity requestorId req skipOtpVerification mbDashboardPersonId = do
  let hitsKey = maybe (req.mobileCountryCode <> req.mobileNumber) (\fleetId -> "fleetId:" <> fleetId.getId) req.fleetId
  sendOtpRateLimitOptions <- asks (.sendOtpRateLimitOptions)
  checkSlidingWindowLimitWithOptions (makeFleetLinkHitsCountKey hitsKey) sendOtpRateLimitOptions
  operator <- checkOperator requestorId
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  mobileNumberHash <- getDbHash req.mobileNumber
  let enabled = Just False
  fleetOwnerOrChoice <- case req.fleetId of
    Just fleetId -> fmap Right $ do
      -- Another merchant's fleet is answered as an unknown one, so an id says nothing about other merchants.
      person <- B.runInReplica $ QP.findById (cast fleetId) >>= fromMaybeM (FleetOwnerNotFound fleetId.getId)
      unless (person.merchantId == merchant.id) $ throwError (FleetOwnerNotFound fleetId.getId)
      unless (DCommon.checkFleetOwnerRole person.role) $ throwError (InvalidRequest "Invalid fleet owner")
      pure person
    Nothing ->
      findFleetOnNumber operator merchant.id req.mobileCountryCode mobileNumberHash >>= \case
        FleetOnNumber person -> pure $ Right person
        SeveralFleetsOnNumber fleets -> pure $ Left fleets
        NoFleetOnNumber -> fmap Right $ do
          mbPerson <- B.runInReplica $ QP.findByMobileNumberAndMerchantAndRoles req.mobileCountryCode mobileNumberHash merchant.id [DP.FLEET_OWNER, DP.FLEET_BUSINESS, DP.OPERATOR]
          mbFleetOwner <- forM mbPerson $ \person -> case person.role of
            role | DCommon.checkFleetOwnerRole role -> pure person
            _ -> throwError (InvalidRequest "Person should be fleet owner")

          case mbFleetOwner of
            Just owner -> pure owner
            Nothing -> do
              let createReq =
                    Common.FleetOwnerLoginReqV2
                      { mobileNumber = req.mobileNumber,
                        mobileCountryCode = req.mobileCountryCode,
                        fleetType = Nothing
                      }
              let personAuth = DRegistrationV2.buildFleetOwnerAuthReq merchant.id opCity createReq
              deploymentVersion <- asks (.version)
              personData <- DRegistrationV2.createFleetOwnerDetails personAuth merchant.id merchantOpCityId True deploymentVersion.getDeploymentVersion enabled mbDashboardPersonId Nothing
              -- Fleet owner info is created with NORMAL_FLEET by default (can be overwritten in register)
              void $ DRegistrationV2.enableFleetIfPossible personData.id Nothing (Just FOI.NORMAL_FLEET) merchantOpCityId Nothing
              pure personData

  case fleetOwnerOrChoice of
    -- Several fleets have this number: nothing is sent or linked, and the caller picks one to ask again with.
    Left fleets -> pure $ Common.FleetOwnerSendOtpRes {fleetOwnerId = Nothing, name = Nothing, fleets = Just fleets}
    Right fleetOwner -> do
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
      existingFOAssociations <- QFOA.findAllByFleetOwnerId fleetOwner.id True
      when (any (\foa -> Id foa.fleetOwnerId == fleetOwner.id && Id foa.operatorId == operator.id) existingFOAssociations)
        . throwError
        $ InvalidRequest "Fleet already associated with operator"
      -- Check city config: if allowMultiFleetOperatorLink is False/None, enforce 1-to-1 mapping
      -- But allow if overwriteAssociation is enabled (will end existing associations)
      when
        ( transporterConfig.allowMultiFleetOperatorLink /= Just True
            && notNull existingFOAssociations
            && merchant.overwriteAssociation /= Just True
        )
        $ throwError (InvalidRequest "Fleet already associated with another operator. Multiple operator links not allowed for this city.")

      if skipOtpVerification
        then SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleet operator.id) SGuard.LinkToOperator (SGuard.TargetFleetOwner fleetOwner.id) $ do
          SA.endFleetAssociations merchantOpCityId transporterConfig fleetOwner
          fleetOperatorAssociation <- SA.makeFleetOperatorAssociation merchant.id merchantOpCityId (getId fleetOwner.id) operator.id.getId DomainRC.defaultAssociationEnd
          QFOA.create fleetOperatorAssociation
        else do
          smsCfg <- asks (.smsCfg)
          -- The consent goes to the fleet's own contact, which falls back to the owner's phone.
          phoneNumber <- fleetContactPhone fleetOwner
          let mbUseFakeOtp = (show <$> useFakeSms smsCfg) <|> fleetOwner.useFakeOtp
              key = makeFleetLinkOtpKey fleetOwner.id phoneNumber
          otpCode <- maybe generateOTPCode return mbUseFakeOtp
          whenNothing_ mbUseFakeOtp $ do
            let operatorName = operator.firstName <> maybe "" (" " <>) operator.lastName
            (mbSenderHeader, message, templateId, messageType) <-
              buildOperatorJoiningMessage merchantOpCityId fleetOwner.language $
                BuildOperatorJoiningMessageReq
                  { operatorName = operatorName,
                    otp = otpCode
                  }
            let sender = fromMaybe smsCfg.sender mbSenderHeader
            SMSHelper.sendSMS merchant.id merchantOpCityId (SMSHelper.SendSMSReq message phoneNumber sender templateId messageType) >>= Sms.checkSmsResult
          Redis.setExp key otpCode 3600
      pure $
        Common.FleetOwnerSendOtpRes
          { fleetOwnerId = Just $ cast fleetOwner.id,
            name = Just $ fleetOwner.firstName <> " " <> fromMaybe "" fleetOwner.lastName,
            fleets = Nothing
          }

-- | The fleet an operator means by a phone number.
data FleetOnNumber
  = NoFleetOnNumber
  | FleetOnNumber DP.Person
  | SeveralFleetsOnNumber [Common.FleetToLink]

-- | Looks for a number among the phones fleet owners log in with and the contacts of the fleets that have none. Several
-- fleets can share a contact, so there can be more than one. The ones the operator is linked to are left out.
findFleetOnNumber :: DP.Person -> Id Domain.Types.Merchant.Merchant -> Text -> DbHash -> Environment.Flow FleetOnNumber
findFleetOnNumber operator merchantId mobileCountryCode mobileNumberHash = do
  (owners, contacts) <- fleetsOnNumber merchantId mobileCountryCode mobileNumberHash
  case nub $ map (.id) owners <> map (.fleetOwnerPersonId) contacts of
    [] -> pure NoFleetOnNumber
    fleetIds -> do
      linkedIds <- map (.fleetOwnerId) <$> QFOA.findAllActiveByOperatorId operator.id.getId
      let toLink = filter ((`notElem` linkedIds) . getId) fleetIds
      let ownerOf fleetId = find ((== fleetId) . (.id)) owners
      case toLink of
        [] -> throwError (InvalidRequest "Fleet already associated with operator")
        -- The rest of the link works with the fleet's person row: an old fleet's was found by its phone already.
        [fleetId] -> FleetOnNumber <$> maybe (QP.findById fleetId >>= fromMaybeM (FleetOwnerNotFound fleetId.getId)) pure (ownerOf fleetId)
        _ -> do
          let withoutInfo = filter (`notElem` map (.fleetOwnerPersonId) contacts) toLink
          fleets <- (contacts <>) <$> if null withoutInfo then pure [] else QFOI.findAllByPrimaryKeys withoutInfo
          -- A fleet created as a scope always has a name. An older one without a name is called by its owner's.
          let fleetNames = M.fromList [(fleet.fleetOwnerPersonId, name) | fleet <- fleets, Just name <- [fleet.fleetName]]
              ownerNames = M.fromList [(owner.id, owner.firstName <> maybe "" (" " <>) owner.lastName) | owner <- owners]
              nameOf fleetId = fromMaybe fleetId.getId $ M.lookup fleetId fleetNames <|> M.lookup fleetId ownerNames
          pure $ SeveralFleetsOnNumber [Common.FleetToLink {fleetOwnerId = cast fleetId, name = nameOf fleetId} | fleetId <- toLink]

-- | The fleets on a number: the fleet owners who log in with it, and the fleets that have it as their contact.
fleetsOnNumber :: Id Domain.Types.Merchant.Merchant -> Text -> DbHash -> Environment.Flow ([DP.Person], [FOI.FleetOwnerInformation])
fleetsOnNumber merchantId mobileCountryCode mobileNumberHash = do
  owners <- QP.findAllByMobileNumberAndMerchantAndRoles mobileCountryCode mobileNumberHash merchantId [DP.FLEET_OWNER, DP.FLEET_BUSINESS]
  contacts <- filter isSameCountry <$> QFOI.findAllByMerchantIdAndContactMobileNumber merchantId (Just mobileNumberHash)
  pure (owners, contacts)
  where
    -- A contact stored before country codes were required can have none.
    isSameCountry fleet = maybe True (sameCountryCode mobileCountryCode) fleet.contactMobileCountryCode

-- | How many fleets a number belongs to on a merchant ('fleetsOnNumber'). More than one means a caller has to say which.
fleetsSharingNumber :: Id Domain.Types.Merchant.Merchant -> Text -> Text -> Environment.Flow Int
fleetsSharingNumber merchantId mobileCountryCode mobileNumber = do
  (owners, contacts) <- fleetsOnNumber merchantId mobileCountryCode =<< getDbHash mobileNumber
  pure . length . nub $ map (.id) owners <> map (.fleetOwnerPersonId) contacts

-- | Two country codes are the same whether or not they are written with a leading +.
sameCountryCode :: Text -> Text -> Bool
sameCountryCode a b = digitsOf a == digitsOf b
  where
    digitsOf = T.dropWhile (== '+') . T.strip

-- | Whether the number, with its country code, is the phone on the fleet's person row, and not only a contact of the
-- fleet. Only such a fleet gets a dashboard login for the number: one created as a scope has none.
isFleetsOwnNumber :: Id DP.Person -> Text -> Text -> Environment.Flow Bool
isFleetsOwnNumber fleetId mobileCountryCode mobileNumber = do
  mobileNumberHash <- getDbHash mobileNumber
  person <- QP.findById fleetId >>= fromMaybeM (FleetOwnerNotFound fleetId.getId)
  pure $
    ((.hash) <$> person.mobileNumber) == Just mobileNumberHash
      && maybe False (sameCountryCode mobileCountryCode) person.mobileCountryCode

---------------------------------------------------------------------
postFleetManagementFleetLinkVerifyOtp ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Common.FleetOwnerVerifyOtpReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postFleetManagementFleetLinkVerifyOtp merchantShortId opCity requestorId req = do
  operator <- checkOperator requestorId
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  fleetOwner <- B.runInReplica $ QP.findById (cast req.fleetOwnerId) >>= fromMaybeM (FleetOwnerNotFound (getId req.fleetOwnerId))
  unless (fleetOwner.merchantId == merchant.id) $ throwError (FleetOwnerNotFound (getId req.fleetOwnerId))
  unless (DCommon.checkFleetOwnerRole fleetOwner.role) $ throwError (InvalidRequest "Invalid fleet owner")

  checkAssocOperator <- B.runInReplica $ QFOA.findByFleetOwnerIdAndOperatorId fleetOwner.id operator.id True
  when (isJust checkAssocOperator) $ throwError (InvalidRequest "Fleet already associated with operator")

  phoneNumber <- fleetContactPhone fleetOwner
  let key = makeFleetLinkOtpKey fleetOwner.id phoneNumber
  storedOtp <- Redis.get key >>= fromMaybeM OtpNotFound
  unless (storedOtp == req.otp) $ throwError InvalidOtp

  existingFOAssociations <- QFOA.findAllByFleetOwnerId fleetOwner.id True
  -- Check city config: if allowMultiFleetOperatorLink is False/None, enforce 1-to-1 mapping
  when
    ( transporterConfig.allowMultiFleetOperatorLink /= Just True
        && notNull existingFOAssociations
        && merchant.overwriteAssociation /= Just True
    )
    $ throwError (InvalidRequest "Fleet already associated with another operator. Multiple operator links not allowed for this city.")

  SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleet operator.id) SGuard.LinkToOperator (SGuard.TargetFleetOwner fleetOwner.id) $ do
    when (transporterConfig.allowMultiFleetOperatorLink /= Just True) $
      SA.endFleetAssociations merchantOpCityId transporterConfig fleetOwner
    fleetOperatorAssociation <- SA.makeFleetOperatorAssociation merchant.id merchantOpCityId (getId fleetOwner.id) operator.id.getId DomainRC.defaultAssociationEnd
    QFOA.create fleetOperatorAssociation
  let allowCacheDriverFlowStatus = transporterConfig.analyticsConfig.allowCacheDriverFlowStatus
  when allowCacheDriverFlowStatus $ do
    DriverMode.incrementOperatorStatusKeyForFleetOwner operator.id.getId fleetOwner.id.getId

  smsCfg <- asks (.smsCfg)
  let mbUseFakeOtp = (show <$> useFakeSms smsCfg) <|> fleetOwner.useFakeOtp
  whenNothing_ mbUseFakeOtp $ do
    res <- withTryCatch "sendSMS:postFleetManagementFleetLinkVerifyOtp" $ do
      (mbSender, message, templateId, messageType) <-
        buildFleetLinkSuccessMessage merchantOpCityId fleetOwner.language $
          BuildFleetLinkUnlinkSuccessMessageReq
            { operatorName = operator.firstName <> maybe "" (" " <>) operator.lastName
            }
      let sender = fromMaybe smsCfg.sender mbSender
      SMSHelper.sendSMS merchant.id merchantOpCityId (SMSHelper.SendSMSReq message phoneNumber sender templateId messageType) >>= Sms.checkSmsResult
    case res of
      Left err -> logError $ "Failed to send sms about fleet link. Please check templates: " <> show err
      Right () -> pure ()

  Redis.del key
  pure Kernel.Types.APISuccess.Success

---------------------------------------------------------------------
postFleetManagementFleetMemberAssociationCreate ::
  ID.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Common.FleetMemberAssociationCreateReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postFleetManagementFleetMemberAssociationCreate merchantShortId _opCity req = do
  _merchant <- findMerchantByShortId merchantShortId
  now <- getCurrentTime
  existingAssociation' <- QFMA.findByPrimaryKey req.fleetMemberId req.fleetOwnerId
  case existingAssociation' of
    Just existingAssociation -> do
      QFMA.updateByPrimaryKey $
        DFMA.FleetMemberAssociation
          { fleetMemberId = existingAssociation.fleetMemberId,
            fleetOwnerId = existingAssociation.fleetOwnerId,
            enabled = req.enabled,
            isFleetOwner = req.isFleetOwner,
            level = req.level,
            parentGroupCode = req.parentGroupCode,
            groupCode = req.groupCode,
            createdAt = existingAssociation.createdAt,
            order = req.order,
            updatedAt = now
          }
    Nothing -> do
      let fleetMemberAssociation =
            DFMA.FleetMemberAssociation
              { fleetMemberId = req.fleetMemberId,
                fleetOwnerId = req.fleetOwnerId,
                enabled = req.enabled,
                isFleetOwner = req.isFleetOwner,
                level = req.level,
                parentGroupCode = req.parentGroupCode,
                groupCode = req.groupCode,
                order = req.order,
                createdAt = now,
                updatedAt = now
              }
      QFMA.create fleetMemberAssociation
  pure Kernel.Types.APISuccess.Success

-- | The number a fleet is reached on: its own contact, else the owner's phone.
fleetContactPhone :: DP.Person -> Environment.Flow Text
fleetContactPhone fleetOwner = do
  contact <- SFleetContact.contactOf fleetOwner
  number <- contact.mobileNumber & fromMaybeM (InvalidRequest $ "Person does not have a mobile number " <> getId fleetOwner.id)
  pure $ fromMaybe "+91" contact.mobileCountryCode <> number

-- | Several fleets can share a contact phone, so a code is kept for the fleet it was sent for and links only that one.
makeFleetLinkOtpKey :: Id DP.Person -> Text -> Text
makeFleetLinkOtpKey fleetOwnerId phoneNo = "Fleet:Link:FleetId:" <> fleetOwnerId.getId <> ":PhoneNo:" <> phoneNo

makeFleetLinkHitsCountKey :: Text -> Text
makeFleetLinkHitsCountKey phoneNo = "Fleet:Link:PhoneNoHits:" <> phoneNo <> ":hitsCount"
