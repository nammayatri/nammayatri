{-# OPTIONS_GHC -Wno-deprecations #-}

module Domain.Action.UI.Pass
  ( getMultimodalPassAvailablePasses,
    postOnePassSavedJourneys,
    postMultimodalPassSelect,
    postMultimodalPassV2Select,
    getMultimodalPassList,
    getMultimodalPassListUtil,
    postMultimodalPassVerify,
    passOrderStatusHandler,
    grantOnePassPointsIfApplicable,
    postMultimodalPassSwitchDeviceId,
    postMultimodalPassResetDeviceSwitchCount,
    getMultimodalPassTransactions,
    getMultimodalPassFrfsStatistics,
    postMultimodalPassActivateToday,
    postMultimodalPassActivateTodayUtil,
    postMultimodalPassSelectUtil,
    postMultimodalPassCalculateFare,
    postMultimodalPassUploadProfilePicture,
    getMultimodalPassPhoto,
    fetchPassPhotoFromS3,
    postMultimodalPassUpdateProfilePictureUtil,
    buildPurchasedPassAPIEntity,
    deviceStatusFor,
    postMultimodalPassSetPrefSrcAndDest,
    postMultimodalPassUploadProfilePictureV1,
    listPassCatalog,
    createPassCatalog,
    updatePassCatalog,
    deletePassCatalog,
    getPassCatalog,
    findMerchantOperatingCity,
    passEntityType,
    isEnabledCategory,
    isEnabledPassType,
    passRuleKey,
  )
where

import qualified API.Types.Dashboard.AppManagement.Pass as DashPass
import qualified API.Types.UI.Pass as PassAPI
import qualified AWS.S3 as S3
import qualified BecknV2.FRFS.Enums as FRFSEnums
import BecknV2.FRFS.Utils (frfsVehicleCategoryToBecknVehicleCategory)
import qualified BecknV2.OnDemand.Enums as Enums
import Control.Applicative ((<|>))
import Control.Monad.Extra (mapMaybeM, whenJustM)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AKey
import qualified Data.Aeson.KeyMap as AKeyMap
import Data.Char (isAlphaNum, isSpace)
import qualified Data.HashMap.Strict as HM
import Data.List (nub, partition, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Text as T
import qualified Data.Time as DT
import qualified Domain.Types.DisplayTag as DDisplayTag
import qualified Domain.Types.EntityValueLog as DEntityValueLog
import qualified Domain.Types.FRFSPassTicketStatistics as Fields
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.OnePassJourney as DOnePassJourney
import qualified Domain.Types.Pass as DPass
import qualified Domain.Types.PassCategory as DPassCategory
import qualified Domain.Types.PassDetails as DPassDetails
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.PassOverrideConfig as DPassOverrideConfig
import qualified Domain.Types.PassType as DPassType
import qualified Domain.Types.PassVerifyTransaction as DPassVerifyTransaction
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonPTStats as DPUS
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPurchasedPassPayment
import qualified Domain.Types.RiderConfig
import qualified Domain.Types.Station as Fields
import Domain.Types.TranslationKey (optionalTranslatedText, textAsReceived, translatedTextWithFallback)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import Domain.Utils (mapConcurrently, mapConcurrentlyInChunks)
import qualified Environment
import qualified EulerHS.Prelude as EHS
import qualified IssueManagement.Common.UI.Issue as IssueCommon
import qualified IssueManagement.Domain.Action.UI.Issue as IssueAction
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.BeamFlow
import qualified IssueManagement.Storage.Queries.MediaFile as QMediaFile
import Kernel.Beam.Functions as B
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps.Types
import qualified Kernel.External.Payment.Interface as PaymentInterface
import qualified Kernel.External.Payment.Interface.Types as Payment
import qualified Kernel.External.Types as Lang
import Kernel.Prelude
import Kernel.Sms.Config
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Id as Id
import Kernel.Types.Version (Version, textToVersion)
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.JourneyLeg.Common.FRFSJourneyUtils as FRFSJourneyUtils
import qualified Lib.JourneyModule.Utils as JLU
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import qualified Lib.Payment.Storage.Queries.Refunds as QRefunds
import Lib.SessionizerMetrics.Types.Event (EventStreamFlow)
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.CorporateMembership as SCorporate
import qualified SharedLogic.DisplayTag as SDisplayTag
import qualified SharedLogic.External.Nandi.Types
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.Finance.PassPoints as PassPoints
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.MessageBuilder as MessageBuilder
import SharedLogic.Offer as SOffer
import qualified SharedLogic.OfferSegment as SOfferSegment
import qualified SharedLogic.Pass.Eligibility as SLE
import qualified SharedLogic.PaymentVendorSplits as PaymentVendorSplits
import qualified SharedLogic.PersonPTStats as SPUS
import qualified SharedLogic.RoutePassPricing as RoutePassPricing
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.IssueManagement ()
import Storage.Beam.Payment ()
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MultiModalBus as Fields
import qualified Storage.CachedQueries.Merchant.RiderConfig as CQRC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.CachedQueries.Pass as CQPass
import qualified Storage.CachedQueries.PassCategory as CQPassCategory
import qualified Storage.CachedQueries.PassType as CQPassType
import qualified Storage.CachedQueries.Translations as QT
import Storage.ConfigPilot.Config.PassCategory (PassCategoryDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
-- Storage.Queries.Pass re-exports Storage.Queries.PassExtra, so this alias covers
-- both the generated CRUD and the hand-written Extra queries.

import qualified Storage.Queries.DisplayTag as QDisplayTag
import qualified Storage.Queries.EntityValueLog as QEntityValueLog
import qualified Storage.Queries.FRFSPassTicketStatistics as QFRFSPassTicketStatistics
import qualified Storage.Queries.Pass as QPass
import qualified Storage.Queries.PassCategoryExtra as QPassCategory
import qualified Storage.Queries.PassDetails as QPassDetails
import qualified Storage.Queries.PassTypeExtra as QPassType
import qualified Storage.Queries.PassVerifyTransaction as QPassVerifyTransaction
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PurchasedPass as QPurchasedPass
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Tools.DynamicLogic as TDL
import Tools.Error
import Tools.Metrics.BAPMetrics (HasBAPMetrics)
import qualified Tools.Metrics.BAPMetrics as Metrics
import qualified Tools.Payment as TPayment
import Tools.SMS as Sms hiding (Success)

getMaxSwitchCount :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id.Id DPassType.PassType -> m Int
getMaxSwitchCount passTypeId = do
  passes <- CQPass.findAllByPassTypeIdAndEnabled passTypeId True
  pure $ maybe 1 (.maxSwitchCount) (listToMaybe passes >>= (.passConfig))

defaultDashboardDeviceId :: Text
defaultDashboardDeviceId = "dashboard-default-device-id"

-- | (deviceMismatch, deviceSwitchAllowed) for a purchased pass against the calling device. Shared by
-- every caller that reports or enforces the device lock, so they can't drift from each other.
deviceStatusFor :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Text -> DPurchasedPass.PurchasedPass -> m (Bool, Bool)
deviceStatusFor mbDeviceId purchasedPass = do
  maxSwitchCount <- getMaxSwitchCount purchasedPass.passTypeId
  let deviceMismatch = maybe False (\deviceId -> purchasedPass.deviceId /= deviceId && purchasedPass.deviceId /= defaultDashboardDeviceId) mbDeviceId
  pure (deviceMismatch, purchasedPass.deviceSwitchCount < maxSwitchCount)

getMultimodalPassAvailablePasses ::
  ( ( Kernel.Prelude.Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Kernel.Prelude.Maybe Lang.Language ->
    Environment.Flow [PassAPI.PassInfoAPIEntity]
  )
getMultimodalPassAvailablePasses (mbPersonId, _merchantId) mbLanguage = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "personId")
  person <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)

  passCategories <- filter isEnabledCategory <$> getConfig (PassCategoryDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId, configId = Nothing}) (Just (CQPassCategory.findAllByMerchantOperatingCityId person.merchantOperatingCityId))
  when (null passCategories) $
    logError $ "getMultimodalPassAvailablePasses: no pass categories for mocId " <> person.merchantOperatingCityId.getId

  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) (Just (CQRC.findByMerchantOperatingCityId person.merchantOperatingCityId))
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  localTime <- getLocalCurrentTime timeDiffFromUtc
  (eligibilityLogics, _mbVersion) <-
    TDL.getAppDynamicLogic (Id.cast person.merchantOperatingCityId) LYT.PASS_PURCHASE_ELIGIBILITY localTime Nothing Nothing

  -- a programme's plan (a pass with passOrganizationId) is sold to the programme's members only: the riders whose verified
  -- work email is the organisation's
  mbRiderOrgId <- fmap (\(org :: DPassOrganization.PassOrganization, _) -> org.id) <$> SCorporate.findCorporateOrg person
  let forRider (pass :: DPass.Pass) = maybe True (\orgId -> mbRiderOrgId == Just orgId) pass.passOrganizationId
  forM passCategories $ \category -> do
    passTypes <- filter isEnabledPassType <$> CQPassType.findAllByPassCategoryId category.id
    when (null passTypes) $
      logError $ "getMultimodalPassAvailablePasses: no pass types for categoryId " <> category.id.getId

    allPasses <- forM passTypes $ \passType -> do
      passes <- filter forRider <$> CQPass.findAllByPassTypeIdAndEnabled passType.id True
      when (null passes) $
        logError $ "getMultimodalPassAvailablePasses: no enabled passes for passTypeId " <> passType.id.getId
      return (passType, passes)

    let flatPasses = concatMap snd allPasses
    -- Isolate per-pass failures so one bad pass cannot fail the whole response.
    passAPIEntities <- flip mapMaybeM flatPasses $ \pass ->
      withTryCatch ("getMultimodalPassAvailablePasses:buildPassAPIEntity:" <> pass.id.getId) (buildPassAPIEntity mbLanguage person eligibilityLogics pass)
        >>= either (const (pure Nothing)) (pure . mfilter (.eligibility) . Just)

    let (dynamicPassEntities, fixedPassEntities) = partition (\passEntity -> passEntity.dynamicDayCount == Just True || isJust passEntity.routePassConfig) passAPIEntities
    return $
      PassAPI.PassInfoAPIEntity
        { passCategory = buildPassCategoryAPIEntity category,
          passTypes = map (buildPassTypeAPIEntity . fst) allPasses,
          passes = fixedPassEntities,
          dynamicPasses = dynamicPassEntities
        }

postMultimodalPassSelectUtil ::
  Bool ->
  ( Kernel.Prelude.Maybe (Id.Id DP.Person),
    Id.Id DM.Merchant
  ) ->
  Id.Id DPass.Pass ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe (Id.Id DMF.MediaFile) ->
  Maybe DT.Day ->
  Bool ->
  Maybe RoutePassPricing.PassPurchaseSelection ->
  Environment.Flow PassAPI.PassSelectionAPIEntity
postMultimodalPassSelectUtil isDashboard (mbPersonId, merchantId) passId mbDeviceIdParam mbImeiParam mbProfilePicture mbPassPhotoMediaId mbStartDay isMockPayment mbSelection = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "personId")
  unless isDashboard $ do
    rateLimitOptions <- asks (.passSelectAPIRateLimitOptions)
    checkSlidingWindowLimitWithOptions ("PassSelect:PersonId:" <> personId.getId) rateLimitOptions
  person <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  pass <- B.runInReplica $ QPass.findById passId >>= fromMaybeM (PassNotFound passId.getId)

  assertPassSellable pass

  -- Purchase eligibility is enforced here, not only surfaced as a flag on the
  -- listing: a pass restricted to a customer tag (say, a discounted test price)
  -- is otherwise purchasable by anyone who knows its passId. Dashboard purchases
  -- bypass, as they do for required documents -- that path is already behind
  -- ApiAuthV2 and the access matrix.
  unless isDashboard $ do
    eligibilityResult <- resolvePassEligibility person pass
    unless eligibilityResult.eligible $ do
      logInfo $ "Pass purchase blocked as ineligible - personId=" <> personId.getId <> " passId=" <> passId.getId <> " reason=" <> fromMaybe "rule_rejected" eligibilityResult.reason
      throwError (InvalidRequest $ "Not eligible to purchase pass " <> pass.code)

  -- Check if user has all required documents
  unless isDashboard $ do
    validateRequiredDocuments mbProfilePicture mbPassPhotoMediaId person pass.documentsRequired
  mbDeviceId <- if isDashboard then return Nothing else Just <$> getDeviceId person mbDeviceIdParam mbImeiParam

  mbOverrideEntry <-
    if pass.frfsPriceOverrideApplicable == Just True
      then FRFSPassOverride.entryFromPass pass
      else pure Nothing
  when (pass.frfsPriceOverrideApplicable == Just True && isNothing mbOverrideEntry) $
    throwError (InvalidRequest "This pass is not available right now")
  let selection = fromMaybe (RoutePassPricing.PassPurchaseSelection Nothing Nothing Nothing Nothing Nothing Nothing) mbSelection
  -- A purse's purchaseAmount is otherwise the catalog's fixed pass.amount; a chosen top-up amount
  -- overrides it for this one purchase, same role mbRouteTerm plays for a route pass. The grant
  -- itself is never a separate value -- always this amount plus the pass's own bonusPercentage.
  mbTopUpAmount <- case mbOverrideEntry of
    Just (FRFSPassOverride.PointsBenefit _) -> FRFSPassOverride.validateTopUpAmount selection.topUpAmount
    _ -> pure Nothing
  mbRouteTerm <- case mbOverrideEntry of
    Just (FRFSPassOverride.PassTicketBenefit config) -> Just <$> RoutePassPricing.resolveRoutePassTerm person pass config selection
    _ -> pure Nothing
  validityDays <- case mbRouteTerm of
    Just routeTerm -> pure routeTerm.validityDays
    Nothing -> RoutePassPricing.resolveValidityDays pass selection.validityDays

  -- Use Redis lock to prevent race condition when purchasing pass
  let lockKey = mkPassPurchaseLockKey personId pass.passTypeId
  Redis.whenWithLockRedisAndReturnValue lockKey 60 (purchasePassWithPayment isDashboard person pass merchantId personId mbStartDay mbDeviceId mbProfilePicture mbPassPhotoMediaId isMockPayment mbOverrideEntry mbRouteTerm mbTopUpAmount validityDays) >>= \case
    Left _ -> do
      logError $ "Pass purchase already in progress for personId: " <> personId.getId <> " and passTypeId: " <> pass.passTypeId.getId
      throwError (InvalidRequest "Pass purchase already in progress, please try again")
    Right result -> return result

purchasePassWithPayment ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    EventStreamFlow m r,
    HasBAPMetrics m r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    EsqDBReplicaFlow m r,
    HasField "isMetroTestTransaction" r Bool,
    Finance.HasActorInfo m r
  ) =>
  Bool ->
  DP.Person ->
  DPass.Pass ->
  Id.Id DM.Merchant ->
  Id.Id DP.Person ->
  Maybe DT.Day ->
  Maybe Text ->
  Maybe Text ->
  Maybe (Id.Id DMF.MediaFile) ->
  Bool ->
  Maybe FRFSPassOverride.OverrideBenefitEntry ->
  Maybe RoutePassPricing.RoutePassTerm ->
  -- | One Pass only: the rider-chosen top-up amount, validated by 'FRFSPassOverride.validateTopUpAmount'.
  Maybe HighPrecMoney ->
  Maybe Int ->
  m PassAPI.PassSelectionAPIEntity
purchasePassWithPayment isDashboard person pass merchantId personId mbStartDay mbDeviceId mbProfilePicture mbPassPhotoMediaId isMockPayment mbOverrideEntry mbRouteTerm mbTopUpAmount validityDays = do
  -- Check if pass is already purchased and active
  now <- getCurrentTime
  purchasedPassPaymentId <- generateGUID
  paymentOrderId <- generateGUID
  paymentOrderShortId <- generateShortId
  let deviceId = fromMaybe defaultDashboardDeviceId mbDeviceId

  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  istTime <- getLocalCurrentTime timeDiffFromUtc
  passNumber <- getNextPassNumber
  let startDate = fromMaybe (DT.utctDay istTime) mbStartDay
      endDate = calculatePassEndDate startDate validityDays
      purchaseAmount = maybe (fromMaybe pass.amount mbTopUpAmount) (.amount) mbRouteTerm

  let (benefitType, benefitValue) = case pass.benefit of
        Nothing -> (Nothing, Nothing)
        Just DPass.FullSaving -> (Just DPurchasedPass.FullSaving, Nothing)
        Just (DPass.FixedSaving amount) -> (Just DPurchasedPass.FixedSaving, Just amount)
        Just (DPass.PercentageSaving percentage) -> (Just DPurchasedPass.PercentageSaving, Just percentage)
  mbSamePassDevice <- QPurchasedPass.findPassByPersonIdAndPassTypeIdAndDeviceId personId merchantId pass.passTypeId deviceId
  -- If there is no pass for the same device, try to find an existing Pending pass to reuse across devices and set it as mbSamePass
  mbSamePass <-
    case mbSamePassDevice of
      Just s -> return $ Just s
      Nothing -> do
        mbPending <- QPurchasedPass.findPendingPassByPersonIdAndPassTypeId personId merchantId pass.passTypeId
        case mbPending of
          Just pendingPass -> do
            -- don't update device id if existing different device id pass is active or prebooked
            QPurchasedPass.updateDeviceIdById deviceId 0 pendingPass.id
            logInfo $ "Reusing existing purchased pass " <> pendingPass.id.getId <> " and updated deviceId to " <> deviceId
            return $ Just pendingPass
          Nothing -> return Nothing

  -- restricting user from buying new pass in switched device before swtiching..
  unless isDashboard $ do
    otherTypePasses <- QPurchasedPass.findAllByPersonIdAndPassTypeIdAndStatus personId merchantId pass.passTypeId [DPurchasedPass.Active, DPurchasedPass.PreBooked]
    let isOtherActivePass p = maybe True (\samePass -> p.id /= samePass.id) mbSamePass
    whenJust (listToMaybe (filter isOtherActivePass otherTypePasses)) $ \otherPass -> do
      maxSwitchCount <- getMaxSwitchCount pass.passTypeId
      if otherPass.deviceSwitchCount < maxSwitchCount
        then throwError (InvalidRequest "You already have an active or pre-booked pass of this type on another device. Please switch it to this device instead of buying a new pass")
        else throwError (InvalidRequest "You already have an active or pre-booked pass of this type on another device and the device switch limit has been reached")

  passType <- CQPassType.findById pass.passTypeId
  let initialStatus = if purchaseAmount == 0 then DPurchasedPass.Active else DPurchasedPass.Pending
  purchasedPassId <-
    case mbSamePass of
      Just samePass -> do
        livePayments <- QPurchasedPassPayment.findAllByPurchasedPassIdAndStatus Nothing Nothing samePass.id [DPurchasedPass.PreBooked, DPurchasedPass.Active] startDate
        let overlappingPayments = filter (\livePayment -> hasDateOverlap (livePayment.startDate, livePayment.endDate) (startDate, endDate)) livePayments
        blockingPayments <- filterM (fmap not . allowsOverlappingPurchase) overlappingPayments
        whenJust (listToMaybe blockingPayments) $ \blockingPayment ->
          throwError . InvalidRequest $
            if blockingPayment.startDate > DT.utctDay istTime
              then "You already have a future renewal of this pass in the selected dates"
              else "You already have an active pass of this type in the selected dates"
        return samePass.id
      Nothing -> do
        newPurchasedPassId <- generateGUID
        let purchasedPass =
              DPurchasedPass.PurchasedPass
                { id = newPurchasedPassId,
                  passNumber = fromIntegral passNumber,
                  personId = personId,
                  startDate,
                  endDate,
                  passTypeId = pass.passTypeId,
                  passCode = pass.code,
                  passName = pass.name,
                  passDescription = pass.description,
                  passAmount = purchaseAmount,
                  benefitDescription = pass.benefitDescription,
                  benefitType = benefitType,
                  benefitValue = benefitValue,
                  applicableVehicleServiceTiers = pass.applicableVehicleServiceTiers,
                  vehicleType = pass.vehicleType,
                  maxValidTrips = pass.maxValidTrips,
                  maxValidDays = validityDays,
                  deviceSwitchCount = 0,
                  profilePicture = mbProfilePicture <|> person.profilePicture,
                  passPhotoMediaId = mbPassPhotoMediaId,
                  deviceId = deviceId,
                  status = initialStatus,
                  merchantId = pass.merchantId,
                  usedTripCount = Just 0,
                  verificationValidity = pass.verificationValidity,
                  merchantOperatingCityId = pass.merchantOperatingCityId,
                  preferredDestination = Nothing,
                  preferredSource = Nothing,
                  currentPaymentOrderId = Nothing,
                  activatedAt = Nothing,
                  savedJourneys = Nothing,
                  createdAt = now,
                  updatedAt = now
                }

        QPurchasedPass.create purchasedPass
        return newPurchasedPassId

  mbMaxTripCount <- FRFSPassOverride.maxTripCountFromPass pass
  let purchasedPassPayment =
        DPurchasedPassPayment.PurchasedPassPayment
          { id = purchasedPassPaymentId,
            orderId = paymentOrderId,
            purchasedPassId = purchasedPassId,
            personId = personId,
            startDate,
            endDate,
            benefitDescription = pass.benefitDescription,
            availableTripCount = maybe mbMaxTripCount (\routeTerm -> if routeTerm.unlimitedTripCount then Nothing else Just routeTerm.tripCount) mbRouteTerm,
            isDashboard = Just isDashboard,
            benefitType = benefitType,
            benefitValue = benefitValue,
            status = initialStatus,
            amount = purchaseAmount,
            passCode = pass.code,
            passName = pass.name,
            merchantId = pass.merchantId,
            passEnum = passType >>= (.passEnum),
            passId = Just pass.id,
            merchantOperatingCityId = pass.merchantOperatingCityId,
            profilePicture = mbProfilePicture <|> person.profilePicture,
            passPhotoMediaId = mbPassPhotoMediaId,
            passPhotoChangeCount = Just 0,
            activatedAt = Nothing,
            clientSdkVersion = person.clientSdkVersion,
            overrideBenefitConfigJson = maybe ((\entry -> FRFSPassOverride.OverrideBenefitConfig [entry]) <$> mbOverrideEntry) (Just . (.overrideConfig)) mbRouteTerm,
            sourceStopCode = (.sourceStopCode) <$> mbRouteTerm,
            destinationStopCode = (.destinationStopCode) <$> mbRouteTerm,
            maximumOverrideableFarePerTicket = (.referenceFare) <$> mbRouteTerm,
            validityDays,
            createdAt = now,
            updatedAt = now
          }

  mbPaymentOrder <-
    if purchaseAmount > 0
      then do
        customerEmail <- fromMaybe "noreply@nammayatri.in" <$> mapM decrypt person.email
        customerPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
        -- Get split settlement details
        let itemDetails =
              [ PaymentVendorSplits.ItemDetail
                  { itemId = pass.id.getId,
                    itemTransactionId = purchasedPassPaymentId.getId,
                    amount = purchaseAmount
                  }
              ]
        vendorSplitList <- PaymentVendorSplits.createVendorSplit merchantId person.merchantOperatingCityId TPayment.FRFSPassPurchase itemDetails
        isSplitEnabled <- TPayment.getIsSplitEnabled merchantId person.merchantOperatingCityId Nothing TPayment.FRFSPassPurchase
        isPercentageSplitEnabled <- TPayment.getIsPercentageSplit merchantId person.merchantOperatingCityId Nothing TPayment.FRFSPassPurchase
        splitSettlementDetails <- TPayment.mkUnaggregatedSplitSettlementDetails isSplitEnabled purchaseAmount vendorSplitList isPercentageSplitEnabled True
        basket <- TPayment.mkOfferBasket merchantId person.merchantOperatingCityId Nothing TPayment.FRFSPassPurchase purchaseAmount 1
        staticCustomerId <- SLUtils.getStaticCustomerId person customerPhone
        nwAddress <- asks (.nwAddress)
        udf1 <- SLUtils.getPersonUdf1 person
        udf2 <- SOfferSegment.getPersonOfferSegment person person.merchantOperatingCityId (SOfferSegment.passContext pass.passTypeId)
        let createOrderReq =
              Payment.CreateOrderReq
                { orderId = paymentOrderId.getId,
                  orderShortId = paymentOrderShortId.getShortId,
                  amount = purchaseAmount,
                  customerId = staticCustomerId,
                  customerEmail,
                  customerPhone,
                  customerFirstName = person.firstName,
                  customerLastName = person.lastName,
                  createMandate = Nothing,
                  mandateMaxAmount = Nothing,
                  mandateFrequency = Nothing,
                  mandateStartDate = Nothing,
                  mandateEndDate = Nothing,
                  optionsGetUpiDeepLinks = Nothing,
                  metadataExpiryInMins = Nothing,
                  metadataGatewayReferenceId = Nothing,
                  webhookUrl = Just nwAddress,
                  splitSettlementDetails,
                  basket = basket,
                  paymentRules = Nothing,
                  autoRefundPostSuccess = Nothing,
                  paymentFilter = Nothing,
                  udf1 = udf1,
                  udf2 = udf2,
                  udf3 = Just (FRFSUtils.ticketingTypeToUdf3 FRFSUtils.PassTicket)
                }

        let commonMerchantId = Id.cast @DM.Merchant @DPayment.Merchant merchantId
            commonPersonId = Id.cast @DP.Person @DPayment.Person personId
            createOrderCall = TPayment.createOrder merchantId person.merchantOperatingCityId Nothing TPayment.FRFSPassPurchase (Just staticCustomerId) person.clientSdkVersion (Just isMockPayment)
        mbPaymentOrderValidity <- TPayment.getPaymentOrderValidity merchantId person.merchantOperatingCityId Nothing TPayment.FRFSPassPurchase
        isMetroTestTransaction <- asks (.isMetroTestTransaction)
        DPayment.createOrderService commonMerchantId (Just $ Id.cast person.merchantOperatingCityId) commonPersonId mbPaymentOrderValidity Nothing TPayment.FRFSPassPurchase isMetroTestTransaction createOrderReq createOrderCall isMockPayment (Just purchasedPassId.getId) False
      else return Nothing
  QPurchasedPassPayment.create purchasedPassPayment
  Metrics.incrementFRFSPassPaymentCount
    purchasedPassPayment.merchantId.getId
    purchasedPassPayment.merchantOperatingCityId.getId
    (passTypeLabel purchasedPassPayment.passEnum)
    (show initialStatus)
  when (initialStatus `elem` [DPurchasedPass.Active, DPurchasedPass.PreBooked]) $
    void $ withTryCatch "purchasePassWithPayment:registerHasPass" (FRFSPassOverride.registerHasPass personId endDate)
  return $
    PassAPI.PassSelectionAPIEntity
      { purchasedPassId = purchasedPassId,
        paymentOrder = mbPaymentOrder
      }
  where
    getNextPassNumber :: (CacheFlow m r, EsqDBFlow m r) => m Integer
    getNextPassNumber =
      Hedis.safeGet makeLastPassNumberKey >>= \case
        Just (_ :: Integer) -> do
          Hedis.incr Hedis.StrictCounter makeLastPassNumberKey
        Nothing -> do
          lastPassNumber <- QPurchasedPass.getLastPassNumber
          cacheLastPassNumber (fromIntegral lastPassNumber)
          Hedis.incr Hedis.StrictCounter makeLastPassNumberKey

    cacheLastPassNumber :: (CacheFlow m r) => Integer -> m ()
    cacheLastPassNumber lastPassNumber = do
      Hedis.set makeLastPassNumberKey lastPassNumber

    makeLastPassNumberKey :: Text
    makeLastPassNumberKey = "CachedQueries:Pass:NextPassNumber"

postMultimodalPassSelect ::
  ( ( Kernel.Prelude.Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Id.Id DPass.Pass ->
    Maybe Text ->
    Maybe Text ->
    Maybe Bool ->
    Maybe Text ->
    Maybe Text ->
    Maybe DT.Day ->
    Environment.Flow PassAPI.PassSelectionAPIEntity
  )
postMultimodalPassSelect (mbPersonId, merchantId) passId mbDeviceIdParam mbImeiParam mbIsMockPayment mbPassPhotoMediaIdParam mbProfilePicture mbStartDay =
  postMultimodalPassSelectUtil False (mbPersonId, merchantId) passId mbDeviceIdParam mbImeiParam mbProfilePicture (Id.Id <$> mbPassPhotoMediaIdParam) mbStartDay (fromMaybe False mbIsMockPayment) Nothing

postMultimodalPassV2Select ::
  ( ( Kernel.Prelude.Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Id.Id DPass.Pass ->
    Maybe Bool ->
    PassAPI.PassSelectReq ->
    Environment.Flow PassAPI.PassSelectionAPIEntity
  )
postMultimodalPassV2Select (mbPersonId, merchantId) passId mbIsMockPayment req =
  postMultimodalPassSelectUtil False (mbPersonId, merchantId) passId Nothing (Just req.imeiNumber) req.profilePicture req.passPhotoMediaId (Just req.startDate) (fromMaybe False mbIsMockPayment) (Just selection)
  where
    selection =
      RoutePassPricing.PassPurchaseSelection
        { sourceStopCode = req.sourceStopCode,
          destinationStopCode = req.destinationStopCode,
          tripCount = req.tripCount,
          validityDays = req.validityDays,
          roundTrip = req.roundTrip,
          topUpAmount = req.topUpAmount
        }

-- Generate Redis lock key for pass purchase
mkPassPurchaseLockKey :: Id.Id DP.Person -> Id.Id DPassType.PassType -> Text
mkPassPurchaseLockKey personId passTypeId =
  "PassPurchase:PersonId:" <> personId.getId <> ":PassTypeId:" <> passTypeId.getId

-- Validate that the person has all required documents for the pass.
-- Profile picture is intentionally NOT mandatory at select time: it's consumed
-- if the client sends it, but its absence does not fail the purchase. The pass
-- moves to PhotoPending after payment and the user can upload the photo later
-- (uploadProfilePicture). Other documents (e.g. Aadhaar) remain mandatory.
validateRequiredDocuments :: (MonadFlow m) => Maybe Text -> Maybe (Id.Id DMF.MediaFile) -> DP.Person -> [DPass.PassDocumentType] -> m ()
validateRequiredDocuments mbProfilePicture mbPassPhotoMediaId person requiredDocs = do
  let mandatoryDocs = filter (/= DPass.ProfilePicture) requiredDocs
      missingDocs = filter (not . hasDocument mbProfilePicture mbPassPhotoMediaId person) mandatoryDocs
  unless (null missingDocs) $ do
    let missingDocNames = show missingDocs
    throwError $ InvalidRequest $ "Missing required documents: " <> missingDocNames

passRequiresDocument ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  DPass.PassDocumentType ->
  DPurchasedPassPayment.PurchasedPassPayment ->
  m Bool
passRequiresDocument docType purchasedPassPayment =
  maybe
    (pure True)
    (fmap (maybe True (elem docType . (.documentsRequired))) . CQPass.findById)
    purchasedPassPayment.passId

-- Check if person has a specific document
hasDocument :: Maybe Text -> Maybe (Id.Id DMF.MediaFile) -> DP.Person -> DPass.PassDocumentType -> Bool
hasDocument mbProfilePicture mbPassPhotoMediaId person docType = case docType of
  DPass.ProfilePicture -> isJust mbPassPhotoMediaId || isJust (mbProfilePicture <|> person.profilePicture)
  DPass.Aadhaar -> person.aadhaarVerified

-- Check if two date ranges overlap
hasDateOverlap :: (DT.Day, DT.Day) -> (DT.Day, DT.Day) -> Bool
hasDateOverlap (aStart, aEnd) (bStart, bEnd) = not (aEnd < bStart || bEnd < aStart)

-- Calculate end date for a pass based on start date and maxValidDays
calculatePassEndDate :: DT.Day -> Maybe Int -> DT.Day
calculatePassEndDate startDate mbMaxValidDays =
  case mbMaxValidDays of
    Just 30 ->
      -- Special handling for 30 days: next month, previous day
      let (y, m, d) = DT.toGregorian startDate
          -- Helper to handle wrap-around at December
          nextMonthYear
            | d == 1 = (y, m)
            | m == 12 = (y + 1, 1)
            | otherwise = (y, m + 1)
          (nextY, nextM) = nextMonthYear
          daysInNextMonth = DT.gregorianMonthLength nextY nextM
          endDay = if d > daysInNextMonth || d == 1 then daysInNextMonth else d - 1
       in DT.fromGregorian nextY nextM endDay
    Just days -> DT.addDays (fromIntegral days) startDate
    Nothing -> startDate

-- Construct message keys for Pass fields
mkPassMessageKey :: Id.Id DPass.Pass -> Text -> Text
mkPassMessageKey passId name = passId.getId <> "-" <> name

findFloorTier :: Int -> AKeyMap.KeyMap A.Value -> Maybe A.Value
findFloorTier targetStages tiersObj =
  let parsedPairs :: [(Int, A.Value)]
      parsedPairs =
        mapMaybe
          ( \(k, v) -> case readMaybe (T.unpack (AKey.toText k)) of
              Just n | n <= targetStages -> Just (n, v)
              _ -> Nothing
          )
          (AKeyMap.toList tiersObj)
      sortedDesc = EHS.sortBy (\(a, _) (b, _) -> compare b a) parsedPairs
   in case sortedDesc of
        ((_, v) : _) -> Just v
        [] -> AKeyMap.lookup (AKey.fromText "default") tiersObj

buildPassCategoryAPIEntity :: DPassCategory.PassCategory -> PassAPI.PassCategoryAPIEntity
buildPassCategoryAPIEntity category =
  PassAPI.PassCategoryAPIEntity
    { id = category.id,
      name = textAsReceived category.name,
      description = textAsReceived category.description
    }

buildPassTypeAPIEntity :: DPassType.PassType -> PassAPI.PassTypeAPIEntity
buildPassTypeAPIEntity passType =
  PassAPI.PassTypeAPIEntity
    { id = passType.id,
      name = textAsReceived <$> passType.name,
      catchline = textAsReceived <$> passType.catchline,
      title = textAsReceived passType.title,
      passEnum = passType.passEnum,
      description = textAsReceived <$> passType.description
    }

-- Pass catalog CRUD. Dashboard-authored, but the logic lives here with the rest
-- of the pass domain; Domain.Action.Dashboard.AppManagement.Pass stays a thin
-- delegate like its other handlers.

listPassCatalog :: Id.ShortId DM.Merchant -> Context.City -> Maybe Bool -> Maybe (Id.Id DPassType.PassType) -> Environment.Flow [DashPass.PassCatalogItem]
listPassCatalog merchantShortId opCity mbEnable mbPassTypeId = do
  merchantOperatingCity <- findMerchantOperatingCity merchantShortId opCity
  categories <- CQPassCategory.findAllByMerchantOperatingCityId merchantOperatingCity.id
  passTypes <- case mbPassTypeId of
    Just passTypeId ->
      CQPassType.findById passTypeId
        <&> maybeToList . mfilter ((== merchantOperatingCity.id) . (.merchantOperatingCityId))
    Nothing -> concat <$> mapM (CQPassType.findAllByPassCategoryId . (.id)) categories
  let categoryNameById = map (\c -> (c.id, c.name)) categories
      enableFilters = maybe [True, False] (: []) mbEnable
  fmap concat $
    forM passTypes $ \passType -> do
      passes <- concat <$> mapM (CQPass.findAllByPassTypeIdAndEnabled passType.id) enableFilters
      pure $ map (mkPassCatalogItem passType (lookup passType.passCategoryId categoryNameById)) passes

mkPassCatalogItem :: DPassType.PassType -> Maybe Text -> DPass.Pass -> DashPass.PassCatalogItem
mkPassCatalogItem passType mbCategoryName passRow =
  DashPass.PassCatalogItem
    { id = passRow.id,
      passTypeId = passRow.passTypeId,
      passTypeTitle = textAsReceived passType.title,
      passCategoryName = textAsReceived (fromMaybe "" mbCategoryName),
      code = passRow.code,
      name = textAsReceived <$> passRow.name,
      description = textAsReceived <$> passRow.description,
      amount = passRow.amount,
      benefitDescription = textAsReceived passRow.benefitDescription,
      benefit = passRow.benefit,
      applicableVehicleServiceTiers = passRow.applicableVehicleServiceTiers,
      vehicleType = passRow.vehicleType,
      documentsRequired = passRow.documentsRequired,
      pricingTiers = passRow.pricingTiers,
      maxValidTrips = passRow.maxValidTrips,
      maxValidDays = passRow.maxValidDays,
      verificationValidity = passRow.verificationValidity,
      order = passRow.order,
      enable = passRow.enable,
      autoApply = passRow.autoApply,
      maxSwitchCount = (.maxSwitchCount) <$> passRow.passConfig,
      minFare = passRow.minFare,
      maxFare = passRow.maxFare,
      formVerificationConfig = passRow.formVerificationConfig,
      frfsPriceOverrideApplicable = passRow.frfsPriceOverrideApplicable,
      frfsCancelLimit = passRow.frfsCancelLimit,
      overrideBenefitConfigJson = A.toJSON <$> passRow.overrideBenefitConfigJson,
      minTripsAllowingOverlap = passRow.minTripsAllowingOverlap,
      minDaysToSuggestRenewal = passRow.minDaysToSuggestRenewal,
      timeOverlappingFrfsBookingsLimit = passRow.timeOverlappingFrfsBookingsLimit,
      dynamicDayCount = passRow.dynamicDayCount,
      dayCountRecommendations = passRow.dayCountRecommendations,
      passOrganizationId = passRow.passOrganizationId,
      tags = passRow.tags,
      rules = map (\rule -> PassAPI.PassRuleAPIEntity {key = rule.key, title = textAsReceived rule.title, description = textAsReceived rule.description}) <$> passRow.rules,
      termsUrl = passRow.termsUrl
    }

getPassCatalog :: Id.ShortId DM.Merchant -> Context.City -> Id.Id DPass.Pass -> Environment.Flow DashPass.PassCatalogItem
getPassCatalog merchantShortId opCity passId = do
  merchantOperatingCity <- findMerchantOperatingCity merchantShortId opCity
  passRow <- findPassInCity passId merchantOperatingCity.id opCity
  passType <- QPassType.findById passRow.passTypeId >>= fromMaybeM (PassTypeNotFound passRow.passTypeId.getId)
  mbPassCategory <- QPassCategory.findById passType.passCategoryId
  pure $ mkPassCatalogItem passType ((.name) <$> mbPassCategory) passRow

createPassCatalog :: Id.ShortId DM.Merchant -> Context.City -> DashPass.PassCreateReq -> Environment.Flow DashPass.PassCreateResp
createPassCatalog merchantShortId opCity req = do
  merchant <- CQM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOperatingCity <- findMerchantOperatingCity merchantShortId opCity
  passType <- QPassType.findById req.passTypeId >>= fromMaybeM (PassTypeNotFound req.passTypeId.getId)
  -- A pass under a pass type belonging to another city would be invisible to the
  -- city-scoped catalog walk, so reject rather than create an orphan row.
  unless (passType.merchantOperatingCityId == merchantOperatingCity.id) $
    throwError (InvalidRequest $ "Pass type " <> req.passTypeId.getId <> " does not belong to city " <> show opCity)
  assertPassCodeFree req.code merchantOperatingCity.id
  mbOverrideConfig <- mapM parseOverrideBenefitConfig req.overrideBenefitConfigJson
  rules <- mapM validatePassRules req.rules
  tags <- mapM (validatePassTags merchantOperatingCity.id) req.tags
  termsUrl <- mapM validatePassTermsUrl req.termsUrl
  when (req.frfsPriceOverrideApplicable == Just True && isNothing mbOverrideConfig) $
    throwError (InvalidRequest "overrideBenefitConfigJson is required when frfsPriceOverrideApplicable is true")
  passId <- generateGUID
  now <- getCurrentTime
  let passRow =
        DPass.Pass
          { id = passId,
            passTypeId = req.passTypeId,
            code = req.code,
            name = req.name,
            description = req.description,
            amount = req.amount,
            benefitDescription = req.benefitDescription,
            benefit = req.benefit,
            applicableVehicleServiceTiers = req.applicableVehicleServiceTiers,
            vehicleType = req.vehicleType,
            documentsRequired = req.documentsRequired,
            pricingTiers = req.pricingTiers,
            maxValidTrips = req.maxValidTrips,
            maxValidDays = req.maxValidDays,
            verificationValidity = fromMaybe (Seconds 9000) req.verificationValidity,
            order = req.order,
            enable = req.enable,
            autoApply = req.autoApply,
            passConfig = DPass.PassConfig <$> req.maxSwitchCount,
            minFare = req.minFare,
            maxFare = req.maxFare,
            formVerificationConfig = req.formVerificationConfig,
            minTripsAllowingOverlap = req.minTripsAllowingOverlap,
            minDaysToSuggestRenewal = req.minDaysToSuggestRenewal,
            timeOverlappingFrfsBookingsLimit = req.timeOverlappingFrfsBookingsLimit,
            dynamicDayCount = req.dynamicDayCount,
            dayCountRecommendations = req.dayCountRecommendations,
            passOrganizationId = req.passOrganizationId,
            tags,
            rules,
            termsUrl = join termsUrl,
            purchaseEligibilityJsonLogic = [],
            redeemEligibilityJsonLogic = [],
            frfsCancelLimit = req.frfsCancelLimit,
            frfsPriceOverrideApplicable = req.frfsPriceOverrideApplicable,
            overrideBenefitConfigJson = mbOverrideConfig,
            merchantId = merchant.id,
            merchantOperatingCityId = merchantOperatingCity.id,
            createdAt = now,
            updatedAt = now
          }
  validateValidityDays passRow
  QPass.create passRow
  CQPass.clearCache passRow.id [passRow.passTypeId]
  pure $ DashPass.PassCreateResp {passId = passId}

updatePassCatalog :: Id.ShortId DM.Merchant -> Context.City -> Id.Id DPass.Pass -> DashPass.PassUpdateReq -> Environment.Flow APISuccess.APISuccess
updatePassCatalog merchantShortId opCity passId req =
  Redis.whenWithLockRedisAndReturnValue ("PassCatalogUpdate:PassId:" <> passId.getId) 30 (updatePassCatalogLocked merchantShortId opCity passId req) >>= \case
    Left _ -> throwError (InvalidRequest "Another update to this pass is in progress, please try again")
    Right result -> pure result

updatePassCatalogLocked :: Id.ShortId DM.Merchant -> Context.City -> Id.Id DPass.Pass -> DashPass.PassUpdateReq -> Environment.Flow APISuccess.APISuccess
updatePassCatalogLocked merchantShortId opCity passId req = do
  merchantOperatingCity <- findMerchantOperatingCity merchantShortId opCity
  passRow <- findPassInCity passId merchantOperatingCity.id opCity
  whenJust req.passTypeId $ \newPassTypeId -> do
    passType <- QPassType.findById newPassTypeId >>= fromMaybeM (PassTypeNotFound newPassTypeId.getId)
    unless (passType.merchantOperatingCityId == merchantOperatingCity.id) $
      throwError (InvalidRequest $ "Pass type " <> newPassTypeId.getId <> " does not belong to city " <> show opCity)
  whenJust (mfilter (/= passRow.code) req.code) $ \newCode ->
    assertPassCodeFree newCode merchantOperatingCity.id
  mbOverrideConfig <- mapM parseOverrideBenefitConfig req.overrideBenefitConfigJson
  mbRules <- mapM validatePassRules req.rules
  mbTags <- mapM (validatePassTags merchantOperatingCity.id) req.tags
  mbTermsUrl <- mapM validatePassTermsUrl req.termsUrl
  let overrideApplicable = req.frfsPriceOverrideApplicable <|> passRow.frfsPriceOverrideApplicable
      hasOverrideConfig = isJust (mbOverrideConfig <|> passRow.overrideBenefitConfigJson)
  when ((isJust req.frfsPriceOverrideApplicable || isJust req.overrideBenefitConfigJson) && overrideApplicable == Just True && not hasOverrideConfig) $
    throwError (InvalidRequest "overrideBenefitConfigJson is required when frfsPriceOverrideApplicable is true")
  now <- getCurrentTime
  let updatedPass =
        passRow
          { DPass.passTypeId = fromMaybe passRow.passTypeId req.passTypeId,
            DPass.code = fromMaybe passRow.code req.code,
            DPass.name = req.name <|> passRow.name,
            DPass.description = req.description <|> passRow.description,
            DPass.amount = fromMaybe passRow.amount req.amount,
            DPass.benefitDescription = fromMaybe passRow.benefitDescription req.benefitDescription,
            DPass.benefit = req.benefit <|> passRow.benefit,
            DPass.applicableVehicleServiceTiers = fromMaybe passRow.applicableVehicleServiceTiers req.applicableVehicleServiceTiers,
            DPass.vehicleType = fromMaybe passRow.vehicleType req.vehicleType,
            DPass.documentsRequired = fromMaybe passRow.documentsRequired req.documentsRequired,
            DPass.pricingTiers = req.pricingTiers <|> passRow.pricingTiers,
            DPass.maxValidTrips = req.maxValidTrips <|> passRow.maxValidTrips,
            DPass.maxValidDays = req.maxValidDays <|> passRow.maxValidDays,
            DPass.verificationValidity = fromMaybe passRow.verificationValidity req.verificationValidity,
            DPass.order = fromMaybe passRow.order req.order,
            DPass.enable = fromMaybe passRow.enable req.enable,
            DPass.autoApply = fromMaybe passRow.autoApply req.autoApply,
            DPass.passConfig = (DPass.PassConfig <$> req.maxSwitchCount) <|> passRow.passConfig,
            DPass.minFare = req.minFare <|> passRow.minFare,
            DPass.maxFare = req.maxFare <|> passRow.maxFare,
            DPass.formVerificationConfig = req.formVerificationConfig <|> passRow.formVerificationConfig,
            DPass.frfsPriceOverrideApplicable = overrideApplicable,
            DPass.overrideBenefitConfigJson = mbOverrideConfig <|> passRow.overrideBenefitConfigJson,
            DPass.frfsCancelLimit = req.frfsCancelLimit <|> passRow.frfsCancelLimit,
            DPass.minTripsAllowingOverlap = req.minTripsAllowingOverlap <|> passRow.minTripsAllowingOverlap,
            DPass.minDaysToSuggestRenewal = req.minDaysToSuggestRenewal <|> passRow.minDaysToSuggestRenewal,
            DPass.timeOverlappingFrfsBookingsLimit = req.timeOverlappingFrfsBookingsLimit <|> passRow.timeOverlappingFrfsBookingsLimit,
            DPass.dynamicDayCount = req.dynamicDayCount <|> passRow.dynamicDayCount,
            DPass.dayCountRecommendations = req.dayCountRecommendations <|> passRow.dayCountRecommendations,
            DPass.passOrganizationId = req.passOrganizationId <|> passRow.passOrganizationId,
            DPass.tags = mbTags <|> passRow.tags,
            DPass.rules = mbRules <|> passRow.rules,
            DPass.termsUrl = fromMaybe passRow.termsUrl mbTermsUrl,
            DPass.updatedAt = now
          }
  validateValidityDays updatedPass
  QPass.updateCatalogFields updatedPass
  CQPass.clearCache passRow.id (nub [passRow.passTypeId, updatedPass.passTypeId])
  logPassCatalogChanges passRow updatedPass
  pure APISuccess.Success

logPassCatalogChanges :: DPass.Pass -> DPass.Pass -> Environment.Flow ()
logPassCatalogChanges oldPass newPass = do
  let logCountChange opType valueOf =
        let (before, after) = (valueOf oldPass, valueOf newPass)
         in logAppliedValueChange opType passEntityType newPass.id.getId newPass.merchantId newPass.merchantOperatingCityId (show <$> before) (show <$> after) ((-) <$> after <*> before)
      benefitOf pass = DPassOverrideConfig.entryBenefit <$> (pass.overrideBenefitConfigJson >>= DPassOverrideConfig.firstEntry)
  when (oldPass.amount /= newPass.amount) $
    logAppliedValueChange DEntityValueLog.PassPriceChange passEntityType newPass.id.getId newPass.merchantId newPass.merchantOperatingCityId (Just (showMoney oldPass.amount)) (Just (showMoney newPass.amount)) Nothing
  logCountChange DEntityValueLog.PassTripCountChange (\pass -> benefitOf pass >>= (.maximumTripCount))
  logCountChange DEntityValueLog.PassBreakoffTripCountChange (\pass -> benefitOf pass >>= (.breakoffTripCount))
  logCountChange DEntityValueLog.PassMaxValidTripsChange (.maxValidTrips)

logAppliedValueChange ::
  DEntityValueLog.OperationType ->
  Text ->
  Text ->
  Id.Id DM.Merchant ->
  Id.Id DMOC.MerchantOperatingCity ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Environment.Flow ()
logAppliedValueChange opType entType entId logMerchantId logMerchantOpCityId before after change =
  when (before /= after) $ do
    logId <- generateGUID
    now <- getCurrentTime
    actorInfo <- asks (.actorInfo)
    QEntityValueLog.create
      DEntityValueLog.EntityValueLog
        { id = logId,
          entityType = entType,
          entityId = entId,
          operationId = logId.getId,
          operationType = opType,
          status = DEntityValueLog.APPLIED,
          delta = change,
          valueBefore = before,
          valueAfter = after,
          reason = Nothing,
          actorType = actorInfo.actorType,
          actorId = actorInfo.actorId,
          merchantId = logMerchantId,
          merchantOperatingCityId = logMerchantOpCityId,
          createdAt = now,
          updatedAt = now
        }
    logInfo $ "EntityValueLog " <> show opType <> " " <> entType <> "=" <> entId <> " " <> fromMaybe "null" before <> " -> " <> fromMaybe "null" after

passEntityType :: Text
passEntityType = "Pass"

moneyInPaise :: HighPrecMoney -> Int
moneyInPaise money = round (money.getHighPrecMoney * 100)

showMoney :: HighPrecMoney -> Text
showMoney money =
  let paise = moneyInPaise money
   in show (paise `div` 100) <> "." <> T.justifyRight 2 '0' (show (paise `mod` 100))

-- | Soft delete (enable = false) so purchased_pass rows keep their pass reference.
deletePassCatalog :: Id.ShortId DM.Merchant -> Context.City -> Id.Id DPass.Pass -> Environment.Flow APISuccess.APISuccess
deletePassCatalog merchantShortId opCity passId = do
  merchantOperatingCity <- findMerchantOperatingCity merchantShortId opCity
  passRow <- findPassInCity passId merchantOperatingCity.id opCity
  QPass.updateEnable False passRow.id
  CQPass.clearCache passRow.id [passRow.passTypeId]
  pure APISuccess.Success

mkRoutePassConfig :: DPassOverrideConfig.PassPricingConfig -> PassAPI.RoutePassConfigAPIEntity
mkRoutePassConfig pricing =
  PassAPI.RoutePassConfigAPIEntity
    { primaryServiceTier = pricing.primaryServiceTier,
      maximumPurchaseableTripCount = pricing.maximumPurchaseableTripCount,
      variableTripCount = pricing.variableTripCount == Just True,
      tripCountRecommendations = fromMaybe [] pricing.tripCountRecommendations,
      allowRoundTripPurchase = pricing.allowRoundTripPurchase == Just True,
      roundTripRecommendations = fromMaybe [] pricing.roundTripRecommendations
    }

mkFrfsOverrideConfig :: FRFSPassOverride.OverrideBenefit -> PassAPI.FrfsOverrideConfigAPIEntity
mkFrfsOverrideConfig benefit =
  PassAPI.FrfsOverrideConfigAPIEntity
    { percentageApplicable = benefit.percentageSaving >>= \p -> if p.enabled == Just True then Just p.applicableValue else Nothing,
      fixedApplicable = benefit.fixedSaving >>= \f -> if f.enabled == Just True then Just f.applicableValue else Nothing,
      maximumTripCount = benefit.maximumTripCount,
      unlimitedTripCount = benefit.unlimitedTripCount == Just True,
      maxTicketQuantityPerOverride = benefit.maxTicketQuantityPerOverride,
      enforceStopPair = benefit.enforceStopPair,
      allowRoundTrip = benefit.allowRoundTrip,
      allowCheaperStopPairs = benefit.allowCheaperStopPairs,
      breakoffTripCount = FRFSPassOverride.breakoffTripCountFor benefit
    }

buildPassRuleAPIEntities ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id.Id DMOC.MerchantOperatingCity ->
  Lang.Language ->
  Id.Id DPass.Pass ->
  Maybe [DPass.PassRule] ->
  m (Maybe [PassAPI.PassRuleAPIEntity])
buildPassRuleAPIEntities moid language passId =
  mapM $ \rules ->
    forM rules $ \rule -> do
      let ruleKey field = mkPassMessageKey passId ("rules." <> passRuleKey rule <> "." <> field)
      title <- translatedTextWithFallback rule.title <$> QT.findTextByKey moid (Just language) (Untyped_Key (ruleKey "title"))
      description <- translatedTextWithFallback rule.description <$> QT.findTextByKey moid (Just language) (Untyped_Key (ruleKey "description"))
      pure PassAPI.PassRuleAPIEntity {key = rule.key, title, description}

buildPassTagAPIEntities ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id.Id DMOC.MerchantOperatingCity ->
  Lang.Language ->
  Maybe [Text] ->
  m (Maybe [PassAPI.PassTagAPIEntity])
buildPassTagAPIEntities moid language =
  mapM $ \tags -> do
    displayTags <- SDisplayTag.findDisplayTagsByTags moid DDisplayTag.PassEntity tags
    forM displayTags $ \displayTag -> do
      label <- translatedTextWithFallback displayTag.label <$> QT.findTextByKey moid (Just language) (Untyped_Key (SDisplayTag.displayTagMessageKey displayTag.entityType displayTag.tag))
      pure
        PassAPI.PassTagAPIEntity
          { tag = displayTag.tag,
            label,
            backgroundColor = displayTag.style >>= (.light.backgroundColor),
            textColor = displayTag.style >>= (.light.textColor),
            style = displayTag.style
          }

findMerchantOperatingCity :: Id.ShortId DM.Merchant -> Context.City -> Environment.Flow DMOC.MerchantOperatingCity
findMerchantOperatingCity merchantShortId opCity =
  CQMOC.findByMerchantShortIdAndCity merchantShortId opCity
    >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)

isEnabledCategory :: DPassCategory.PassCategory -> Bool
isEnabledCategory category = category.enable /= Just False

isEnabledPassType :: DPassType.PassType -> Bool
isEnabledPassType passType = passType.enable /= Just False

assertPassSellable :: DPass.Pass -> Environment.Flow ()
assertPassSellable pass = do
  unless pass.enable $ throwError (InvalidRequest "Pass is not enabled")
  passType <- CQPassType.findById pass.passTypeId >>= fromMaybeM (PassTypeNotFound pass.passTypeId.getId)
  passCategory <-
    getOneConfig (PassCategoryDimensions {merchantOperatingCityId = pass.merchantOperatingCityId.getId, configId = Just passType.passCategoryId.getId}) (Just (maybeToList <$> CQPassCategory.findById passType.passCategoryId))
      >>= fromMaybeM (PassCategoryNotFound passType.passCategoryId.getId)
  unless (isEnabledPassType passType && isEnabledCategory passCategory) $
    throwError (InvalidRequest "Pass is not enabled")

parseOverrideBenefitConfig :: A.Value -> Environment.Flow DPassOverrideConfig.OverrideBenefitConfig
parseOverrideBenefitConfig configJson = do
  config <- case A.fromJSON configJson of
    A.Success parsed -> pure parsed
    A.Error err -> throwError (InvalidRequest $ "overrideBenefitConfigJson does not parse: " <> T.pack err)
  case config.overrideBenefits of
    [entry] -> case FRFSPassOverride.validateEntry entry of
      Left reason -> throwError (InvalidRequest $ "overrideBenefitConfigJson is invalid: " <> reason)
      Right _ -> pure config
    [] -> throwError (InvalidRequest "overrideBenefitConfigJson has no override_benefits entry")
    _ -> throwError (InvalidRequest "overrideBenefitConfigJson must have exactly one override_benefits entry")

validateValidityDays :: DPass.Pass -> Environment.Flow ()
validateValidityDays passRow = do
  when (passRow.dynamicDayCount == Just True && maybe True (< 1) passRow.maxValidDays) $
    throwError (InvalidRequest "maxValidDays must be set when dynamicDayCount is true")
  whenJust passRow.dayCountRecommendations $ \recommendations -> do
    unless (null recommendations || passRow.dynamicDayCount == Just True) $
      throwError (InvalidRequest "dayCountRecommendations need dynamicDayCount to be true")
    unless (all (\days -> days >= 1 && maybe False (days <=) passRow.maxValidDays) recommendations) $
      throwError (InvalidRequest "dayCountRecommendations must be between 1 and maxValidDays")

validatePassRules :: [DPass.PassRule] -> Environment.Flow [DPass.PassRule]
validatePassRules rules = do
  when (any (\rule -> T.null (T.strip rule.title) || T.null (T.strip rule.description)) rules) $
    throwError (InvalidRequest "Every pass rule needs a title and a description")
  when (length rules > maxPassRules) $
    throwError (InvalidRequest $ "A pass can have at most " <> show maxPassRules <> " rules")
  when (any (\rule -> T.length rule.title > maxPassRuleTitleLength || T.length rule.description > maxPassRuleDescriptionLength) rules) $
    throwError (InvalidRequest $ "Pass rule titles can be at most " <> show maxPassRuleTitleLength <> " characters and descriptions " <> show maxPassRuleDescriptionLength)
  let keyedRules = map (\rule -> rule {DPass.key = Just (passRuleKey rule)}) rules
      ruleKeys = map (fromMaybe T.empty . (.key)) keyedRules
      lettersAndDigits = T.filter isAlphaNum
  whenJust (find (T.null . fromMaybe T.empty . (.key)) keyedRules) $ \rule ->
    throwError (InvalidRequest $ "Pass rule " <> rule.title <> " needs a key, or a title when it has no key, with at least one letter or digit")
  whenJust (find (\key -> length (filter ((== lettersAndDigits key) . lettersAndDigits) ruleKeys) > 1) ruleKeys) $ \key ->
    throwError (InvalidRequest $ "Pass rule keys must differ in their letters and digits, more than one reads as " <> key)
  pure keyedRules

maxPassRules :: Int
maxPassRules = 10

maxPassRuleTitleLength :: Int
maxPassRuleTitleLength = 60

maxPassRuleDescriptionLength :: Int
maxPassRuleDescriptionLength = 200

passRuleKey :: DPass.PassRule -> Text
passRuleKey rule = T.intercalate "-" . T.words . T.toLower $ T.map (\c -> if isAlphaNum c then c else ' ') (fromMaybe rule.title (rule.key >>= SDisplayTag.nonBlank))

maxPassTags :: Int
maxPassTags = 2

validatePassTags :: Id.Id DMOC.MerchantOperatingCity -> [Text] -> Environment.Flow [Text]
validatePassTags merchantOperatingCityId rawTags = do
  let tags = nub (mapMaybe SDisplayTag.normalizeDisplayTag rawTags)
  when (length tags > maxPassTags) $
    throwError (InvalidRequest $ "A pass can have at most " <> show maxPassTags <> " tags")
  displayTags <- QDisplayTag.findAllByMerchantOperatingCityIdAndEntityType merchantOperatingCityId DDisplayTag.PassEntity
  whenJust (find (`notElem` map (.tag) displayTags) tags) $ \unknownTag ->
    throwError (InvalidRequest $ "Display tag " <> unknownTag <> " does not exist in this city")
  pure tags

maxPassTermsUrlLength :: Int
maxPassTermsUrlLength = 500

validatePassTermsUrl :: Text -> Environment.Flow (Maybe Text)
validatePassTermsUrl rawUrl = forM (SDisplayTag.nonBlank rawUrl) $ \url -> do
  let lowerUrl = T.toLower url
      afterScheme = T.stripPrefix "https://" lowerUrl <|> T.stripPrefix "http://" lowerUrl
      authority = T.takeWhile (`notElem` ("/?#" :: String)) <$> afterScheme
      host = T.takeWhile (/= ':') . snd . T.breakOnEnd "@" <$> authority
  when (T.length url > maxPassTermsUrlLength) $
    throwError (InvalidRequest $ "Terms url can be at most " <> show maxPassTermsUrlLength <> " characters")
  unless (maybe False (not . T.null) host && not (T.any isSpace url)) $
    throwError (InvalidRequest "Terms url must be a full http(s) url like https://example.com/terms")
  pure url

findPassInCity :: Id.Id DPass.Pass -> Id.Id DMOC.MerchantOperatingCity -> Context.City -> Environment.Flow DPass.Pass
findPassInCity passId merchantOperatingCityId opCity = do
  passRow <- QPass.findByPrimaryKey passId >>= fromMaybeM (PassNotFound passId.getId)
  unless (passRow.merchantOperatingCityId == merchantOperatingCityId) $
    throwError (InvalidRequest $ "Pass " <> passId.getId <> " does not belong to city " <> show opCity)
  pure passRow

-- | Pass code is the discriminator the PASS_PURCHASE_ELIGIBILITY ruleset falls
-- back to when a pass type has no passEnum, so duplicates within a city make
-- rules ambiguous. Backed by a unique index; this is the friendly error.
assertPassCodeFree :: Text -> Id.Id DMOC.MerchantOperatingCity -> Environment.Flow ()
assertPassCodeFree code merchantOperatingCityId =
  whenJustM (QPass.findByCodeAndMerchantOperatingCityId code merchantOperatingCityId) $ \_ ->
    throwError (InvalidRequest $ "Pass with code " <> code <> " already exists in this city")

findEligibilityPassDetails :: DP.Person -> DPassType.PassType -> Environment.Flow (Maybe DPassDetails.PassDetails)
findEligibilityPassDetails person passType =
  case passType.passEnum of
    Just DPassType.StudentPass -> B.runInReplica $ QPassDetails.findByPersonId person.id DPassType.StudentPass
    _ -> return Nothing

-- | Evaluate purchase eligibility for a single pass, fetching the ruleset itself.
-- The listing hoists that fetch out of its per-pass loop; the purchase path only
-- ever looks at one pass, so it fetches here.
resolvePassEligibility :: DP.Person -> DPass.Pass -> Environment.Flow SLE.PassEligibilityResult
resolvePassEligibility person pass = do
  passType <- B.runInReplica $ QPassType.findById pass.passTypeId >>= fromMaybeM (PassTypeNotFound pass.passTypeId.getId)
  mbPassDetails <- findEligibilityPassDetails person passType
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) (Just (CQRC.findByMerchantOperatingCityId person.merchantOperatingCityId))
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  localTime <- getLocalCurrentTime timeDiffFromUtc
  (eligibilityLogics, _mbVersion) <-
    TDL.getAppDynamicLogic (Id.cast person.merchantOperatingCityId) LYT.PASS_PURCHASE_ELIGIBILITY localTime Nothing Nothing
  SLE.checkPassPurchaseEligibility person.merchantOperatingCityId eligibilityLogics (SLE.mkPassEligibilityData person pass passType mbPassDetails)

buildPassAPIEntity ::
  Maybe Lang.Language ->
  DP.Person ->
  [A.Value] ->
  DPass.Pass ->
  Environment.Flow PassAPI.PassAPIEntity
buildPassAPIEntity mbLanguage person eligibilityLogics pass = do
  passType <- B.runInReplica $ QPassType.findById pass.passTypeId >>= fromMaybeM (PassTypeNotFound pass.passTypeId.getId)

  mbPassDetails <- findEligibilityPassDetails person passType

  eligibilityResult <- SLE.checkPassPurchaseEligibility person.merchantOperatingCityId eligibilityLogics (SLE.mkPassEligibilityData person pass passType mbPassDetails)
  let eligibility = eligibilityResult.eligible

  -- Get pass amount: use pricing tiers if verified organization holder, else default pass amount
  let mbTierAmount = do
        pd <- mbPassDetails
        guard eligibility
        stages <- pd.numberOfStages
        tiers <- pass.pricingTiers
        case tiers of
          A.Object obj -> do
            val <- findFloorTier stages obj
            case val of
              A.Number n -> Just . HighPrecMoney $ toRational n
              _ -> Nothing
          _ -> Nothing

  let passAmount = fromMaybe pass.amount mbTierAmount

  let language = fromMaybe Lang.ENGLISH mbLanguage
  let moid = person.merchantOperatingCityId
  name <- optionalTranslatedText pass.name <$> QT.findTextByKey moid (Just language) (Untyped_Key (mkPassMessageKey pass.id "name"))
  benefitDescription <- translatedTextWithFallback pass.benefitDescription <$> QT.findTextByKey moid (Just language) (Untyped_Key (mkPassMessageKey pass.id "benefitDescription"))
  description <- optionalTranslatedText pass.description <$> QT.findTextByKey moid (Just language) (Untyped_Key (mkPassMessageKey pass.id "description"))
  rules <- buildPassRuleAPIEntities moid language pass.id pass.rules
  tags <- buildPassTagAPIEntities moid language pass.tags
  maxSwitchCount <- getMaxSwitchCount pass.passTypeId

  offer <-
    withTryCatch
      "getMultimodalPassAvailablePasses:cumulativeOfferForDisplay"
      ( do
          mbOfferSegment <- SOfferSegment.getPersonOfferSegment person person.merchantOperatingCityId (SOfferSegment.passContext pass.passTypeId)
          logics <- SOffer.getCumulativeOfferLogics person.merchantOperatingCityId
          SOffer.cumulativeOfferForDisplay logics person.merchantId person.id person.merchantOperatingCityId DOrder.FRFSPassPurchase (mkPrice (Just INR) passAmount) (Just passAmount) mbOfferSegment (case pass.applicableVehicleServiceTiers of [] -> Nothing; tiers -> Just $ T.intercalate "-" $ EHS.sort $ map show tiers) [] Nothing
      )
      >>= \case
        Left _ -> return Nothing
        Right mbOffer -> return mbOffer

  let originalAmount = case pass.benefit of
        Just DPass.FullSaving -> passAmount
        Just (DPass.FixedSaving value) -> passAmount + value
        Just (DPass.PercentageSaving percentage) -> passAmount / (1 - (percentage / 100))
        Nothing -> passAmount

  mbOverrideEntry <-
    if pass.frfsPriceOverrideApplicable == Just True
      then FRFSPassOverride.entryFromPass pass
      else pure Nothing
  let mbFrfsOverrideConfig = mkFrfsOverrideConfig . DPassOverrideConfig.entryBenefit <$> mbOverrideEntry
      mbRoutePassConfig = mkRoutePassConfig <$> (mbOverrideEntry >>= DPassOverrideConfig.entryPricing)
      mbPointsConfig = mbOverrideEntry >>= DPassOverrideConfig.entryPoints

  return $
    PassAPI.PassAPIEntity
      { id = pass.id,
        amount = passAmount,
        originalAmount,
        savings = Nothing, -- TODO: Calculate based on benefit
        benefit = pass.benefit,
        benefitDescription = textAsReceived benefitDescription,
        vehicleServiceTierType = pass.applicableVehicleServiceTiers,
        vehicleType = pass.vehicleType,
        maxTrips = pass.maxValidTrips,
        maxDays = pass.maxValidDays,
        frfsOverrideConfig = mbFrfsOverrideConfig,
        frfsCancelLimit = pass.frfsCancelLimit,
        documentsRequired = pass.documentsRequired,
        eligibility = eligibility,
        name = textAsReceived <$> name,
        description = textAsReceived <$> description,
        code = pass.code,
        offer,
        autoApply = pass.autoApply,
        minFare = pass.minFare,
        maxFare = pass.maxFare,
        verificationStatus = (.verificationStatus) <$> mbPassDetails,
        formVerificationConfig = pass.formVerificationConfig,
        referenceNumber = (.referenceNumber) =<< mbPassDetails,
        minTripsAllowingOverlap = pass.minTripsAllowingOverlap,
        minDaysToSuggestRenewal = pass.minDaysToSuggestRenewal,
        timeOverlappingFrfsBookingsLimit = pass.timeOverlappingFrfsBookingsLimit,
        dynamicDayCount = pass.dynamicDayCount,
        dayCountRecommendations = pass.dayCountRecommendations,
        routePassConfig = mbRoutePassConfig,
        passTypeId = Just pass.passTypeId,
        tags,
        rules,
        termsUrl = pass.termsUrl,
        maxSwitchCount = Just maxSwitchCount,
        topUpRecommendations = mbPointsConfig >>= (.topUpRecommendations),
        bonusPercentage = mbPointsConfig >>= (.bonusPercentage)
      }

-- Build Pass API Entity from PurchasedPass snapshot (for viewing purchased passes)
buildPassAPIEntityFromPurchasedPass ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Maybe Lang.Language ->
  Id.Id DP.Person ->
  DPurchasedPass.PurchasedPass ->
  Int ->
  Maybe DPurchasedPassPayment.PurchasedPassPayment ->
  Maybe (Id.Id DPass.Pass) ->
  m PassAPI.PassAPIEntity
buildPassAPIEntityFromPurchasedPass mbLanguage _personId purchasedPass maxSwitchCount mbPayment mbPassId = do
  -- Reconstruct Pass.Benefit from flattened benefitType and benefitValue
  let benefit = case (purchasedPass.benefitType, purchasedPass.benefitValue) of
        (Nothing, _) -> Nothing
        (Just DPurchasedPass.FullSaving, _) -> Just DPass.FullSaving
        (Just DPurchasedPass.FixedSaving, Just value) -> Just (DPass.FixedSaving value)
        (Just DPurchasedPass.PercentageSaving, Just value) -> Just (DPass.PercentageSaving value)
        _ -> Nothing

  let language = fromMaybe Lang.ENGLISH mbLanguage
  let passId = fromMaybe (Id.cast purchasedPass.id) mbPassId
  let moid = purchasedPass.merchantOperatingCityId
  name <- optionalTranslatedText purchasedPass.passName <$> QT.findTextByKey moid (Just language) (Untyped_Key (mkPassMessageKey passId "name"))
  benefitDescription <- translatedTextWithFallback purchasedPass.benefitDescription <$> QT.findTextByKey moid (Just language) (Untyped_Key (mkPassMessageKey passId "benefitDescription"))
  description <- optionalTranslatedText purchasedPass.passDescription <$> QT.findTextByKey moid (Just language) (Untyped_Key (mkPassMessageKey passId "description"))
  let routeOriginalAmount = do
        payment <- mbPayment
        farePerTicket <- payment.maximumOverrideableFarePerTicket
        DPassOverrideConfig.PassTicketBenefit soldConfig <- payment.overrideBenefitConfigJson >>= DPassOverrideConfig.firstEntry
        tripsBought <- soldConfig.benefit.maximumTripCount <|> soldConfig.pricing.unlimitedPricedTripCount
        pure (farePerTicket * fromIntegral tripsBought)
      catalogOriginalAmount = case benefit of
        Just DPass.FullSaving -> purchasedPass.passAmount
        Just (DPass.FixedSaving value) -> purchasedPass.passAmount + value
        Just (DPass.PercentageSaving percentage) -> purchasedPass.passAmount / (1 - (percentage / 100))
        Nothing -> purchasedPass.passAmount
      originalAmount = fromMaybe catalogOriginalAmount routeOriginalAmount
  return $
    PassAPI.PassAPIEntity
      { id = Id.cast purchasedPass.id,
        amount = originalAmount, -- Doing this so that UI it shows the original amount instead of the discounted amount.
        originalAmount = originalAmount,
        savings = Nothing,
        benefit = benefit,
        benefitDescription = textAsReceived benefitDescription,
        vehicleServiceTierType = purchasedPass.applicableVehicleServiceTiers,
        vehicleType = purchasedPass.vehicleType,
        maxTrips = purchasedPass.maxValidTrips,
        maxDays = purchasedPass.maxValidDays,
        frfsOverrideConfig = Nothing,
        frfsCancelLimit = Nothing,
        description = textAsReceived <$> description,
        documentsRequired = [],
        eligibility = True,
        name = textAsReceived <$> name,
        code = purchasedPass.passCode,
        offer = Nothing,
        autoApply = False, -- Auto-apply not relevant for already purchased passes
        minFare = Nothing,
        maxFare = Nothing,
        verificationStatus = Nothing,
        formVerificationConfig = Nothing,
        referenceNumber = Nothing,
        -- Built from the PurchasedPass snapshot, which carries no catalog config columns.
        minTripsAllowingOverlap = Nothing,
        minDaysToSuggestRenewal = Nothing,
        timeOverlappingFrfsBookingsLimit = Nothing,
        dynamicDayCount = Nothing,
        dayCountRecommendations = Nothing,
        routePassConfig = Nothing,
        passTypeId = Just purchasedPass.passTypeId,
        tags = Nothing,
        rules = Nothing,
        termsUrl = Nothing,
        maxSwitchCount = Just maxSwitchCount,
        -- Catalog-only: the app reads these from availablePasses, not from a purchased pass.
        topUpRecommendations = Nothing,
        bonusPercentage = Nothing
      }

-- Build PurchasedPass API Entity
buildPurchasedPassAPIEntity ::
  (MonadFlow m, Forkable m, EsqDBFlow m r, CacheFlow m r, IssueManagement.Storage.BeamFlow.BeamFlow m r, CoreMetrics m, HasShortDurationRetryCfg r c, Redis.HedisFlow m r, FinanceBeamFlow.BeamFlow m r) =>
  Maybe Lang.Language ->
  DP.Person ->
  Maybe Text ->
  DT.Day ->
  DPurchasedPass.PurchasedPass ->
  m PassAPI.PurchasedPassAPIEntity
buildPurchasedPassAPIEntity mbLanguage person mbDeviceId today purchasedPass = do
  (deviceMismatch, deviceSwitchAllowed) <- deviceStatusFor mbDeviceId purchasedPass -- mbDeviceId is Nothing only for dashboard
  passType <- B.runInReplica $ QPassType.findById purchasedPass.passTypeId >>= fromMaybeM (PassTypeNotFound purchasedPass.passTypeId.getId)
  passCategory <- getOneConfig (PassCategoryDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId, configId = Just passType.passCategoryId.getId}) (Just (maybeToList <$> B.runInReplica (QPassCategory.findById passType.passCategoryId))) >>= fromMaybeM (PassCategoryNotFound passType.passCategoryId.getId)
  -- One read of the pass's payments: a purse gains a payment on every top-up, and each list below is a view of it.
  allPayments <- QPurchasedPassPayment.findAllByPurchasedPassId purchasedPass.id
  let paymentsByStartDate = sortOn (.startDate) allPayments
      futureRenewals = filter (\p -> p.status == DPurchasedPass.PreBooked && p.startDate >= purchasedPass.endDate) paymentsByStartDate
      mbActivePayment
        | purchasedPass.status == DPurchasedPass.Active = find (\p -> p.status == DPurchasedPass.Active && p.endDate >= today) paymentsByStartDate
        | otherwise = Nothing
  let mbReUploadWindow = if purchasedPass.status == DPurchasedPass.Active then passType.photoReUploadTimeLimit else Nothing
  let tripsLeft = case purchasedPass.maxValidTrips of
        Just maxTrips -> Just $ max 0 (maxTrips - fromMaybe 0 purchasedPass.usedTripCount)
        Nothing -> Nothing

  liveTerms <-
    sortOn (\p -> (p.startDate, Down (fromMaybe maxBound p.availableTripCount)))
      <$> QPurchasedPassPayment.findAllByPurchasedPassIdAndStatus
        Nothing
        Nothing
        purchasedPass.id
        [DPurchasedPass.Active, DPurchasedPass.PreBooked]
        today
  let mbLivePayment = listToMaybe liveTerms
  (mbPayment, mbLatestPayment) <-
    case mbLivePayment of
      Just live -> pure (Just live, Just live)
      Nothing -> do
        payments <- sortOn (Down . (.endDate)) <$> QPurchasedPassPayment.findAllByPurchasedPassId purchasedPass.id
        pure (find ((== DPurchasedPass.Expired) . (.status)) payments, listToMaybe payments)
  mbOverridePass <- maybe (pure Nothing) CQPass.findById (mbPayment >>= (.passId))
  mbBenefit <- case (mbPayment, mbOverridePass) of
    (Just payment, Just overridePass) -> FRFSPassOverride.benefitForPayment payment overridePass
    _ -> pure Nothing
  availableTripCount <- case (mbPayment, mbBenefit) of
    (Just payment, Just benefit) -> FRFSPassOverride.remainingTrips payment benefit
    _ -> pure Nothing
  let unlimitedTripCount = maybe False FRFSPassOverride.isUnlimitedBenefit mbBenefit
  mbRoutePass <- maybe (pure Nothing) (buildRoutePassAPIEntity mbOverridePass) mbPayment

  maxSwitchCount <- getMaxSwitchCount purchasedPass.passTypeId
  passAPIEntity <- buildPassAPIEntityFromPurchasedPass mbLanguage person.id purchasedPass maxSwitchCount mbPayment ((mbPayment >>= (.passId)) <|> (mbLatestPayment >>= (.passId)))
  let passDetailsEntity =
        PassAPI.PassDetailsAPIEntity
          { category = buildPassCategoryAPIEntity passCategory,
            passType = buildPassTypeAPIEntity passType,
            passDetails = passAPIEntity {PassAPI.frfsOverrideConfig = mkFrfsOverrideConfig <$> mbBenefit, PassAPI.maxDays = (mbPayment >>= (.validityDays)) <|> purchasedPass.maxValidDays}
          }

  let reUploadValidTill = do
        reUploadWindow <- mbReUploadWindow
        activatedAt <- purchasedPass.activatedAt
        pure $ DT.addUTCTime (secondsToNominalDiffTime reUploadWindow) activatedAt

  mbLastVerified <- QPassVerifyTransaction.findLastVerifiedVehicleNumberByPurchasePassId purchasedPass.id
  let lastVerifiedVehicleNumber = fmap fst mbLastVerified
  let isAutoVerified = (mbLastVerified >>= snd) == Just True
  -- A One Pass purse never "renews" or "overlaps": several live top-up terms funding the same
  -- wallet are normal, not the anomaly these two lists exist to surface for a trip-metered pass.
  isPointsBased <- maybe (pure False) (fmap isJust . FRFSPassOverride.pointsConfigForPayment) mbPayment
  futureRenewalEntities <- if isPointsBased then pure [] else buildPurchasedPassPaymentAPIEntities futureRenewals
  let overlappingTerms
        | isPointsBased = []
        | otherwise = case mbLivePayment of
          Nothing -> []
          Just primary ->
            filter (\t -> hasDateOverlap (t.startDate, t.endDate) (primary.startDate, primary.endDate)) (drop 1 liveTerms)
  overlappingPassEntities <- buildPurchasedPassPaymentAPIEntities overlappingTerms
  mbOnePass <- buildOnePassAPIEntity purchasedPass
  return $
    PassAPI.PurchasedPassAPIEntity
      { id = purchasedPass.id,
        passNumber = let s = show purchasedPass.passNumber in T.pack $ replicate (8 - length s) '0' ++ s,
        passEntity = passDetailsEntity,
        tripsLeft = tripsLeft,
        availableTripCount = availableTripCount,
        unlimitedTripCount = unlimitedTripCount,
        purchasedPassPaymentId = (.id) <$> mbPayment,
        lastVerifiedVehicleNumber,
        isAutoVerified,
        status = purchasedPass.status,
        startDate = purchasedPass.startDate,
        deviceMismatch,
        deviceSwitchAllowed,
        profilePicture = purchasedPass.profilePicture <|> person.profilePicture,
        passPhotoMediaId = purchasedPass.passPhotoMediaId,
        daysToExpire = daysToExpire,
        purchaseDate = DT.utctDay purchasedPass.createdAt,
        expiryDate = purchasedPass.endDate,
        neverExpires = isPointsBased,
        isPreferredSourceAndDestinationSet = isJust purchasedPass.preferredDestination && isJust purchasedPass.preferredSource,
        futureRenewals = futureRenewalEntities,
        overlappingPasses = overlappingPassEntities,
        photoUploadTimeLimit = reUploadValidTill,
        photoChangedCount = mbActivePayment >>= (.passPhotoChangeCount),
        maxPhotoChangeConfigCount = passType.maxPhotoChangeLimit,
        routePass = mbRoutePass,
        onePass = mbOnePass
      }

passTypeLabel :: Maybe DPassType.PassEnum -> Text
passTypeLabel = maybe "UNKNOWN" show

-- Webhook Handler for Pass Payment Status Updates
passOrderStatusHandler ::
  (HasFlowEnv m r '["smsCfg" ::: SmsConfig, "kafkaProducerTools" ::: KafkaProducerTools], MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r, Redis.HedisFlow m r, HasBAPMetrics m r, FinanceBeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  Id.Id DOrder.PaymentOrder ->
  Id.Id DM.Merchant ->
  Payment.TransactionStatus ->
  m (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)
passOrderStatusHandler paymentOrderId _merchantId status = do
  logInfo $ "Pass payment webhook handler called for paymentOrderId: " <> paymentOrderId.getId
  mbPurchasedPassPayment <- QPurchasedPassPayment.findOneByPaymentOrderId paymentOrderId
  mbPurchasedPass <- maybe (pure Nothing) (QPurchasedPass.findById . (.purchasedPassId)) mbPurchasedPassPayment
  mbRiderConfig <- maybe (pure Nothing) (\purchasedPass -> getConfig (RiderConfigDimensions {merchantOperatingCityId = purchasedPass.merchantOperatingCityId.getId}) Nothing) mbPurchasedPass
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  istTime <- getLocalCurrentTime timeDiffFromUtc
  let today = DT.utctDay istTime
  case (mbPurchasedPassPayment, mbPurchasedPass) of
    (Just purchasedPassPayment, Just purchasedPass) -> do
      let isDashboard = fromMaybe False purchasedPassPayment.isDashboard
      let hasProfilePicture = isJust purchasedPass.profilePicture || isJust purchasedPass.passPhotoMediaId
      photoRequired <- passRequiresDocument DPass.ProfilePicture purchasedPassPayment
      let mbPassStatus = convertPaymentStatusToPurchasedPassStatus (hasProfilePicture || not photoRequired) (purchasedPassPayment.startDate > DT.utctDay istTime) status
      let activeLikeStatuses = [DPurchasedPass.Active, DPurchasedPass.PreBooked, DPurchasedPass.PhotoPending]
      let refundStatuses = [DPurchasedPass.RefundPending, DPurchasedPass.RefundInitiated, DPurchasedPass.RefundFailed, DPurchasedPass.Refunded]
      mbDuplicateActivePayment <-
        case mbPassStatus of
          Just s
            | s `elem` activeLikeStatuses
                && purchasedPassPayment.status `notElem` (activeLikeStatuses ++ refundStatuses) -> do
              otherActivePayments <-
                QPurchasedPassPayment.findAllByPurchasedPassIdAndStatus
                  Nothing
                  Nothing
                  purchasedPass.id
                  activeLikeStatuses
                  purchasedPassPayment.startDate
              let overlappingActivePayments =
                    filter
                      ( \p ->
                          p.id /= purchasedPassPayment.id
                            && hasDateOverlap (p.startDate, p.endDate) (purchasedPassPayment.startDate, purchasedPassPayment.endDate)
                      )
                      otherActivePayments
              -- The spent-down term that let this renewal be purchased must not also mark the
              -- renewal a duplicate: that would auto-refund a payment the rider was told to make.
              listToMaybe <$> filterM (fmap not . allowsOverlappingPurchase) overlappingActivePayments
          _ -> pure Nothing
      case mbDuplicateActivePayment of
        Just existingActive -> do
          logInfo $
            "Duplicate overlapping active pass payment detected for paymentOrderId: " <> paymentOrderId.getId
              <> ", purchasedPassId: "
              <> purchasedPass.id.getId
              <> ", existing active paymentId: "
              <> existingActive.id.getId
              <> ". Marking this payment as RefundPending for auto-refund."
          return (DPayment.FulfillmentRefundPending, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
        Nothing -> do
          -- Don't re-activate this payment if it's already in a refund flow — a late CHARGED
          -- replay would otherwise flip Refunded/RefundPending/etc. back to Active, silently
          -- diverging from the refund outcome. Guard is on the payment row's own status only:
          -- a pass-level refund state can come from a different payment (e.g., prior refund of
          -- Payment A), which shouldn't block a legitimate retry via Payment B.
          let isPaymentInRefundFlow = purchasedPassPayment.status `elem` refundStatuses
          whenJust mbPassStatus $ \passStatus -> unless isPaymentInRefundFlow $ do
            when (purchasedPassPayment.status `notElem` activeLikeStatuses) $ do
              QPurchasedPassPayment.updateStatusByOrderId passStatus paymentOrderId
              Metrics.incrementFRFSPassPaymentCount purchasedPassPayment.merchantId.getId purchasedPassPayment.merchantOperatingCityId.getId (passTypeLabel purchasedPassPayment.passEnum) (show passStatus)
              when (passStatus == DPurchasedPass.Active) $ do
                activatedAt <- getCurrentTime
                QPurchasedPassPayment.updateActivatedAt (Just activatedAt) purchasedPassPayment.id
              when (passStatus `elem` activeLikeStatuses && isDashboard) $ do
                void $ withTryCatch "sendPassPurchasedSuccessMessage" $ sendPassPurchasedSuccessMessage purchasedPass.personId purchasedPass.merchantId purchasedPass.merchantOperatingCityId (fromMaybe "" purchasedPass.passName)
            when (purchasedPass.status `notElem` activeLikeStatuses) $ do
              QPurchasedPass.updatePurchaseData purchasedPass.id purchasedPassPayment.startDate purchasedPassPayment.endDate passStatus purchasedPassPayment.benefitDescription purchasedPassPayment.benefitType purchasedPassPayment.benefitValue purchasedPassPayment.amount (Just purchasedPassPayment.orderId)
              when (passStatus == DPurchasedPass.Active) $ do
                activatedAt <- getCurrentTime
                QPurchasedPass.updateActivatedAt (Just activatedAt) purchasedPass.id
              when (passStatus `elem` activeLikeStatuses) $ do
                recordStatsResult <-
                  withTryCatch "passOrderStatusHandler:recordPersonPTStats" $ do
                    person <- QPerson.findById purchasedPass.personId >>= fromMaybeM (PersonNotFound purchasedPass.personId.getId)
                    purchaseEvent <-
                      SPUS.mkPurchaseEvent
                        person
                        Nothing
                        Nothing
                        DPUS.PASS
                        (Just purchasedPass.passTypeId)
                        Nothing
                        purchasedPass.merchantId
                        purchasedPass.merchantOperatingCityId
                    void $ SPUS.recordPurchase purchaseEvent
                case recordStatsResult of
                  Right () -> pure ()
                  Left err -> logError $ "Failed to record PersonPTStats for purchasedPass " <> purchasedPass.id.getId <> ": " <> show err
            when (passStatus `elem` activeLikeStatuses) $ do
              when (isJust purchasedPassPayment.profilePicture) $ QPurchasedPass.updateProfilePictureById purchasedPassPayment.profilePicture purchasedPass.id
              void $ withTryCatch "passOrderStatusHandler:registerHasPass" (FRFSPassOverride.registerHasPass purchasedPass.personId purchasedPassPayment.endDate)
              -- Active only: the purse is shared across every term of this pass, so crediting a term
              -- that has not started would let today's term spend next month's allowance. A pre-booked
              -- term is granted when DailyPassStatusUpdate activates it.
              when (passStatus == DPurchasedPass.Active) $
                void $ withTryCatch "passOrderStatusHandler:grantOnePassPoints" (grantOnePassPointsIfApplicable purchasedPassPayment)
              -- Don't touch passPhotoMediaId here: the async upload writes it to the payment row,
              -- and the pass-list reconcile (updatePurchasedPass) is the single owner that projects
              -- it onto the pass at each transition — so the webhook never races the upload for it.
              when (passStatus == DPurchasedPass.Active && purchasedPassPayment.startDate <= today && purchasedPassPayment.endDate >= today) $
                QPurchasedPass.updatePurchaseData purchasedPass.id purchasedPassPayment.startDate purchasedPassPayment.endDate passStatus purchasedPassPayment.benefitDescription purchasedPassPayment.benefitType purchasedPassPayment.benefitValue purchasedPassPayment.amount (Just purchasedPassPayment.orderId)
          case purchasedPassPayment.status of
            DPurchasedPass.RefundPending -> return (DPayment.FulfillmentRefundPending, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
            DPurchasedPass.RefundInitiated -> return (DPayment.FulfillmentRefundInitiated, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
            DPurchasedPass.RefundFailed -> return (DPayment.FulfillmentRefundFailed, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
            DPurchasedPass.Refunded -> return (DPayment.FulfillmentRefunded, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
            DPurchasedPass.Failed -> return (DPayment.FulfillmentFailed, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
            _ -> do
              case mbPassStatus of
                Just DPurchasedPass.Active -> return (DPayment.FulfillmentSucceeded, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
                Just DPurchasedPass.PreBooked -> return (DPayment.FulfillmentSucceeded, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
                Just DPurchasedPass.PhotoPending -> return (DPayment.FulfillmentSucceeded, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
                Just DPurchasedPass.Expired -> return (DPayment.FulfillmentSucceeded, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
                Just DPurchasedPass.Failed -> return (DPayment.FulfillmentFailed, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
                Just DPurchasedPass.RefundPending -> return (DPayment.FulfillmentRefundPending, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
                Just DPurchasedPass.RefundInitiated -> return (DPayment.FulfillmentRefundInitiated, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
                Just DPurchasedPass.RefundFailed -> return (DPayment.FulfillmentRefundFailed, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
                Just DPurchasedPass.Refunded -> return (DPayment.FulfillmentRefunded, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
                _ -> return (DPayment.FulfillmentPending, Just purchasedPass.id.getId, Just purchasedPassPayment.id.getId)
    _ -> do
      logError $ "Purchased pass not found for paymentOrderId: " <> paymentOrderId.getId
      return (DPayment.FulfillmentPending, Nothing, Nothing)
  where
    convertPaymentStatusToPurchasedPassStatus photoSatisfied futureDatePass = \case
      Payment.CHARGED -> if photoSatisfied then if futureDatePass then Just DPurchasedPass.PreBooked else Just DPurchasedPass.Active else Just DPurchasedPass.PhotoPending
      -- There can be a CHARGED transaction for Same Order even on Failure, so we should not mark the Pass as FAILED.
      -- Payment.AUTHENTICATION_FAILED -> Just DPurchasedPass.Failed
      -- Payment.AUTHORIZATION_FAILED -> Just DPurchasedPass.Failed
      -- Payment.JUSPAY_DECLINED -> Just DPurchasedPass.Failed
      Payment.CANCELLED -> Just DPurchasedPass.Failed
      Payment.AUTO_REFUNDED -> Just DPurchasedPass.Refunded
      _ -> Nothing

    sendPassPurchasedSuccessMessage :: (HasFlowEnv m r '["smsCfg" ::: SmsConfig, "kafkaProducerTools" ::: KafkaProducerTools], MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Id.Id DP.Person -> Id.Id DM.Merchant -> Id.Id DMOC.MerchantOperatingCity -> Text -> m ()
    sendPassPurchasedSuccessMessage personId merchantId merchantOpCityId passName = do
      person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
      mbPhoneNumber <- decrypt `mapM` person.mobileNumber
      whenJust mbPhoneNumber $ \phoneNumber -> do
        let countryCode = fromMaybe "+91" person.mobileCountryCode
            phoneNumberWithCountryCode = countryCode <> phoneNumber
        withLogTag ("sending Pass Purchased Success SMS" <> Id.getId person.id) $ do
          buildSmsReq <- MessageBuilder.buildPassSuccessMessage merchantOpCityId person.language $ MessageBuilder.BuildPassSuccessMessage {passName}
          Sms.sendSMS merchantId merchantOpCityId (buildSmsReq phoneNumberWithCountryCode)
            >>= Sms.checkSmsResult

-- | Credit a One Pass purse for a term that has just become usable; a no-op for any other pass.
-- Idempotent on the term id, so the purchase webhook and the daily activation job can both call it.
-- Nothing retries a grant that failed here.
grantOnePassPointsIfApplicable ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    Redis.HedisFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r
  ) =>
  DPurchasedPassPayment.PurchasedPassPayment ->
  m ()
grantOnePassPointsIfApplicable term =
  FRFSPassOverride.pointsConfigForPayment term >>= \case
    Nothing -> pure ()
    Just pointsConfig ->
      PassPoints.grantPoints term (DPassOverrideConfig.bonusPercentage pointsConfig) >>= \case
        Left err -> logError $ "Pass: One Pass grant refused termId=" <> term.id.getId <> " err=" <> show err
        Right _ -> pure ()

updatePurchasedPass ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    IssueManagement.Storage.BeamFlow.BeamFlow m r,
    MonadReader r m,
    HasField "s3Env" r (S3.S3Env m)
  ) =>
  Maybe Version ->
  DPurchasedPass.PurchasedPass ->
  DT.Day ->
  UTCTime ->
  m (DPurchasedPass.PurchasedPass, Maybe DPurchasedPassPayment.PurchasedPassPayment, Bool)
-- Reconcile the pass against its latest payment term, lazily activating a PhotoPending pass once
-- its photo is attached. uploadProfilePicture is attach-only and writes the media id onto the
-- payment row (never the pass row), so this read path owns both the PhotoPending -> Active/PreBooked
-- transition and the normal term-based reconcile. Date-expired PhotoPending passes fall through to
-- the expiry fallback below.
updatePurchasedPass mbClientSdkVersion purchasedPass today now = do
  mbRefilledPhoto <- refillProfilePictureFromS3 mbClientSdkVersion purchasedPass

  let liveStatuses = [DPurchasedPass.PreBooked, DPurchasedPass.Active, DPurchasedPass.PhotoPending]
  latestPayments <-
    sortOn (\p -> (p.startDate, Down (fromMaybe maxBound p.availableTripCount)))
      <$> QPurchasedPassPayment.findAllByPurchasedPassIdAndStatus
        Nothing
        Nothing
        purchasedPass.id
        liveStatuses
        today

  photoRequired <- maybe (pure True) (passRequiresDocument DPass.ProfilePicture) (listToMaybe latestPayments)

  case listToMaybe latestPayments of
    Just firstPayment ->
      let newProfilePicture = firstPayment.profilePicture <|> mbRefilledPhoto <|> purchasedPass.profilePicture

          isChangedProfilePicture = newProfilePicture /= purchasedPass.profilePicture

          hasPhoto =
            isJust firstPayment.passPhotoMediaId
              || isJust purchasedPass.passPhotoMediaId
              || isJust newProfilePicture

          newStatus
            | firstPayment.endDate < today = DPurchasedPass.Expired
            | not hasPhoto && photoRequired = DPurchasedPass.PhotoPending
            | firstPayment.startDate <= today = DPurchasedPass.Active
            | otherwise = DPurchasedPass.PreBooked

          newActivatedAt
            | newStatus /= DPurchasedPass.Active = purchasedPass.activatedAt
            | (firstPayment.status == DPurchasedPass.PreBooked || firstPayment.status == DPurchasedPass.PhotoPending) && newStatus == DPurchasedPass.Active = Just now
            | maybe False (\activatedAt -> firstPayment.startDate > DT.utctDay activatedAt) purchasedPass.activatedAt = Just now
            | otherwise = purchasedPass.activatedAt

          newPass =
            purchasedPass
              { DPurchasedPass.startDate = firstPayment.startDate,
                DPurchasedPass.endDate = firstPayment.endDate,
                DPurchasedPass.status = newStatus,
                DPurchasedPass.passPhotoMediaId = firstPayment.passPhotoMediaId <|> purchasedPass.passPhotoMediaId,
                DPurchasedPass.usedTripCount = Just 0,
                DPurchasedPass.deviceSwitchCount = 0,
                DPurchasedPass.updatedAt = now,
                DPurchasedPass.activatedAt = newActivatedAt,
                DPurchasedPass.profilePicture = newProfilePicture
              }

          newPassPayment =
            firstPayment
              { DPurchasedPassPayment.status = newStatus,
                DPurchasedPassPayment.updatedAt = now,
                DPurchasedPassPayment.activatedAt = newActivatedAt
              }

          hasChanged =
            purchasedPass.status /= newStatus
              || firstPayment.status /= newStatus
              || firstPayment.passPhotoMediaId /= purchasedPass.passPhotoMediaId
              || purchasedPass.activatedAt /= newActivatedAt
              || isChangedProfilePicture
       in return (newPass, Just newPassPayment, hasChanged)
    Nothing
      | purchasedPass.status `elem` liveStatuses
          && purchasedPass.endDate < today ->
        return (purchasedPass {DPurchasedPass.status = DPurchasedPass.Expired, DPurchasedPass.updatedAt = now}, Nothing, True)
      | otherwise -> return (purchasedPass, Nothing, False)

-- ToDo: needs to be removed once the desired state is attained.
refillProfilePictureFromS3 ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    IssueManagement.Storage.BeamFlow.BeamFlow m r,
    MonadReader r m,
    HasField "s3Env" r (S3.S3Env m)
  ) =>
  Maybe Version ->
  DPurchasedPass.PurchasedPass ->
  m (Maybe Text)
refillProfilePictureFromS3 mbClientSdkVersion purchasedPass =
  case purchasedPass.passPhotoMediaId of
    Just mediaId | isNothing purchasedPass.profilePicture -> do
      mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = purchasedPass.merchantOperatingCityId.getId}) Nothing

      let mbPassExtraConfig = mbRiderConfig >>= (.passExtraConfig)
          refillEnabled = (mbPassExtraConfig >>= (.profilePhotoRefill)) == Just True
          mbMaxSdkVersion = (either (const Nothing) Just . textToVersion) =<< (mbPassExtraConfig >>= (.profilePhotoRefillMaxSdkVersion))
          isLegacyClient = case (mbClientSdkVersion, mbMaxSdkVersion) of
            (Just clientVersion, Just maxVersion) -> clientVersion < maxVersion
            _ -> False
      if not (refillEnabled && isLegacyClient)
        then return Nothing
        else
          ( do
              base64Photo <- toPassPhotoDataUri <$> fetchPassPhotoFromS3 purchasedPass.personId mediaId
              QPurchasedPass.updateProfilePictureById (Just base64Photo) purchasedPass.id
              return (Just base64Photo)
          )
            -- A missing or unreadable S3 object degrades to "no photo"; it must never fail the pass list.
            `catch` \(e :: SomeException) -> do
              logError $ "Pass photo refill failed for purchased pass " <> purchasedPass.id.getId <> ": " <> show e
              return Nothing
    _ -> return Nothing

toPassPhotoDataUri :: Text -> Text
toPassPhotoDataUri base64Photo
  | "data:" `T.isPrefixOf` base64Photo = base64Photo
  | otherwise = "data:image/jpeg;base64," <> base64Photo

getMultimodalPassList ::
  ( ( Kernel.Prelude.Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Maybe Text ->
    Maybe Text ->
    Kernel.Prelude.Maybe Lang.Language ->
    Maybe Int ->
    Maybe Int ->
    Maybe DPurchasedPass.StatusType ->
    Environment.Flow [PassAPI.PurchasedPassAPIEntity]
  )
getMultimodalPassList = getMultimodalPassListUtil False

getMultimodalPassListUtil ::
  Bool ->
  ( Kernel.Prelude.Maybe (Id.Id DP.Person),
    Id.Id DM.Merchant
  ) ->
  Maybe Text ->
  Maybe Text ->
  Kernel.Prelude.Maybe Lang.Language ->
  Maybe Int ->
  Maybe Int ->
  Maybe DPurchasedPass.StatusType ->
  Environment.Flow [PassAPI.PurchasedPassAPIEntity]
getMultimodalPassListUtil isDashboard (mbCallerPersonId, merchantId) mbDeviceIdParam mbImeiParam mbLanguage mbLimitParam mbOffsetParam mbStatusParam = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mbDeviceId <- if isDashboard then return Nothing else Just <$> getDeviceId person mbDeviceIdParam mbImeiParam

  let mbStatus = case mbStatusParam of
        Just DPurchasedPass.Active -> Just [DPurchasedPass.Active, DPurchasedPass.PreBooked, DPurchasedPass.Expired, DPurchasedPass.PhotoPending]
        Just s -> Just [s]
        Nothing -> Nothing

  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  istTime <- getLocalCurrentTime timeDiffFromUtc
  let today = DT.utctDay istTime
  now <- getCurrentTime

  passEntities <- QPurchasedPass.findAllByPersonIdWithFilters personId merchantId mbStatus mbLimitParam mbOffsetParam

  let liveEndDates = map (.endDate) $ filter (\p -> p.status `elem` [DPurchasedPass.Active, DPurchasedPass.PreBooked]) passEntities
  unless (null liveEndDates) $
    void $
      withTryCatch "getMultimodalPassListUtil:registerHasPass" $
        FRFSPassOverride.registerHasPass personId (maximum liveEndDates)

  -- Process each pass and apply updates in-memory to ensure we return the latest state
  -- without relying on read replica synchronization
  updatedPassEntities <- forM passEntities $ \purchasedPass -> do
    (updatedPass, mbPayment, shouldUpdateDB) <- updatePurchasedPass person.clientSdkVersion purchasedPass today now
    QPurchasedPassPayment.expireOlderPaymentsByPurchasedPassId purchasedPass.id today
    when shouldUpdateDB $ do
      case (updatedPass.status, mbPayment) of
        (DPurchasedPass.Expired, _) ->
          QPurchasedPass.updateStatusById DPurchasedPass.Expired purchasedPass.id
        (_, Just firstPreBookedPayment) -> do
          QPurchasedPassPayment.updateStatusByOrderId updatedPass.status firstPreBookedPayment.orderId
          QPurchasedPass.updatePurchaseData purchasedPass.id updatedPass.startDate updatedPass.endDate updatedPass.status updatedPass.benefitDescription updatedPass.benefitType updatedPass.benefitValue updatedPass.passAmount (Just firstPreBookedPayment.orderId)
          -- Refresh the SDK version of the client that drove this transition. Inside shouldUpdateDB
          -- so it fires only on real transitions, never on every pass-list read.
          QPurchasedPassPayment.updateSdkVersionByOrderId person.clientSdkVersion firstPreBookedPayment.orderId
          when (purchasedPass.activatedAt /= updatedPass.activatedAt) $ do
            QPurchasedPass.updateActivatedAt updatedPass.activatedAt purchasedPass.id
            QPurchasedPassPayment.updateActivatedAt firstPreBookedPayment.activatedAt firstPreBookedPayment.id
          when (updatedPass.profilePicture /= purchasedPass.profilePicture) $
            QPurchasedPass.updateProfilePictureById updatedPass.profilePicture purchasedPass.id
          -- Project the activating term's photo onto the pass. whenJust-guarded so a photo-less
          -- renewal payment can't null out an existing pass photo.
          whenJust firstPreBookedPayment.passPhotoMediaId $ \paymentPhotoMediaId ->
            QPurchasedPass.updatePassPhotoMediaIdById (Just paymentPhotoMediaId) purchasedPass.id
        _ -> return ()

    return updatedPass

  let allActivePurchasedPasses =
        HM.elems $
          foldr
            ( \el acc ->
                case HM.lookup el.passTypeId acc of
                  Just _ ->
                    case mbDeviceId of
                      Just deviceId | el.deviceId == deviceId -> HM.insert el.passTypeId el acc
                      _ -> acc
                  Nothing -> HM.insert el.passTypeId el acc
            )
            HM.empty
            updatedPassEntities

  -- Always show all passes regardless of device. The deviceMismatch flag in
  -- PurchasedPassAPIEntity will inform the UI which passes need device switching.
  -- Previously, passes from other devices were hidden if any pass (even Pending)
  -- existed for the current device, preventing users from switching older active passes.
  purchasedPassAPIEntities <- mapM (buildPurchasedPassAPIEntity mbLanguage person mbDeviceId today) allActivePurchasedPasses
  let hasActivePass = any (\p -> p.status == DPurchasedPass.Active) purchasedPassAPIEntities
      isInactiveTouristPass p = p.passEntity.passType.passEnum == Just DPassType.TouristPass && p.status /= DPurchasedPass.Active
      isExpiredPass p = p.status == DPurchasedPass.Expired
      shouldFilter p = isInactiveTouristPass p || (hasActivePass && isExpiredPass p)
  pure $ filter (not . shouldFilter) purchasedPassAPIEntities

postMultimodalPassVerify ::
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Id.Id DPurchasedPass.PurchasedPass ->
    PassAPI.PassVerifyReq ->
    Environment.Flow APISuccess.APISuccess
  )
postMultimodalPassVerify (mbCallerPersonId, merchantId) purchasedPassId passVerifyReq = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  purchasedPass <- QPurchasedPass.findById purchasedPassId >>= fromMaybeM (PurchasedPassNotFound purchasedPassId.getId)
  unless (purchasedPass.personId == personId) $ throwError AccessDenied
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  istTime <- getLocalCurrentTime timeDiffFromUtc
  unless (purchasedPass.startDate <= DT.utctDay istTime) $ throwError (PassActivationNotReady purchasedPassId.getId $ "Pass will be active from " <> show purchasedPass.startDate)

  mbPassType <- CQPassType.findById purchasedPass.passTypeId
  let mbPassEnum = mbPassType >>= (.passEnum)
  mbStudentPassDetails <- case mbPassEnum of
    Just DPassType.StudentPass -> QPassDetails.findByPersonId purchasedPass.personId DPassType.StudentPass
    _ -> pure Nothing
  let isStudentPass = mbPassEnum == Just DPassType.StudentPass
  when isStudentPass $
    reserveStudentPassActivationSlot purchasedPass mbStudentPassDetails istTime
  let throwAndReleaseSlot :: PassError -> Environment.Flow a
      throwAndReleaseSlot err = do
        when isStudentPass $ rollbackStudentPassActivation purchasedPass
        throwError err

  integratedBPPConfigs <- SIBC.findAllIntegratedBPPConfig person.merchantOperatingCityId Enums.BUS DIBC.MULTIMODAL

  -- If autoActivated is requested, find the nearest fleet (vehicle number) from user location
  vehicleNumberToUse <-
    if fromMaybe False passVerifyReq.autoActivated
      then do
        case (passVerifyReq.currentLat, passVerifyReq.currentLon) of
          (Just lat, Just lon) -> do
            riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
            case integratedBPPConfigs of
              [] -> throwAndReleaseSlot (PassVerificationFailed purchasedPassId.getId "No integrated BPP config available for auto activation")
              (nearbyConfig : _) -> do
                buses <- FRFSJourneyUtils.getNearbyBusesFRFS (LatLong lat lon) riderConfig nearbyConfig
                let busesWithVehicle = filter (isJust . (.vehicle_number)) buses
                when (null busesWithVehicle) $ throwAndReleaseSlot (PassNoBusesNearby purchasedPassId.getId)

                -- Filter by purchased pass applicable service tiers
                let applicableTiers = purchasedPass.applicableVehicleServiceTiers
                busesFilteredByTier <-
                  if null applicableTiers
                    then return busesWithVehicle
                    else
                      filterM
                        ( \b ->
                            case b.vehicle_number of
                              Just v -> do
                                mbVehicleMetadata <- OTPRest.getVehicleMetadata nearbyConfig v (Just True)
                                return $ case mbVehicleMetadata of
                                  Nothing -> False
                                  Just metadata ->
                                    fromMaybe True metadata.isActuallyValid
                                      && metadata.serviceType `elem` applicableTiers
                              Nothing -> return False
                        )
                        busesWithVehicle

                when (null busesFilteredByTier) $ throwAndReleaseSlot (PassNoBusesNearby purchasedPassId.getId)

                let nearest = minimumBy (EHS.comparing (\b -> distanceBetweenInMeters (LatLong lat lon) (LatLong b.latitude b.longitude))) busesFilteredByTier
                case nearest.vehicle_number of
                  Just v -> return v
                  Nothing -> throwAndReleaseSlot (PassNoBusesNearby purchasedPassId.getId)
          _ -> throwAndReleaseSlot (PassVerificationFailed purchasedPassId.getId "Location is required for auto activation")
      else return passVerifyReq.vehicleNumber

  (integratedBPPConfig, vehicleInfo) <-
    JLU.getVehicleLiveRouteInfo integratedBPPConfigs vehicleNumberToUse (Just True)
      >>= maybe (throwAndReleaseSlot (PassInvalidVehicle purchasedPassId.getId vehicleNumberToUse)) pure
  when (fromMaybe True vehicleInfo.isActuallyValid) $ do
    unless (vehicleInfo.serviceType `elem` purchasedPass.applicableVehicleServiceTiers) $
      throwAndReleaseSlot $ PassVerificationFailed purchasedPassId.getId ("This pass is only valid for " <> purchasedPass.benefitDescription)
  routeStopMapping <-
    case vehicleInfo.routeCode of
      Just routeCode ->
        withTryCatch
          "passVerify:getRouteStopMappingByRouteCodeInMem"
          (OTPRest.getRouteStopMappingByRouteCodeInMem routeCode integratedBPPConfig)
          >>= \case
            Left _ -> return []
            Right rsm -> return rsm
      Nothing -> return []

  mbVerifyStatus <- case mbPassEnum of
    Just DPassType.StudentPass ->
      case mbStudentPassDetails of
        Nothing -> pure $ Just DPassVerifyTransaction.NOT_VERIFIED
        Just passDetails -> do
          riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
          pure $ Just $ verifyStudentPass passDetails vehicleInfo.routeCode routeStopMapping riderConfig
    _ -> pure Nothing

  let sourceStop =
        getNearestStop routeStopMapping passVerifyReq.currentLat passVerifyReq.currentLon
          <|> (listToMaybe routeStopMapping <&> (.stopCode))
      destinationStop = safeTail routeStopMapping <&> (.stopCode)
  id <- generateGUID
  now <- getCurrentTime
  let passVerifyTransaction =
        DPassVerifyTransaction.PassVerifyTransaction
          { id = id,
            purchasePassId = purchasedPassId,
            autoActivated = Just (fromMaybe False passVerifyReq.autoActivated),
            validTill = addUTCTime (intToNominalDiffTime (fromIntegral purchasedPass.verificationValidity)) now,
            verifiedAt = now,
            fleetId = vehicleNumberToUse,
            sourceStopCode = sourceStop,
            destinationStopCode = destinationStop,
            createdAt = now,
            updatedAt = now,
            merchantId = Just merchantId,
            merchantOperatingCityId = Just person.merchantOperatingCityId,
            isActuallyValid = Just $ fromMaybe True vehicleInfo.isActuallyValid,
            verificationStatus = mbVerifyStatus,
            passEnum = mbPassEnum
          }
  QPassVerifyTransaction.create passVerifyTransaction

  case mbVerifyStatus of
    Just DPassVerifyTransaction.NOT_VERIFIED ->
      throwAndReleaseSlot $ PassVerificationFailed purchasedPassId.getId "This pass is not valid for this bus route"
    Just _ -> pure ()
    Nothing -> pure ()

  return APISuccess.Success
  where
    safeTail :: [a] -> Maybe a
    safeTail [] = Nothing
    safeTail [_] = Nothing
    safeTail xs = Just (last xs)

    getNearestStop _ Nothing _ = Nothing
    getNearestStop _ _ Nothing = Nothing
    getNearestStop [] _ _ = Nothing
    getNearestStop routeStopMapping (Just currentLat) (Just currentLon) =
      let nearestStop =
            minimumBy
              ( EHS.comparing
                  ( \rsm ->
                      distanceBetweenInMeters (LatLong currentLat currentLon) rsm.stopPoint
                  )
              )
              routeStopMapping
       in Just nearestStop.stopCode

-- | Redis key for the per-person per-passType daily activation counter.
mkPassRouteActivationCountKey :: Id.Id DP.Person -> Id.Id DPassType.PassType -> Text
mkPassRouteActivationCountKey personId passTypeId =
  "PassRouteActivation:PersonId:" <> personId.getId <> ":PassTypeId:" <> passTypeId.getId

verifyStudentPass ::
  DPassDetails.PassDetails ->
  Maybe Text ->
  [SharedLogic.External.Nandi.Types.RouteStopMappingInMemoryServer] ->
  Domain.Types.RiderConfig.RiderConfig ->
  DPassVerifyTransaction.PassVerifiedStatus
verifyStudentPass passDetails mbBusRouteCode routeStopMapping riderConfig =
  let cfg = riderConfig.studentPassVerifyConfig
      thresholdMeters = maybe 2000 ((.distanceThresholdMeters) >>> getMeters) cfg
      minMatchingStops = maybe 0 (.minMatchingStops) cfg
      applicableRouteIds = filter (not . T.null) (map T.strip (fromMaybe [] passDetails.applicableRouteIds))
      primaryMatch = case T.strip <$> mbBusRouteCode of
        Just rc | not (T.null rc) -> rc `elem` applicableRouteIds
        _ -> False
   in if primaryMatch
        then DPassVerifyTransaction.FULLY_VERIFIED
        else
          let userStops = concatMap (\rp -> [rp.srcLatLong, rp.destLatLong]) passDetails.routePairs
              busStops = map (.stopPoint) routeStopMapping
              isWithinThreshold bus user =
                getMeters (highPrecMetersToMeters (distanceBetweenInMeters bus user)) <= thresholdMeters
              matchingStopCount = length [() | bus <- busStops, user <- userStops, isWithinThreshold bus user]
           in if matchingStopCount >= minMatchingStops
                then DPassVerifyTransaction.PARTIALLY_VERIFIED
                else DPassVerifyTransaction.NOT_VERIFIED

studentPassActivationLimit :: Maybe DPassDetails.PassDetails -> Int
studentPassActivationLimit mbPassDetails =
  let routePairCount = maybe 0 (length . (.routePairs)) mbPassDetails
   in if routePairCount > 0 then routePairCount else 6

reserveStudentPassActivationSlot ::
  DPurchasedPass.PurchasedPass ->
  Maybe DPassDetails.PassDetails ->
  DT.UTCTime ->
  Environment.Flow ()
reserveStudentPassActivationSlot purchasedPass mbPassDetails istTime = do
  let countKey = mkPassRouteActivationCountKey purchasedPass.personId purchasedPass.passTypeId
      activationLimit = studentPassActivationLimit mbPassDetails
  newCount <- Hedis.incr Hedis.ApproxCounter countKey
  let istOffset = 19800 :: NominalDiffTime
      tomorrowMidnightIST = DT.UTCTime (DT.addDays 1 (DT.utctDay istTime)) 0
      tomorrowMidnightUTC = DT.addUTCTime (negate istOffset) tomorrowMidnightIST
  now <- getCurrentTime
  let secsUntilMidnight = max 1 (round (DT.diffUTCTime tomorrowMidnightUTC now) :: Int)
  void $ Hedis.expire countKey secsUntilMidnight
  when (newCount > fromIntegral activationLimit) $ do
    void $ Hedis.decr Hedis.ApproxCounter countKey
    throwError (InvalidRequest "Pass activation limit reached for this pass type")

rollbackStudentPassActivation ::
  DPurchasedPass.PurchasedPass ->
  Environment.Flow ()
rollbackStudentPassActivation purchasedPass = do
  let countKey = mkPassRouteActivationCountKey purchasedPass.personId purchasedPass.passTypeId
  void $ Hedis.decr Hedis.ApproxCounter countKey

postMultimodalPassSwitchDeviceId ::
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    PassAPI.PassSwitchDeviceIdReq ->
    Environment.Flow APISuccess.APISuccess
  )
postMultimodalPassSwitchDeviceId (mbCallerPersonId, merchantId) req = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  Redis.whenWithLockRedisAndReturnValue ("PassSwitchDevice:PersonId:" <> personId.getId) 30 (switchDeviceIdLocked merchantId personId req) >>= \case
    Left _ -> throwError (InvalidRequest "Device switch already in progress, please try again")
    Right result -> return result

switchDeviceIdLocked :: Id.Id DM.Merchant -> Id.Id DP.Person -> PassAPI.PassSwitchDeviceIdReq -> Environment.Flow APISuccess.APISuccess
switchDeviceIdLocked merchantId personId req = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  deviceId <- getDeviceId person req.deviceId req.imeiNumber
  allActivePurchasedPasses <- QPurchasedPass.findAllByPersonIdWithFilters personId merchantId (Just [DPurchasedPass.Active, DPurchasedPass.PreBooked]) Nothing Nothing
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  istTime <- getLocalCurrentTime timeDiffFromUtc
  let today = DT.utctDay istTime

  let passesOnOtherDevice = filter (\p -> p.deviceId /= deviceId) allActivePurchasedPasses
  switchablePasses <- filterM (\p -> (p.deviceSwitchCount <) <$> getMaxSwitchCount p.passTypeId) passesOnOtherDevice
  when (null switchablePasses && not (null passesOnOtherDevice)) $
    throwError (InvalidRequest "Device switch limit has been reached for this pass")

  forM_ switchablePasses $ \purchasedPass -> do
    when (purchasedPass.deviceId /= deviceId) $ do
      -- Check if there are other passes with the same passTypeId that already have this deviceId.
      duplicatePasses <- QPurchasedPass.findAllByPersonIdAndPassTypeIdAndStatus personId merchantId purchasedPass.passTypeId [DPurchasedPass.Active, DPurchasedPass.PreBooked, DPurchasedPass.Pending, DPurchasedPass.PhotoPending]
      let otherDevicePasses = filter (\p -> p.id /= purchasedPass.id && p.deviceId == deviceId) duplicatePasses

      case otherDevicePasses of
        [] -> do
          -- No conflict, simply update the device ID
          QPurchasedPass.updateDeviceIdById deviceId (purchasedPass.deviceSwitchCount + 1) purchasedPass.id
        conflictingPasses -> do
          -- There are conflicting passes with the same device ID and passTypeId
          -- Need to determine which pass to retain
          let allPassesToConsider = purchasedPass : conflictingPasses
              -- Determine which pass to retain based on priority:
              -- 1. Currently active pass (startDate <= today && endDate >= today)
              -- 2. Future start date pass (startDate > today)
              -- 3. If both are active, keep the one with more remaining days
              passToRetain = selectPassToRetain today allPassesToConsider
              passesToDelete = filter (\p -> p.id /= passToRetain.id) allPassesToConsider

          -- Update the device ID on the retained pass
          QPurchasedPass.updateDeviceIdById deviceId (passToRetain.deviceSwitchCount + 1) passToRetain.id

          -- Migrate all PurchasedPassPayment records from deleted passes to the retained pass
          forM_ passesToDelete $ \passToDelete -> do
            QPurchasedPassPayment.updatePurchasedPassIdByOldPurchasedPassId passToRetain.id passToDelete.id
            -- Delete the non-retained pass
            QPurchasedPass.deleteById passToDelete.id

          logInfo $ "Merged duplicate passes for personId: " <> personId.getId <> ", retained pass: " <> passToRetain.id.getId <> ", deleted passes: " <> show (map (.id.getId) passesToDelete)

  return APISuccess.Success
  where
    -- Select the pass to retain based on priority rules
    selectPassToRetain :: DT.Day -> [DPurchasedPass.PurchasedPass] -> DPurchasedPass.PurchasedPass
    selectPassToRetain today passes =
      let -- Priority 1: Currently active passes (startDate <= today && endDate >= today)
          activePasses = filter (\p -> p.startDate <= today && p.endDate >= today) passes
          -- Priority 2: Future start date passes (startDate > today)
          futurePasses = filter (\p -> p.startDate > today) passes
       in case activePasses of
            [single] -> single
            (_ : _) ->
              -- Multiple active passes, keep the one with more remaining days (later end date)
              maximumBy (EHS.comparing (.endDate)) activePasses
            [] ->
              case futurePasses of
                (_firstFuture : _) ->
                  -- Pick the future pass with the earliest start date but latest end date
                  maximumBy (EHS.comparing (.endDate)) futurePasses
                [] ->
                  -- Fallback: pick the most recently created pass
                  maximumBy (EHS.comparing (.createdAt)) passes

postMultimodalPassResetDeviceSwitchCount ::
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Id.Id DPurchasedPass.PurchasedPass ->
    Environment.Flow APISuccess.APISuccess
  )
postMultimodalPassResetDeviceSwitchCount (mbCallerPersonId, merchantId) purchasedPassId = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  purchasedPass <- QPurchasedPass.findById purchasedPassId >>= fromMaybeM (PurchasedPassNotFound purchasedPassId.getId)
  unless (purchasedPass.personId == personId) $ throwError AccessDenied
  unless (purchasedPass.merchantId == merchantId) $ throwError AccessDenied
  purchasedPasses <- QPurchasedPass.findAllByPersonIdWithFilters personId merchantId (Just [DPurchasedPass.Active]) Nothing Nothing
  case purchasedPasses of
    [_] -> return ()
    _ -> throwError $ InvalidRequest "Only one active pass is allowed"
  QPurchasedPass.updateDeviceIdById purchasedPass.deviceId 0 purchasedPass.id
  return APISuccess.Success

getMultimodalPassTransactions ::
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Environment.Flow [PassAPI.PurchasedPassTransactionAPIEntity]
  )
getMultimodalPassTransactions (mbCallerPersonId, _) mbLimitParam mbOffsetParam mbStatusParam = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  let limit = fromMaybe 10 mbLimitParam
  let offset = fromMaybe 0 mbOffsetParam
  -- status is a comma-separated list (e.g. "Active,PreBooked"); unparseable tokens are dropped.
  let statuses = maybe [] (mapMaybe (readMaybe . T.unpack . T.strip) . T.splitOn ",") mbStatusParam
  allPurchasedPassTransactions <- case statuses of
    [] -> QPurchasedPassPayment.findAllWithPersonId (Just limit) (Just offset) personId
    _ -> QPurchasedPassPayment.findAllByPersonIdAndStatuses (Just limit) (Just offset) personId statuses
  buildPurchasedPassPaymentAPIEntities allPurchasedPassTransactions

getMultimodalPassFrfsStatistics ::
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Id.Id DPurchasedPassPayment.PurchasedPassPayment ->
    Environment.Flow PassAPI.FRFSPassTicketStatisticsResp
  )
getMultimodalPassFrfsStatistics (mbCallerPersonId, merchantId) purchasedPassPaymentId = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  payment <- QPurchasedPassPayment.findByPrimaryKey purchasedPassPaymentId >>= fromMaybeM (InvalidRequest $ "Purchased pass payment not found: " <> purchasedPassPaymentId.getId)
  unless (payment.personId == personId) $ throwError AccessDenied
  unless (payment.merchantId == merchantId) $ throwError AccessDenied
  let termDays = [payment.startDate .. payment.endDate]
  statistics <- QFRFSPassTicketStatistics.findAllByPurchasedPassPaymentIdAndDates purchasedPassPaymentId termDays
  let statByDay = Map.fromList [(stat.date, stat) | stat <- statistics]
      daily =
        [ case Map.lookup day statByDay of
            Just stat -> PassAPI.FRFSPassDailyTicketStatAPIEntity {date = day, ticketCount = stat.ticketCount, fareAmount = fromMaybe 0 stat.fareAmount, savedAmount = fromMaybe 0 stat.savedAmount}
            Nothing -> PassAPI.FRFSPassDailyTicketStatAPIEntity {date = day, ticketCount = 0, fareAmount = 0, savedAmount = 0}
          | day <- termDays
        ]
  pure $
    PassAPI.FRFSPassTicketStatisticsResp
      { purchasedPassPaymentId = payment.id,
        startDate = payment.startDate,
        endDate = payment.endDate,
        totalTicketCount = sum (map (.ticketCount) statistics),
        totalFareAmount = sum (mapMaybe (.fareAmount) statistics),
        totalSavedAmount = sum (mapMaybe (.savedAmount) statistics),
        daily
      }

buildPurchasedPassPaymentAPIEntities ::
  (EsqDBFlow m r, MonadFlow m, Forkable m, CacheFlow m r, CoreMetrics m, HasShortDurationRetryCfg r c) =>
  [DPurchasedPassPayment.PurchasedPassPayment] ->
  m [PassAPI.PurchasedPassTransactionAPIEntity]
buildPurchasedPassPaymentAPIEntities payments = do
  refundMap <- fetchRefundsForPayments payments
  forM payments $ \payment -> do
    mbPass <- maybe (pure Nothing) CQPass.findById payment.passId
    mbBenefit <- maybe (pure Nothing) (FRFSPassOverride.benefitForPayment payment) mbPass
    availableTripCount <- maybe (pure Nothing) (FRFSPassOverride.remainingTrips payment) mbBenefit
    routePass <- buildRoutePassAPIEntity mbPass payment
    return $ mkPurchasedPassPaymentAPIEntity refundMap availableTripCount mbBenefit routePass (maybe [] (.applicableVehicleServiceTiers) mbPass) payment

buildRoutePassAPIEntity ::
  (EsqDBFlow m r, MonadFlow m, Forkable m, CacheFlow m r, CoreMetrics m, HasShortDurationRetryCfg r c) =>
  Maybe DPass.Pass ->
  DPurchasedPassPayment.PurchasedPassPayment ->
  m (Maybe PassAPI.RoutePassAPIEntity)
buildRoutePassAPIEntity mbPass payment
  | isNothing payment.sourceStopCode && isNothing payment.destinationStopCode = pure Nothing
  | otherwise = do
    mbIntegratedBPPConfig <-
      maybe
        (pure Nothing)
        (\pass -> SIBC.findMaybeIntegratedBPPConfig Nothing pass.merchantOperatingCityId (frfsVehicleCategoryToBecknVehicleCategory pass.vehicleType) DIBC.MULTIMODAL)
        mbPass
    let stopName stopCode = case mbIntegratedBPPConfig of
          Nothing -> pure Nothing
          Just integratedBPPConfig ->
            either (const Nothing) (fmap (.name))
              <$> withTryCatch "buildRoutePassAPIEntity:stopName" (OTPRest.getStationByGtfsIdAndStopCode stopCode integratedBPPConfig)
    stopNames <- Map.fromList <$> mapConcurrently (\stopCode -> (stopCode,) <$> stopName stopCode) (nub $ catMaybes [payment.sourceStopCode, payment.destinationStopCode])
    let lookupStopName stopCode = join $ Map.lookup stopCode stopNames
        sourceStopName = lookupStopName =<< payment.sourceStopCode
        destinationStopName = lookupStopName =<< payment.destinationStopCode
    pure $
      Just
        PassAPI.RoutePassAPIEntity
          { sourceStopCode = payment.sourceStopCode,
            destinationStopCode = payment.destinationStopCode,
            sourceStopName = textAsReceived <$> sourceStopName,
            destinationStopName = textAsReceived <$> destinationStopName
          }

-- A live overlapping payment stops blocking a fresh purchase once its remaining trips fall to
-- the pass's `minTripsAllowingOverlap` threshold (absent = 0, i.e. only a fully spent term lets
-- an overlap through). Only FRFS override passes carry a per-payment trip ledger, so anything
-- else keeps blocking, as does an unlimited benefit -- `remainingTrips` returns Nothing there.
--
-- A One Pass purse is exactly that unlimited-benefit case, but it isn't "overlapping" in the first
-- place: a top-up funds the same wallet, it doesn't compete with it for a validity window. It is
-- carved out before the trip-count check, which doesn't apply to a purse at all.
--
-- Every date-overlap gate must agree on this predicate. The purchase gate, the CHARGED webhook's
-- duplicate-payment check and the activation/reschedule gate each guard the same invariant at a
-- different point in the lifecycle; if only one of them knows about the carve-out, a renewal the
-- rider was allowed to buy gets auto-refunded or refuses to activate.
allowsOverlappingPurchase ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  DPurchasedPassPayment.PurchasedPassPayment ->
  m Bool
allowsOverlappingPurchase payment =
  maybe (pure Nothing) CQPass.findById payment.passId >>= \case
    Just pass
      -- Guarded before benefitFromPass: that logs an error for a pass with no override config,
      -- and every gate runs this over passes that legitimately have none.
      | pass.frfsPriceOverrideApplicable == Just True ->
        FRFSPassOverride.pointsConfigForPayment payment >>= \case
          Just _ -> pure True
          Nothing ->
            FRFSPassOverride.benefitForPayment payment pass >>= \case
              Nothing -> pure False
              Just benefit -> do
                mbRemaining <- FRFSPassOverride.remainingTrips payment benefit
                pure $ maybe False (<= fromMaybe 0 pass.minTripsAllowingOverlap) mbRemaining
    _ -> pure False

mkPurchasedPassPaymentAPIEntity ::
  Map.Map (Id.Id DOrder.PaymentOrder) [PassAPI.RefundAPIEntity] ->
  Maybe Int ->
  Maybe FRFSPassOverride.OverrideBenefit ->
  Maybe PassAPI.RoutePassAPIEntity ->
  [FRFSEnums.ServiceTierType] ->
  DPurchasedPassPayment.PurchasedPassPayment ->
  PassAPI.PurchasedPassTransactionAPIEntity
mkPurchasedPassPaymentAPIEntity refundMap availableTripCount mbBenefit routePass serviceTiers purchasedPassPayment =
  let refunds = Map.findWithDefault [] purchasedPassPayment.orderId refundMap
      computedStatus = computePassStatusFromRefunds purchasedPassPayment.status refunds
   in PassAPI.PurchasedPassTransactionAPIEntity
        { id = purchasedPassPayment.id,
          purchasedPassPaymentId = purchasedPassPayment.id,
          availableTripCount = availableTripCount,
          startDate = purchasedPassPayment.startDate,
          endDate = purchasedPassPayment.endDate,
          status = computedStatus,
          amount = purchasedPassPayment.amount,
          passName = textAsReceived <$> purchasedPassPayment.passName,
          passCode = purchasedPassPayment.passCode,
          passType = purchasedPassPayment.passEnum,
          createdAt = purchasedPassPayment.createdAt,
          refunds = refunds,
          passId = purchasedPassPayment.passId,
          unlimitedTripCount = maybe False FRFSPassOverride.isUnlimitedBenefit mbBenefit,
          frfsOverrideConfig = mkFrfsOverrideConfig <$> mbBenefit,
          routePass = routePass,
          validityDays = purchasedPassPayment.validityDays,
          applicableVehicleServiceTiers = serviceTiers
        }

-- Derives status from the most-recently-updated refund row. Retries land as
-- new refund rows, so the latest row supersedes earlier failed attempts.
computePassStatusFromRefunds :: DPurchasedPass.StatusType -> [PassAPI.RefundAPIEntity] -> DPurchasedPass.StatusType
computePassStatusFromRefunds originalStatus refunds
  | null refunds = originalStatus
  | otherwise =
    let latest = foldr1 pickLatest refunds
     in mapStatus latest.status
  where
    pickLatest r acc = if r.updatedAt >= acc.updatedAt then r else acc
    mapStatus PaymentInterface.REFUND_PENDING = DPurchasedPass.RefundPending
    mapStatus PaymentInterface.REFUND_SUCCESS = DPurchasedPass.Refunded
    mapStatus PaymentInterface.REFUND_FAILURE = DPurchasedPass.RefundFailed
    mapStatus PaymentInterface.MANUAL_REVIEW = DPurchasedPass.RefundInitiated
    mapStatus _ = originalStatus

isRefundStatus :: DPurchasedPass.StatusType -> Bool
isRefundStatus DPurchasedPass.RefundInitiated = True
isRefundStatus DPurchasedPass.RefundPending = True
isRefundStatus DPurchasedPass.Refunded = True
isRefundStatus DPurchasedPass.RefundFailed = True
isRefundStatus _ = False

fetchRefundsForPayments ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [DPurchasedPassPayment.PurchasedPassPayment] ->
  m (Map.Map (Id.Id DOrder.PaymentOrder) [PassAPI.RefundAPIEntity])
fetchRefundsForPayments payments = do
  let refundPayments = filter (isRefundStatus . (.status)) payments
      orderIds = map (.orderId) refundPayments
  if null orderIds
    then return Map.empty
    else do
      paymentOrders <- QPaymentOrder.findAllByIds orderIds
      let foundOrderIds = map (.id) paymentOrders
          missingOrderIds = filter (`notElem` foundOrderIds) orderIds
      forM_ missingOrderIds $ \missingId ->
        logError $ "Missing payment order for pass payment, paymentOrderId: " <> missingId.getId
      let shortIdMap = Map.fromList $ map (\po -> (po.shortId, po.id)) paymentOrders
          allShortIds = map (.shortId) paymentOrders
      if null allShortIds
        then return Map.empty
        else do
          allRefunds <- QRefunds.findAllByOrderIds allShortIds
          let refundsByOrderId =
                foldl'
                  ( \acc refund -> case Map.lookup refund.orderId shortIdMap of
                      Just payOrderId -> Map.insertWith (++) payOrderId [buildRefundAPIEntity refund] acc
                      Nothing -> acc
                  )
                  Map.empty
                  allRefunds
          return refundsByOrderId

buildRefundAPIEntity :: DRefunds.Refunds -> PassAPI.RefundAPIEntity
buildRefundAPIEntity refund =
  PassAPI.RefundAPIEntity
    { id = refund.id,
      amount = refund.refundAmount,
      status = refund.status,
      arn = refund.arn,
      completedAt = refund.completedAt,
      updatedAt = refund.updatedAt,
      createdAt = refund.createdAt
    }

getDeviceId :: DP.Person -> Maybe Text -> Maybe Text -> Environment.Flow Text
getDeviceId person mbDeviceId mbImei = do
  case mbImei of
    Just imei -> pure imei
    Nothing -> case mbDeviceId of
      Just devId -> do
        fallbackImeiNumber <- decrypt `mapM` person.imeiNumber
        return $ fromMaybe devId fallbackImeiNumber
      Nothing -> throwError (InvalidRequest "Device ID or IMEI is required")

postMultimodalPassActivateToday ::
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Int ->
    Maybe DT.Day ->
    Environment.Flow APISuccess.APISuccess
  )
postMultimodalPassActivateToday args passNumber mbStartDate = postMultimodalPassActivateTodayUtil False args passNumber mbStartDate Nothing

postMultimodalPassActivateTodayUtil ::
  Bool ->
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Int ->
    Maybe DT.Day ->
    Maybe (Id.Id DPurchasedPassPayment.PurchasedPassPayment) ->
    Environment.Flow APISuccess.APISuccess
  )
postMultimodalPassActivateTodayUtil isDashboard (mbCallerPersonId, _merchantId) passNumber mbStartDate mbPurchasedPassPaymentId = do
  purchasedPass <- QPurchasedPass.findByPassNumber passNumber >>= fromMaybeM (PurchasedPassNotFound (show passNumber))
  unless isDashboard $ do
    personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
    unless (purchasedPass.personId == personId) $ throwError AccessDenied
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = purchasedPass.merchantOperatingCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  istTime <- getLocalCurrentTime timeDiffFromUtc
  let today = DT.utctDay istTime
  normalizedMbStartDate <- case mbStartDate of
    Just d | d == today -> return Nothing
    Just d | d < today && not isDashboard -> throwError (PassActivationNotReady purchasedPass.id.getId "Cannot schedule pass for a past date")
    _ -> return mbStartDate

  case normalizedMbStartDate of
    Nothing ->
      when ((not isDashboard && purchasedPass.status /= DPurchasedPass.PreBooked) || (isDashboard && purchasedPass.status /= DPurchasedPass.Active && purchasedPass.status /= DPurchasedPass.PreBooked)) $
        throwError (PassActivationNotReady purchasedPass.id.getId "Only pre-booked passes can be activated for today")
    Just _ ->
      unless (purchasedPass.status `elem` [DPurchasedPass.PreBooked, DPurchasedPass.Active]) $
        throwError (PassActivationNotReady purchasedPass.id.getId "Only active or pre-booked passes can be rescheduled")
  mbTargetPayment <- case mbPurchasedPassPaymentId of
    Just paymentId -> do
      payment <- QPurchasedPassPayment.findByPrimaryKey paymentId >>= fromMaybeM (InvalidRequest $ "Payment not found: " <> paymentId.getId)
      unless (payment.purchasedPassId == purchasedPass.id) $ throwError (InvalidRequest $ "Payment " <> paymentId.getId <> " does not belong to pass " <> purchasedPass.id.getId)
      unless (payment.status `elem` [DPurchasedPass.PreBooked, DPurchasedPass.Active]) $
        throwError (PassActivationNotReady purchasedPass.id.getId $ "Payment " <> paymentId.getId <> " is not in PreBooked or Active status")
      pure $ Just payment
    Nothing -> pure Nothing
  -- Pick the payment to flip: the explicit target, or the parent's primary prebooked/active payment.
  paymentToUpdate <- case mbTargetPayment of
    Just p -> pure (Just p)
    Nothing -> listToMaybe <$> QPurchasedPassPayment.findAllByPurchasedPassIdAndStatusAndStartDate (Just 1) Nothing purchasedPass.id [DPurchasedPass.Active, DPurchasedPass.PreBooked] purchasedPass.startDate
  let validityDays = (paymentToUpdate >>= (.validityDays)) <|> purchasedPass.maxValidDays
  _ <- validityDays & fromMaybeM (PassActivationNotReady purchasedPass.id.getId "Pass does not have a valid duration")
  let newStartDate = case normalizedMbStartDate of
        Nothing -> today
        Just date -> date
      newEndDate = calculatePassEndDate newStartDate validityDays
      newStatus
        | newEndDate < today = DPurchasedPass.Expired
        | newStartDate <= today = DPurchasedPass.Active
        | otherwise = DPurchasedPass.PreBooked

  allPaymentsForPassCode <- QPurchasedPassPayment.findAllByPersonIdWithFilters Nothing Nothing purchasedPass.personId purchasedPass.merchantId [DPurchasedPass.Active, DPurchasedPass.PreBooked] purchasedPass.passCode
  let otherPassPayments = case mbTargetPayment of
        Just target -> filter (\p -> p.id /= target.id) allPaymentsForPassCode
        Nothing -> filter (\p -> p.purchasedPassId /= purchasedPass.id) allPaymentsForPassCode
      overlappingPasses = filter (\p -> hasDateOverlap (newStartDate, newEndDate) (p.startDate, p.endDate)) otherPassPayments

  blockingPasses <- filterM (fmap not . allowsOverlappingPurchase) overlappingPasses
  unless (null blockingPasses) $
    throwError (PassActivationOverlap purchasedPass.id.getId)

  now <- getCurrentTime

  whenJust paymentToUpdate $ \payment -> do
    QPurchasedPassPayment.updateStatusAndDatesById newStartDate newEndDate newStatus payment.id
    when (newStatus == DPurchasedPass.Active && (payment.status /= newStatus || isNothing payment.activatedAt)) $
      QPurchasedPassPayment.updateActivatedAt (Just now) payment.id

  -- Keep the parent PurchasedPass in sync only when the target payment represents it
  -- (same startDate). Secondary renewal payments must not overwrite the parent row.
  let targetIsPrimary = maybe True (\p -> p.startDate == purchasedPass.startDate) mbTargetPayment
  when targetIsPrimary $ do
    QPurchasedPass.updatePurchaseData purchasedPass.id newStartDate newEndDate newStatus purchasedPass.benefitDescription purchasedPass.benefitType purchasedPass.benefitValue purchasedPass.passAmount (paymentToUpdate <&> (.orderId))
    when (newStatus == DPurchasedPass.Active && (purchasedPass.status /= newStatus || isNothing purchasedPass.activatedAt)) $
      QPurchasedPass.updateActivatedAt (Just now) purchasedPass.id
  whenJust paymentToUpdate $ \payment ->
    logAppliedValueChange DEntityValueLog.PassReschedule FRFSPassOverride.passPaymentEntityType payment.id.getId payment.merchantId payment.merchantOperatingCityId (Just (show payment.startDate)) (Just (show newStartDate)) (Just (fromIntegral (DT.diffDays newStartDate payment.startDate)))
  return APISuccess.Success

postMultimodalPassUploadProfilePictureV1 ::
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    PassAPI.PassUploadProfilePictureReq ->
    Environment.Flow APISuccess.APISuccess
  )
postMultimodalPassUploadProfilePictureV1 (mbCallerPersonId, _merchantId) req = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  purchasedPass <- QPurchasedPass.findById req.purchasedPassId >>= fromMaybeM (PurchasedPassNotFound req.purchasedPassId.getId)

  unless (purchasedPass.personId == personId) $ throwError AccessDenied

  unless (purchasedPass.status == DPurchasedPass.PhotoPending) $
    throwError (InvalidRequest "Pass is not in PhotoPending status")

  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = purchasedPass.merchantOperatingCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  istTime <- getLocalCurrentTime timeDiffFromUtc
  let today = DT.utctDay istTime
  let newStatus = if purchasedPass.startDate <= today then DPurchasedPass.Active else DPurchasedPass.PreBooked
  QPurchasedPass.updateStatusById newStatus purchasedPass.id
  QPurchasedPass.updateProfilePictureById (Just req.profilePicture) purchasedPass.id
  QPurchasedPass.updateDeviceIdById req.imeiNumber purchasedPass.deviceSwitchCount purchasedPass.id

  -- Keep the payment rows in step, otherwise the reconcile reads them back and reverts the pass.
  purchasedPassPayments <- QPurchasedPassPayment.findAllByPurchasedPassIdAndStatusStartDateGreaterThan Nothing Nothing purchasedPass.id DPurchasedPass.PhotoPending purchasedPass.startDate
  forM_ purchasedPassPayments $ \payment ->
    QPurchasedPassPayment.updateStatusAndProfilePictureByOrderId newStatus (Just req.profilePicture) payment.orderId

  return APISuccess.Success

incrementPhotoChangeCount :: DPurchasedPass.PurchasedPass -> Environment.Flow ()
incrementPhotoChangeCount purchasedPass = do
  passType <- B.runInReplica $ QPassType.findById purchasedPass.passTypeId >>= fromMaybeM (PassTypeNotFound purchasedPass.passTypeId.getId)
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = purchasedPass.merchantOperatingCityId.getId}) Nothing
  let maxPhotoChangeCount = passType.maxPhotoChangeLimit
      reUploadWindow = passType.photoReUploadTimeLimit
      timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  istTime <- getLocalCurrentTime timeDiffFromUtc
  let today = DT.utctDay istTime

  activeLikePayments <- QPurchasedPassPayment.findAllByPurchasedPassIdAndStatus (Just 1) (Just 0) purchasedPass.id [DPurchasedPass.Active] today
  activePayment <- listToMaybe activeLikePayments & fromMaybeM (InvalidRequest "No Active Payments")
  let updatedPhotoCount = Just (fromMaybe 0 activePayment.passPhotoChangeCount + 1)
  when (isJust maxPhotoChangeCount && updatedPhotoCount > maxPhotoChangeCount) $ throwError (InvalidRequest "Cannot change photo more than the limit")

  now <- getCurrentTime
  let withinReUploadWindow = case (reUploadWindow, purchasedPass.activatedAt) of
        (Just window, Just activatedAt) -> now <= DT.addUTCTime (secondsToNominalDiffTime window) activatedAt
        _ -> False
  unless withinReUploadWindow $ throwError (InvalidRequest "Photo re-upload failed")

  QPurchasedPassPayment.updatePhotoChangeCountByPurchasedPassIdAndStatus updatedPhotoCount purchasedPass.id [DPurchasedPass.Active]

-- | Upload a pass photo to S3 and attach the media id to the pass. Attach-only: it can run
-- concurrently with the payment webhook, so status transitions are owned elsewhere (payment
-- handler for Pending, pass-list reconcile for PhotoPending).
postMultimodalPassUploadProfilePicture ::
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Id.Id DPurchasedPass.PurchasedPass ->
    Maybe Text ->
    Maybe Bool ->
    IssueCommon.IssueMediaUploadReq ->
    Environment.Flow IssueCommon.IssueMediaUploadRes
  )
-- imeiNumber is accepted but unused: device binding is owned by select/switchDeviceId.
postMultimodalPassUploadProfilePicture (mbCallerPersonId, merchantId) purchasedPassId _mbImeiNumber mbReUpload req = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  purchasedPass <- QPurchasedPass.findById purchasedPassId >>= fromMaybeM (PurchasedPassNotFound purchasedPassId.getId)
  let isReUpload = fromMaybe False mbReUpload
      photoUpdateStatus = if isReUpload then [DPurchasedPass.Active] else [DPurchasedPass.Pending, DPurchasedPass.PhotoPending, DPurchasedPass.PreBooked]
  unless (purchasedPass.personId == personId) $ throwError AccessDenied

  when isReUpload $ incrementPhotoChangeCount purchasedPass

  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)

  (mbUploadRes, mbFallbackBase64) <- IssueAction.mediaUploadToS3WithFallback merchant.mediaFileSizeUpperLimit merchant.mediaFileUrlPattern req "pass-photo" personId.getId

  case (mbUploadRes, mbFallbackBase64) of
    (Just uploadRes, _) -> do
      QPurchasedPassPayment.updatePassPhotoMediaIdByPurchasedPassIdAndStatus (Just uploadRes.fileId) purchasedPass.id photoUpdateStatus
      return uploadRes
    (Nothing, Just base64Photo) -> do
      QPurchasedPassPayment.updateProfilePictureByPurchasedPassIdAndStatus (Just base64Photo) purchasedPass.id photoUpdateStatus
      throwError (InvalidRequest "Pass photo S3 upload failed; stored as inline base64 fallback")
    (Nothing, Nothing) -> throwError (InvalidRequest "Pass photo upload failed")

-- | Fetch a pass photo's raw content from S3 by its media id, for rendering.
-- Only the owner (whose id is embedded in the S3 path) may fetch it.
getMultimodalPassPhoto ::
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Id.Id DMF.MediaFile ->
    Environment.Flow Text
  )
getMultimodalPassPhoto (mbCallerPersonId, _merchantId) mediaId = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  fetchPassPhotoFromS3 personId mediaId

-- | Attach an already-uploaded pass-photo media id to a pass (used by the
-- dashboard after it uploads the image to S3). Stores the media id on the pass
-- and its active/pending payment rows.
postMultimodalPassUpdateProfilePictureUtil ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r
  ) =>
  Id.Id DP.Person ->
  Id.Id DM.Merchant ->
  Id.Id DPurchasedPass.PurchasedPass ->
  Id.Id DMF.MediaFile ->
  m APISuccess.APISuccess
postMultimodalPassUpdateProfilePictureUtil personId merchantId purchasedPassId mediaId = do
  purchasedPass <- QPurchasedPass.findById purchasedPassId >>= fromMaybeM (PurchasedPassNotFound purchasedPassId.getId)
  unless (purchasedPass.personId == personId) $ throwError AccessDenied
  unless (purchasedPass.merchantId == merchantId) $ throwError AccessDenied
  QPurchasedPass.updatePassPhotoMediaIdById (Just mediaId) purchasedPass.id

  let validStatuses = [DPurchasedPass.Active, DPurchasedPass.PreBooked, DPurchasedPass.PhotoPending]
  QPurchasedPassPayment.updatePassPhotoMediaIdByPurchasedPassIdAndStatus (Just mediaId) purchasedPass.id validStatuses

  return APISuccess.Success

-- | Fetch a pass photo's raw content from S3 by media id, verifying the file
-- belongs to the given person (their id is embedded in the S3 path). Shared by
-- the customer GET endpoint and the dashboard render flow.
fetchPassPhotoFromS3 ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    IssueManagement.Storage.BeamFlow.BeamFlow m r,
    MonadReader r m,
    HasField "s3Env" r (S3.S3Env m)
  ) =>
  Id.Id DP.Person ->
  Id.Id DMF.MediaFile ->
  m Text
fetchPassPhotoFromS3 personId mediaId = do
  mediaFile <- QMediaFile.findById mediaId >>= fromMaybeM (InvalidRequest "Pass photo not found")
  s3FilePath <- mediaFile.s3FilePath & fromMaybeM (InvalidRequest "Pass photo has no associated S3 path")
  when (T.isInfixOf ".." s3FilePath) $ throwError (InvalidRequest "filePath must not contain path-traversal sequences")
  unless (T.isInfixOf ("pass-photo/" <> personId.getId <> "/") s3FilePath) $ throwError AccessDenied
  S3.get (T.unpack s3FilePath)

postMultimodalPassSetPrefSrcAndDest ::
  ( ( Maybe (Id.Id DP.Person),
      Id.Id DM.Merchant
    ) ->
    Id.Id DPurchasedPass.PurchasedPass ->
    PassAPI.SetPassPrefSrcAndDestReq ->
    Environment.Flow APISuccess.APISuccess
  )
postMultimodalPassSetPrefSrcAndDest (mbCallerPersonId, merchantId) purchasedPassId req = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  purchasedPass <- QPurchasedPass.findById purchasedPassId >>= fromMaybeM (PurchasedPassNotFound purchasedPassId.getId)
  unless (purchasedPass.personId == personId) $ throwError AccessDenied
  unless (purchasedPass.merchantId == merchantId) $ throwError AccessDenied

  QPurchasedPass.updatePrefSrcAndDestById (Just req.prefSrc) (Just req.prefDest) purchasedPass.id

  return APISuccess.Success

postMultimodalPassCalculateFare ::
  ( Kernel.Prelude.Maybe (Id.Id DP.Person),
    Id.Id DM.Merchant
  ) ->
  Id.Id DPass.Pass ->
  PassAPI.PassCalculateFareReq ->
  Environment.Flow PassAPI.PassCalculateFareResp
postMultimodalPassCalculateFare (mbPersonId, merchantId) passId req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "personId")
  rateLimitOptions <- asks (.searchRateLimitOptions)
  checkSlidingWindowLimitWithOptions ("PassCalculateFare:PersonId:" <> personId.getId) rateLimitOptions
  person <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  pass <- B.runInReplica $ QPass.findById passId >>= fromMaybeM (PassNotFound passId.getId)
  unless (pass.merchantId == merchantId) $ throwError (PassNotFound passId.getId)
  assertPassSellable pass
  eligibilityResult <- resolvePassEligibility person pass
  unless eligibilityResult.eligible $
    throwError (InvalidRequest $ "Not eligible to purchase pass " <> pass.code)
  mbOverrideEntry <-
    if pass.frfsPriceOverrideApplicable == Just True
      then FRFSPassOverride.entryFromPass pass
      else pure Nothing
  config <- case mbOverrideEntry of
    Just (FRFSPassOverride.PassTicketBenefit config) -> pure config
    _ -> throwError (InvalidRequest "This pass is not priced by route")
  routeTerm <-
    RoutePassPricing.resolveRoutePassTerm person pass config $
      RoutePassPricing.PassPurchaseSelection
        { sourceStopCode = Just req.sourceStopCode,
          destinationStopCode = Just req.destinationStopCode,
          tripCount = req.tripCount,
          validityDays = req.validityDays,
          roundTrip = req.roundTrip,
          topUpAmount = Nothing
        }
  pure
    PassAPI.PassCalculateFareResp
      { amount = routeTerm.amount,
        perTripAmount = routeTerm.perTripAmount,
        referenceFare = routeTerm.referenceFare,
        originalAmount = routeTerm.originalAmount,
        tripCount = routeTerm.tripCount,
        validityDays = routeTerm.validityDays,
        serviceTier = routeTerm.serviceTier
      }

-- ---------------------------------------------------------------------------
-- One Pass: the purse view and the rider's saved journeys
-- ---------------------------------------------------------------------------

-- ---------------------------------------------------------------------------
-- The purse view
-- ---------------------------------------------------------------------------

-- | What a One Pass purse holds, its saved journeys, and the limits the client's journey editor
-- needs. 'Nothing' for any other kind of pass. Rides along on 'PurchasedPassAPIEntity.onePass'
-- rather than a separate endpoint.
buildOnePassAPIEntity ::
  (MonadFlow m, Forkable m, EsqDBFlow m r, CacheFlow m r, CoreMetrics m, HasShortDurationRetryCfg r c, Redis.HedisFlow m r, FinanceBeamFlow.BeamFlow m r) =>
  DPurchasedPass.PurchasedPass ->
  m (Maybe PassAPI.OnePassAPIEntity)
buildOnePassAPIEntity purchasedPass = do
  mbConfig <- onePassConfigForPass purchasedPass
  case mbConfig of
    Nothing -> pure Nothing
    Just config -> do
      availablePoints <- fromMaybe 0 <$> PassPoints.purseAvailable purchasedPass.merchantId.getId purchasedPass.personId purchasedPass.merchantOperatingCityId purchasedPass.id
      allTerms <- QPurchasedPassPayment.findAllByPurchasedPassId purchasedPass.id
      savedJourneys <- buildSavedJourneyAPIEntities purchasedPass
      -- Summed from the pass's own terms, not scanned out of the ledger -- a purse accumulates
      -- redemptions without bound, and this is display only.
      grantedPoints <- sum <$> mapM termGrantedAmount (filter (\term -> PassPoints.isTermGranted term.status) allTerms)
      -- Read off the catalog row, not the term's snapshot: a top-up is bought against the pass as it is now.
      mbCatalogConfig <- case FRFSPassOverride.canonicalPointsTerm allTerms >>= (.passId) of
        Nothing -> pure Nothing
        Just passId -> CQPass.findById passId >>= maybe (pure Nothing) (fmap (FRFSPassOverride.entryPoints =<<) . FRFSPassOverride.entryFromPass)
      pure . Just $
        PassAPI.OnePassAPIEntity
          { availablePoints = availablePoints,
            grantedPoints = grantedPoints,
            savedJourneys = savedJourneys,
            maxSavedJourneys = DOnePassJourney.maxSavedJourneys,
            maxLegsPerJourney = DOnePassJourney.maxLegsPerJourney,
            maxFarePerTicket = config.maxFarePerTicket,
            maxTicketsPerBooking = config.maxTicketsPerBooking,
            applicableVehicleTypes = config.applicableVehicleTypes,
            topUpRecommendations = (fromMaybe config mbCatalogConfig).topUpRecommendations,
            -- The pass's own configured value, not the math-resolved one: 'Nothing' here means no
            -- bonus is set at all, distinct from an explicit 0.
            bonusPercentage = (fromMaybe config mbCatalogConfig).bonusPercentage
          }
  where
    termGrantedAmount term = do
      mbConfig <- FRFSPassOverride.pointsConfigForPayment term
      pure (term.amount * (1 + effectiveBonusPercentage mbConfig / 100))
    -- Same clamp as PassPoints.grantPoints: a bonus of -100 or below defaults to 0.
    effectiveBonusPercentage :: Maybe FRFSPassOverride.PointsBenefitConfig -> HighPrecMoney
    effectiveBonusPercentage mbConfig = case mbConfig >>= DPassOverrideConfig.bonusPercentage of
      Just p | p > -100 -> p
      _ -> 0

-- ---------------------------------------------------------------------------
-- Saved journeys
-- ---------------------------------------------------------------------------

-- | Replace a rider's saved journeys.
--
-- Whole-list replacement, not per-journey CRUD: add, rename, reorder and delete are all one write,
-- so the client never has to reconcile a partial list against the server's, and two devices editing
-- cannot interleave into a list neither of them meant.
postOnePassSavedJourneys ::
  ( Maybe (Id.Id DP.Person),
    Id.Id DM.Merchant
  ) ->
  Id.Id DPurchasedPass.PurchasedPass ->
  PassAPI.SetSavedJourneysReq ->
  Environment.Flow APISuccess.APISuccess
postOnePassSavedJourneys (mbCallerPersonId, merchantId) purchasedPassId req = do
  purchasedPass <- authorisedPass mbCallerPersonId merchantId purchasedPassId
  -- Only a purse has journeys to book; on any other pass this list would never be read.
  onePassConfigForPass purchasedPass
    >>= flip unless (throwError (InvalidRequest "This pass does not support saved journeys")) . isJust
  journeys <- either (throwError . InvalidRequest) pure (DOnePassJourney.validateSavedJourneys (map toSavedJourney req.journeys))
  QPurchasedPass.updateSavedJourneysById (Just journeys) purchasedPassId
  pure APISuccess.Success
  where
    -- The request is camelCase like the rest of this API; the stored jsonb keeps its own encoding,
    -- so rows written before this mapping existed stay readable.
    toSavedJourney :: PassAPI.SavedJourneyReq -> DOnePassJourney.SavedJourney
    toSavedJourney journey =
      DOnePassJourney.SavedJourney
        { id = journey.id,
          label = journey.label,
          legs = map toSavedJourneyLeg journey.legs
        }

    toSavedJourneyLeg :: PassAPI.SavedJourneyLegReq -> DOnePassJourney.SavedJourneyLeg
    toSavedJourneyLeg leg =
      DOnePassJourney.SavedJourneyLeg
        { sequenceNumber = leg.sequenceNumber,
          fromStopCode = leg.fromStopCode,
          toStopCode = leg.toStopCode,
          vehicleType = leg.vehicleType
        }

-- | A pass's saved journeys, with every distinct stop named once.
--
-- Stop names come from GIMS and are decoration: a lookup that fails leaves the name empty rather
-- than failing the list, which would hide the rider's own journeys behind a transit-data outage.
buildSavedJourneyAPIEntities ::
  (EsqDBFlow m r, MonadFlow m, Forkable m, CacheFlow m r, CoreMetrics m, HasShortDurationRetryCfg r c) =>
  DPurchasedPass.PurchasedPass ->
  m [PassAPI.SavedJourneyAPIEntity]
buildSavedJourneyAPIEntities purchasedPass = do
  let journeys = fromMaybe [] purchasedPass.savedJourneys
  if null journeys
    then pure []
    else do
      stopNames <- resolveStopNames purchasedPass (concatMap legStopCodes journeys)
      pure (map (mkJourney stopNames) journeys)
  where
    -- Each leg's own vehicle type, not the purse's: a multimodal purse's saved journeys can mix bus
    -- and metro legs, each resolved against a different BPP config and stop-code namespace.
    legStopCodes journey = concatMap (\leg -> [(leg.fromStopCode, leg.vehicleType), (leg.toStopCode, leg.vehicleType)]) journey.legs

    mkJourney stopNames journey =
      PassAPI.SavedJourneyAPIEntity
        { id = journey.id,
          label = journey.label,
          legs = map (mkLeg stopNames) (DOnePassJourney.sortedLegs journey)
        }

    mkLeg stopNames leg =
      PassAPI.SavedJourneyLegAPIEntity
        { sequenceNumber = leg.sequenceNumber,
          fromStopCode = leg.fromStopCode,
          fromStopName = join (Map.lookup (leg.fromStopCode, leg.vehicleType) stopNames),
          toStopCode = leg.toStopCode,
          toStopName = join (Map.lookup (leg.toStopCode, leg.vehicleType) stopNames),
          vehicleType = leg.vehicleType
        }

-- | Chunked rather than one unbounded 'mapConcurrently': a purse at the saved-journeys cap can name
-- up to 320 distinct (stop, mode) pairs, which would otherwise all fire at once.
stopNameResolveChunkSize :: Int
stopNameResolveChunkSize = 10

resolveStopNames ::
  (EsqDBFlow m r, MonadFlow m, Forkable m, CacheFlow m r, CoreMetrics m, HasShortDurationRetryCfg r c) =>
  DPurchasedPass.PurchasedPass ->
  [(Text, FRFSEnums.VehicleCategory)] ->
  m (Map.Map (Text, FRFSEnums.VehicleCategory) (Maybe Text))
resolveStopNames purchasedPass stopCodesWithType =
  Map.fromList <$> mapConcurrentlyInChunks stopNameResolveChunkSize "resolveStopNames" resolveOne (nub stopCodesWithType)
  where
    resolveOne pair@(stopCode, vehicleType) = do
      mbIntegratedBPPConfig <-
        SIBC.findMaybeIntegratedBPPConfig
          Nothing
          purchasedPass.merchantOperatingCityId
          (frfsVehicleCategoryToBecknVehicleCategory vehicleType)
          DIBC.MULTIMODAL
      name <- case mbIntegratedBPPConfig of
        Nothing -> pure Nothing
        Just integratedBPPConfig ->
          either (const Nothing) (fmap (.name))
            <$> withTryCatch "resolveStopNames" (OTPRest.getStationByGtfsIdAndStopCode stopCode integratedBPPConfig)
      pure (pair, name)

-- ---------------------------------------------------------------------------
-- Shared
-- ---------------------------------------------------------------------------

-- | The caller's own pass, or 'AccessDenied'. Same check every other pass handler makes.
authorisedPass ::
  Maybe (Id.Id DP.Person) ->
  Id.Id DM.Merchant ->
  Id.Id DPurchasedPass.PurchasedPass ->
  Environment.Flow DPurchasedPass.PurchasedPass
authorisedPass mbCallerPersonId merchantId purchasedPassId = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  purchasedPass <- QPurchasedPass.findById purchasedPassId >>= fromMaybeM (PurchasedPassNotFound purchasedPassId.getId)
  unless (purchasedPass.personId == personId) $ throwError AccessDenied
  unless (purchasedPass.merchantId == merchantId) $ throwError AccessDenied
  pure purchasedPass

-- | The One Pass config of a pass, if it is one.
onePassConfigForPass ::
  (CacheFlow m r, EsqDBFlow m r) =>
  DPurchasedPass.PurchasedPass ->
  m (Maybe FRFSPassOverride.PointsBenefitConfig)
onePassConfigForPass purchasedPass = do
  payments <- QPurchasedPassPayment.findAllByPurchasedPassId purchasedPass.id
  -- The same canonical ordering the booking/quote path resolves a purse's config through, so the
  -- two can't disagree when several terms (a renewal, a top-up) carry different config snapshots.
  -- Every status stays eligible here, because this also answers "is this a One Pass" for an
  -- expired pass, where 'canonicalPointsTerm' alone would already have picked the right term.
  firstConfig (maybeToList (FRFSPassOverride.canonicalPointsTerm payments) <> payments)
  where
    firstConfig [] = pure Nothing
    firstConfig (payment : rest) =
      FRFSPassOverride.pointsConfigForPayment payment >>= \case
        Just config -> pure (Just config)
        Nothing -> firstConfig rest
