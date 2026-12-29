{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers.Handle.Internal.SendSearchRequestToDrivers
  ( sendSearchRequestToDrivers,
    buildSearchRequestForDriver,
    attemptPriorityDirectAssign,
  )
where

import BecknV2.OnDemand.Settlement (offerDiscountForEstimate)
import qualified BecknV2.OnDemand.Utils.Common as BecknUtils
import Control.Applicative ((<|>))
import qualified Control.Monad.Catch as C
import Control.Monad.Extra (anyM)
import qualified Dashboard.Common as Fields
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.HashMap.Strict as HM
import qualified Data.HashMap.Strict as HashMap
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.List as DL
import qualified Data.List as List
import qualified Data.Map as M
import qualified Data.Map as Map
import Domain.Action.UI.DriverAcceptOffer (AcceptDynamicOfferFlow, acceptDynamicOfferDriverRequest)
import qualified Domain.Action.UI.DriverGoHomeRequest as Fields
-- import Domain.Types.VehicleCategory as DTV

import qualified Domain.Action.UI.NudgeRide as NudgeRide
import qualified Domain.Action.UI.SearchRequestForDriver as USRD
import qualified Domain.Types as DTC
import qualified Domain.Types as DVST
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Coins.CoinsConfig as Fields
import Domain.Types.Common
import qualified Domain.Types.ConditionalCharges as DCC
import qualified Domain.Types.DriverIntelligentPoolConfig as Fields
import Domain.Types.DriverPoolConfig
import qualified Domain.Types.DriverStats as DDS
import Domain.Types.EmptyDynamicParam
import qualified Domain.Types.FarePolicy as DFP
import qualified Domain.Types.FarePolicy as DFullFarePolicy (FullFarePolicyD (..))
import qualified Domain.Types.FleetConfig as DFC
import Domain.Types.GoHomeConfig (GoHomeConfig)
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Merchant as DM
import Domain.Types.Person (Driver)
import qualified Domain.Types.Person as DPerson
import Domain.Types.RiderDetails
import qualified Domain.Types.RiderDriverCorrelation as Fields
import qualified Domain.Types.SearchRequest as DSR
import Domain.Types.SearchRequestForDriver
import qualified Domain.Types.SearchTry as DST
import qualified Domain.Types.TransporterConfig as DTR
import qualified Domain.Types.VehicleServiceTier as VST
import qualified Environment
import Kernel.Beam.Functions
import qualified Kernel.External.GoogleTranslate.Types as Fields
import qualified Kernel.External.Maps as EMaps
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config as CH
import qualified Kernel.Storage.ClickhouseV2 as CHV2
import qualified Kernel.Storage.Esqueleto as Esq
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics, DeploymentVersion (..))
import qualified Kernel.Types.Beckn.Domain as Domain
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.BehaviorTracker.CampaignQuote as BTQuote
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.DriverCoins.Types as DCT
import qualified Lib.DriverScore as LDS
import qualified Lib.DriverScore.Types as LDST
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import Lib.Scheduler.Environment
import Lib.SessionizerMetrics.Types.Event (EventStreamFlow)
import qualified Lib.Types.SpecialLocation as SL
import Lib.Yudhishthira.Types
import qualified SharedLogic.AddOn as SAddOn
import SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers.Handle.Internal.DriverPool (getPoolBatchNumFor, incrementDriverRequestCount)
import qualified SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers.Handle.Internal.DriverPoolUnified as UI
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.DriverIdleTime as DriverIdleTime
import qualified SharedLogic.DriverPool as SDP
import qualified SharedLogic.DriverPool.AreaPreference as AreaPref
import qualified SharedLogic.DriverPool.AvailableForRides as AvailableForRides
import qualified SharedLogic.DriverPool.DriverPoolData as DPD
import qualified SharedLogic.DriverPool.DriverPoolDataBuilder as DPDBuilder
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified SharedLogic.FareCalculator as Fare
import SharedLogic.FarePolicy
import SharedLogic.Finance.Prepaid (counterpartyDriver)
import SharedLogic.Finance.Wallet (addOfferHoldsForSearchTry, getScheduledRideMinBalanceIfShort)
import SharedLogic.Finance.WalletAccount (cashWalletCheckEnabled, isFleetWalletSubscriptionCity, isMinBalanceEnforced, shouldCheckCashWallet)
import SharedLogic.GoogleTranslate
import qualified SharedLogic.IncentiveJourney as SLJourney
import qualified SharedLogic.IncentiveJourney.MgCampaign as MgCampaign
import qualified SharedLogic.MetricsLabels as SML
import qualified SharedLogic.PassengerLuggage as SPL
import SharedLogic.Ride (offerQuoteLockKeyWithCoolDown)
import qualified SharedLogic.SpecialZoneDriverDemand as SpecialZoneDriverDemand
import SharedLogic.Subscription.BillingModel (isExemptFromPostpaidDuesFlag)
import qualified SharedLogic.Type as SLT
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.BapMetadata as CQSM
import qualified Storage.CachedQueries.DomainDiscountConfig as CQDDC
import qualified Storage.CachedQueries.Driver.GoHomeRequest as CQDGR
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.CoinsConfig (CoinsConfigDimensions (..))
import Storage.ConfigPilot.Config.FleetConfig (fleetForbidsDriverCancellation, getCityFleetConfigs)
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.BookingExtra as QBE
import qualified Storage.Queries.Coins.CoinsConfig as SQCC
import qualified Storage.Queries.DriverQuote as QDrQt
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.DriverStatsExtra as QDriverStatsExtra
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Person as QPerson
import Storage.Queries.Person.GetNearestDrivers (isDriverModeEligibleHelper, isWalletMinBalanceEligible)
import qualified Storage.Queries.PersonExtra as QPersonExtra
import qualified Storage.Queries.RiderDriverCorrelationExtra as QRDCExtra
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.SearchRequestForDriver as QSRD
import Tools.Error
import Tools.Maps as Maps
import qualified Tools.Metrics as TM
import qualified Tools.Notifications as Notify
import TransactionLogs.Types (KeyConfig, TokenConfig)

type LanguageDictionary = M.Map Maps.Language DSR.SearchRequest

sendSearchRequestToDrivers ::
  ( Log m,
    EsqDBFlow m r,
    Esq.EsqDBReplicaFlow m r,
    TranslateFlow m r,
    CacheFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int, "version" ::: DeploymentVersion, "bppMetrics" ::: TM.BPPMetricsContainer],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasField "driverQuoteExpirationSeconds" r NominalDiffTime,
    HasField "quoteRespondCoolDown" r Int,
    HasField "driverUnlockDelay" r Seconds,
    TM.HasDriverSearchRequestResponseMetrics m r,
    EncFlow m r,
    LT.HasLocationService m r,
    JobCreator r m,
    HasShortDurationRetryCfg r c,
    HasHttpClientOptions r c,
    HasKafkaProducer r,
    Analytics.PublishesFleetAnalytics m,
    ClickhouseFlow m r,
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r,
    PaymentBeamFlow.BeamFlow m r,
    CoreMetrics m,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    EventStreamFlow m r,
    HasPrettyLogger m r,
    ServiceFlow m r,
    C.MonadCatch m,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool
  ) =>
  SDP.DispatchMode ->
  Bool ->
  Bool ->
  [SDP.TripQuoteDetail] ->
  DSR.SearchRequest ->
  DST.SearchTry ->
  DriverPoolConfig ->
  Maybe RiderDetails ->
  Maybe DRB.Booking ->
  [SDP.DriverPoolWithActualDistResult] ->
  [Id Driver] ->
  GoHomeConfig ->
  m ()
sendSearchRequestToDrivers dispatchMode isAllocatorBatch isTopUpDispatch tripQuoteDetails oldSearchReq searchTry driverPoolConfig mbRiderDetails mbBooking driverPool prevBatchDrivers goHomeConfig = do
  logInfo $ "Send search requests to driver pool batch-" <> show driverPool

  -- We update few things during 1st batch in searchReq table which is not being passed in above Search request, hence fetch search request again if it is first batch
  -- isAllocatorBatch is false if it is first batch because 1st batch is always triggered from application, not allocator
  mbSearchReq <- if isAllocatorBatch then pure Nothing else QSR.findById oldSearchReq.id
  let searchReq = fromMaybe oldSearchReq mbSearchReq

  bapMetadata <- CQSM.findBySubscriberIdAndDomain (Id searchReq.bapId) Domain.MOBILITY
  validTill <- getSearchRequestValidTill
  batchNumber <- getPoolBatchNumFor dispatchMode searchTry.id
  let tripQuoteDetailsHashMap = HashMap.fromList $ (\tqd -> (tqd.vehicleServiceTier, tqd)) <$> tripQuoteDetails
  -- DS.driverScoreEventHandler
  --   searchReq.merchantOperatingCityId
  --   DST.OnNewSearchRequestForDrivers
  --     { driverPool = driverPool,
  --       merchantId = searchReq.providerId,
  --       searchReq = searchReq,
  --       searchTry = searchTry,
  --       validTill = validTill,
  --       batchProcessTime = fromIntegral driverPoolConfig.singleBatchProcessTime
  --     }

  -- This is a cache for coin configurations by service tier type
  coinConfigCache <-
    if isContainsGoldTierTag searchReq.customerNammaTags && fromMaybe 0 searchReq.estimatedDistance > 1000
      then do
        let serviceTiers = List.nub $ map (.vehicleServiceTier) tripQuoteDetails
        coinConfigs <- forM serviceTiers $ \stt -> do
          let vehicleCategory = BecknUtils.castVehicleCategoryToDomain $ BecknUtils.mapServiceTierToCategory stt
          maybeCoinsConfig <-
            getOneConfig (CoinsConfigDimensions {merchantOptCityId = searchReq.merchantOperatingCityId.getId, eventFunction = Just DCT.GoldTierRideCompleted, merchantId = Just searchReq.providerId.getId, active = Just True, vehicleCategory = Just vehicleCategory, serviceTierType = Just stt, eventName = Nothing, tripCategoryType = Nothing, configId = Nothing}) (Just (maybeToList <$> SQCC.fetchCoinConfigByFunctionAndMerchant DCT.GoldTierRideCompleted searchReq.providerId searchReq.merchantOperatingCityId (Just vehicleCategory) (Just stt)))
          return (stt, maybeCoinsConfig >>= (\config -> Just config.coins))
        return $ M.fromList coinConfigs
      else return M.empty
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = searchReq.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound searchReq.merchantOperatingCityId.getId)
  merchant <- CQM.findById searchReq.providerId >>= fromMaybeM (MerchantNotFound searchReq.providerId.getId)
  cityServiceTiers <- CQVST.findAllByMerchantOpCityIdInRideFlow searchReq.merchantOperatingCityId (searchReq.area >>= SL.pickupSpecialZoneIdFromArea)
  -- One fleet-config read per batch; a driver's fleet can forbid driver cancellation.
  fleetConfigs <-
    if any (isJust . (.driverPoolResult.fleetOwnerId)) driverPool
      then getCityFleetConfigs searchReq.merchantOperatingCityId
      else pure Map.empty
  -- MG perks come from IJCampaign tags + CJM in-mem controls (no DI / pool snapshot).
  localTime <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  dispatchPool <- attemptPriorityDirectAssign merchant searchReq searchTry tripQuoteDetails cityServiceTiers driverPoolConfig batchNumber transporterConfig coinConfigCache fleetConfigs localTime driverPool
  dynamicPickupMetrics <- fetchDynamicPickupMetrics driverPoolConfig searchReq dispatchPool
  languageDictionary <- foldM (addLanguageToDictionary transporterConfig searchReq) M.empty dispatchPool
  -- One query per table for the whole batch, instead of one per driver per table.
  driverReads <- fetchBatchDriverReads searchReq.providerId searchReq.riderId dispatchPool
  driverPersons <- fetchDriverPersons dispatchPool
  searchRequestsForDrivers <- mapM (\dp -> buildSearchRequestForDriverWith driverReads searchTry searchReq tripQuoteDetailsHashMap batchNumber validTill transporterConfig coinConfigCache fleetConfigs localTime False driverPoolConfig.autoAssignMaxPickupDistance (M.lookup dp.driverPoolResult.driverId.getId dynamicPickupMetrics) dp) dispatchPool
  let driverPoolZipSearchRequests = zip dispatchPool searchRequestsForDrivers
  (merchantLabel, cityLabel) <- SML.getMetricsLabels searchReq.providerId searchReq.merchantOperatingCityId
  let metricsDistanceBucketEdges = SML.distanceBucketEdges transporterConfig
  -- Previous batch's still-active unresponded requests, fetched once: shared by the
  -- special-zone queue-skip fork and the expired-request accounting below. Fetched
  -- before createMany so the new batch's rows can't leak in.
  unrespondedSRFDs <-
    if isJust searchReq.pickupZoneGateId || not (null prevBatchDrivers)
      then filter (isNothing . (.response)) <$> QSRD.findAllActiveBySTId searchTry.id Active
      else pure []
  -- Handle queue skip for timed-out special zone drivers before marking them inactive.
  -- Forked because it's independent of the search-batch flow — failures must not
  -- block driver dispatch or add latency to the allocator.
  when (isJust searchReq.pickupZoneGateId) $
    fork "specialZoneQueueSkipForTimedOutDrivers" $ do
      skipCheckAt <- getCurrentTime
      let (_, timedOutQueueDrivers) = QSRD.partitionRespondable skipCheckAt (filter (.pickupZone) unrespondedSRFDs)
      forM_ timedOutQueueDrivers $ \srfd ->
        SpecialZoneDriverDemand.handleQueueSkipIfApplicable searchReq.pickupZoneGateId (show srfd.vehicleVariant) srfd.driverId searchReq.providerId (searchTry.id.getId <> ":" <> srfd.driverId.getId)
  let dispatchDriverIds = map (\dp -> dp.driverPoolResult.driverId.getId) dispatchPool
      reOfferedSRFDs = filter (\srfd -> srfd.driverId.getId `elem` dispatchDriverIds) unrespondedSRFDs
  unless (null reOfferedSRFDs) $
    whenM (anyM (\driverId -> CQDGR.getDriverGoHomeRequestInfo driverId searchReq.merchantOperatingCityId (Just goHomeConfig) <&> isNothing . (.status)) prevBatchDrivers) $ do
      -- these unresponded requests are being retracted here: count them as expired
      forM_ (M.toList $ M.fromListWith (+) $ map (\srfd -> (srfd.vehicleServiceTier, 1 :: Int)) reOfferedSRFDs) $ \(serviceTier, expiredCount) ->
        TM.addSearchRequestExpiredCount merchantLabel cityLabel (show serviceTier) (SML.searchReqFunnelLabels metricsDistanceBucketEdges searchReq) expiredCount
      -- only a still-respondable card is actually pulled off the driver's screen
      now <- getCurrentTime
      let (pulledSRFDs, expiredSRFDs) = QSRD.partitionRespondable now reOfferedSRFDs
      QSRD.setInactiveAndPulledByIds pulledSRFDs
      QSRD.setInactiveByIds expiredSRFDs
  _ <- QSRD.createManyWithPersons driverPersons searchRequestsForDrivers
  -- Charge this dispatch against the "available for rides" budget of every driver that
  -- reached the batch on that boost, dropping the tag from whoever just spent theirs.
  -- Forked because it is bookkeeping for a small minority of drivers and must never add
  -- latency to (or fail) the dispatch itself.
  let boostedSearchRequests = filter (fromMaybe False . (.hasAvailableForRidesTag)) searchRequestsForDrivers
  unless (null boostedSearchRequests) $
    whenJust ((,) <$> transporterConfig.availableForRidesTagValidityMinutes <*> transporterConfig.availableForRidesMaxSearchRequests) $ \(validity, maxRequests) ->
      fork "availableForRidesRequestBudget" $
        forM_ boostedSearchRequests $ \sReqFD -> AvailableForRides.recordRequestSent sReqFD.driverId validity maxRequests
  -- Batch size on record, so the respond API can recognise a *fully* rejected batch
  -- (rejects == sent) and advance the batch chain early instead of idling out the timer.
  if isTopUpDispatch
    then do
      SDP.incrementBatchSentCount searchTry.id batchNumber (length searchRequestsForDrivers)
      incrementDriverRequestCount dispatchPool searchTry.id
    else SDP.setBatchSentCount searchTry.id batchNumber (length searchRequestsForDrivers)
  forM_ (M.toList $ M.fromListWith (+) $ map (\srfd -> (srfd.vehicleServiceTier, 1 :: Int)) searchRequestsForDrivers) $ \(serviceTier, sentCount) ->
    TM.addSearchRequestSentToDriverCount merchantLabel cityLabel (show serviceTier) (SML.searchReqFunnelLabels metricsDistanceBucketEdges searchReq) sentCount

  -- Count one "request sent" per driver in this batch for the SRDStats sliding-window counters
  -- and reset each driver's idle clock, both surfaced in the POOLING dynamic-logic data.
  -- Forked because it takes several Redis calls per driver and nothing later in this dispatch
  -- reads the result: it must not delay (or fail) the notifications below.
  fork "dispatchDriverCounters" $
    forM_ dispatchPool $ \dPoolRes -> do
      let personId = cast dPoolRes.driverPoolResult.driverId
          -- Reuse pool driverTags (same source as MG perk resolution) — no Person KV/DB per dispatch.
          ijMemberships = MgCampaign.extractIjCampaignMemberships dPoolRes.driverPoolResult.driverTags
      SDP.incrementSrdSentCount personId
      DriverIdleTime.resetIdleOnRequestSent personId
      -- Each batch send counts as rrReceived (same searchTry in a later batch → +1 again).
      -- Attribution: Lib.BehaviorTracker.CampaignQuote.quoteReceiveBump
      let recvBump = BTQuote.quoteReceiveBump
      SLJourney.bumpCampaignBehaviorMetricFromMemberships
        personId
        searchReq.providerId
        searchReq.merchantOperatingCityId
        transporterConfig.timeDiffFromUtc
        recvBump.metric
        1
        recvBump.actionType
        ijMemberships

  isValueAddNP <- CQVAN.isValueAddNP searchReq.bapId
  let isPrepaidEnabled = fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled
  flagNow <- getCurrentTime
  -- Lookups whose answer is shared between drivers of this batch. Each is made for the first
  -- driver that needs it and reused for the others.
  farePolicyByTier <- liftIO $ newIORef M.empty
  walletFloorByTier <- liftIO $ newIORef M.empty
  pushTemplateByLanguage <- liftIO $ newIORef M.empty
  tierNameByLanguageAndTier <- liftIO $ newIORef M.empty
  -- A shared run's seat count, from the booking the caller already loaded: the same for every driver of the batch.
  let mbRunPassengers = USRD.runPassengerCount searchTry mbBooking
  forM_ driverPoolZipSearchRequests $ \(dPoolRes, sReqFD) -> do
    let language = fromMaybe Maps.ENGLISH dPoolRes.driverPoolResult.language
    let needTranslation = language `elem` transporterConfig.languagesToBeTranslated
    let translatedSearchReq =
          if needTranslation
            then fromMaybe searchReq $ M.lookup language languageDictionary
            else searchReq
    let useSilentFCMForForwardBatch = transporterConfig.useSilentFCMForForwardBatch
    tripQuoteDetail <- HashMap.lookup dPoolRes.driverPoolResult.serviceTier tripQuoteDetailsHashMap & fromMaybeM (VehicleServiceTierNotFound $ show dPoolRes.driverPoolResult.serviceTier)
    when (isPrepaidEnabled || (cashWalletCheckEnabled transporterConfig.driverWalletConfig && shouldCheckCashWallet searchTry.paymentInstrument)) $ do
      holdOwnerId <- fromMaybe dPoolRes.driverPoolResult.driverId.getId <$> QFDA.resolveFinanceFleetOwnerId (cast dPoolRes.driverPoolResult.driverId) dPoolRes.driverPoolResult.fleetOwnerId
      addOfferHoldsForSearchTry transporterConfig isPrepaidEnabled holdOwnerId searchTry.id.getId searchTry.paymentInstrument searchTry.baseFare tripQuoteDetail.govtCharges tripQuoteDetail.tollCharges tripQuoteDetail.driverParkingCharge tripQuoteDetail.bufferedFare validTill
    let safetyCharges = maybe 0 DCC.charge $ find (\ac -> DCC.SAFETY_PLUS_CHARGES == ac.chargeCategory) tripQuoteDetail.conditionalCharges
    farePolicy <-
      lookupOncePerKey farePolicyByTier tripQuoteDetail.vehicleServiceTier $
        getFarePolicyByEstOrQuoteId Nothing (Just $ EMaps.getCoordinates searchReq.fromLocation) (Just . EMaps.getCoordinates =<< searchReq.toLocation) searchReq.fromLocGeohash searchReq.toLocGeohash searchReq.estimatedDistance searchReq.estimatedDuration searchReq.merchantOperatingCityId tripQuoteDetail.tripCategory tripQuoteDetail.vehicleServiceTier searchReq.area tripQuoteDetail.estimateOrQuoteId Nothing Nothing searchReq.dynamicPricingLogicVersion (Just searchReq.transactionId) searchReq.configInExperimentVersions searchReq.specialLocationName
    -- Scheduled rides: when this driver is short of the minimum balance, send that minimum so the app can guide them to recharge.
    let getWalletFloor =
          lookupOncePerKey walletFloorByTier tripQuoteDetail.vehicleServiceTier $
            getScheduledRideMinWalletFloorFromSnapshot tripQuoteDetail.estimateOrQuoteId
    mbScheduledRideMinWalletBalance <- getScheduledRideMinBalanceIfShort transporterConfig searchTry.isScheduled searchTry.startTime flagNow getWalletFloor dPoolRes.driverPoolResult.driverId.getId
    mbTierName <-
      lookupOncePerKey tierNameByLanguageAndTier (language, sReqFD.vehicleServiceTier, sReqFD.vehicleServiceTierName) $
        USRD.translatedTierName language searchReq sReqFD
    let entityData = (USRD.makeSearchRequestForDriverAPIEntity sReqFD translatedSearchReq searchTry bapMetadata dPoolRes.intelligentScores.rideRequestPopupDelayDuration dPoolRes.specialZoneExtraTip dPoolRes.keepHiddenForSeconds tripQuoteDetail.vehicleServiceTier needTranslation isValueAddNP useSilentFCMForForwardBatch tripQuoteDetail.driverPickUpCharge tripQuoteDetail.driverParkingCharge safetyCharges tripQuoteDetail.congestionCharges tripQuoteDetail.petCharges tripQuoteDetail.priorityCharges tripQuoteDetail.tollCharges tripQuoteDetail.govtCharges (Just farePolicy) transporterConfig.taxConfig.taxRegime (fromMaybe False transporterConfig.showGrossFares) mbRiderDetails transporterConfig.showRoutePerRequest tripQuoteDetail.luggageCharges) {USRD.scheduledRideMinWalletBalance = mbScheduledRideMinWalletBalance, USRD.vehicleServiceTier = mbTierName, USRD.numberOfPassengers = mbRunPassengers}
    Notify.cachePayloadForIOS sReqFD.clientDevice (USRD.mkSentEntityKey sReqFD.id) entityData entityData.searchRequestValidTill
    -- Notify.notifyOnNewSearchRequestAvailable searchReq.merchantOperatingCityId sReqFD.driverId dPoolRes.driverPoolResult.driverDeviceToken entityData
    -- A failure for one driver (e.g. no push template for his language) must not stop the push
    -- for the drivers after him in this batch: their request rows already exist.
    pushResult <- withTryCatch "sendSearchRequestPush" $ do
      pushTemplate <-
        lookupOncePerKey pushTemplateByLanguage dPoolRes.driverPoolResult.language $
          Notify.findSearchRequestPushTemplate searchTry.merchantOperatingCityId (Just searchTry.tripCategory) dPoolRes.driverPoolResult.language
      let notificationData = Notify.buildSendSearchRequestNotificationData pushTemplate transporterConfig.timeDiffFromUtc sReqFD.driverId dPoolRes.driverPoolResult.driverDeviceToken entityData EmptyDynamicParam
      let otherMerchantIds = [Just (Id "840327a8-f17c-4d7c-8199-a583cfaadc5f"), Just (Id "7e6a2982-f8b5-4c67-b8af-bf41f1b4a2c9"), Just (Id "8c91f173-a0e3-4c5b-b3a1-2a58d00f29b2")] :: [Maybe (Id DM.Merchant)] -- Array Contents are : [Dev/Master , UAT , Prod]
      let fallBackCity =
            bool
              (Notify.getNewMerchantOpCityId sReqFD.clientSdkVersion sReqFD.merchantOperatingCityId)
              (Notify.cityFallback sReqFD.clientSdkVersion sReqFD.merchantOperatingCityId)
              (searchTry.merchantId `elem` otherMerchantIds) -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
      Notify.sendSearchRequestToDriverNotificationWithPerson searchReq.providerId fallBackCity sReqFD.driverId (M.lookup sReqFD.driverId.getId driverPersons) notificationData
    case pushResult of
      Right () -> pure ()
      Left err -> logError $ "Search request push failed for driver " <> sReqFD.driverId.getId <> ", searchTry " <> searchTry.id.getId <> ": " <> show err

  -- Update operator/fleet analytics: batch increment total request count for all drivers at once
  Analytics.recordFleetOperatorAnalytics
    transporterConfig
    ( Analytics.SearchRequested
        (map (.driverId) searchRequestsForDrivers)
        searchTry.id.getId
        (Analytics.searchBatchKey (map (\sReqFD -> sReqFD.id.getId) searchRequestsForDrivers))
    )
  where
    getSearchRequestValidTill = do
      now <- getCurrentTime
      let singleBatchProcessTime = fromIntegral driverPoolConfig.singleBatchProcessTime
      return $ singleBatchProcessTime `addUTCTime` now
    isContainsGoldTierTag :: Maybe [Lib.Yudhishthira.Types.TagNameValue] -> Bool
    isContainsGoldTierTag customerNammaTags =
      case customerNammaTags of
        Just tags -> any (\tag -> tag == TagNameValue "CustomerTier#Gold") tags
        Nothing -> False

-- | Returns the answer saved for the key, running the lookup only when there is none yet.
-- A failed lookup saves nothing. Not safe to share between threads.
lookupOncePerKey :: (MonadIO m, Ord k) => IORef (M.Map k v) -> k -> m v -> m v
lookupOncePerKey answersRef wantedKey runLookup = do
  answers <- liftIO $ readIORef answersRef
  case M.lookup wantedKey answers of
    Just savedAnswer -> pure savedAnswer
    Nothing -> do
      newAnswer <- runLookup
      liftIO $ modifyIORef' answersRef (M.insert wantedKey newAnswer)
      pure newAnswer

-- Driver-facing dist+eta only (Doesn't affect pooling, only ui change for now.)
fetchDynamicPickupMetrics ::
  ( ServiceFlow m r
  ) =>
  DriverPoolConfig ->
  DSR.SearchRequest ->
  [SDP.DriverPoolWithActualDistResult] ->
  m (M.Map Text (Meters, Seconds))
fetchDynamicPickupMetrics driverPoolConfig searchReq pool =
  case (fromMaybe False driverPoolConfig.enableDynamicPickupDistanceAndDuration, pool) of
    (False, _) -> pure M.empty
    (_, []) -> pure M.empty
    (_, d : ds) -> do
      result :: Either SomeException (Maps.GetDistancesResp SDP.DriverPoolResult Maps.LatLong) <-
        C.try $
          Maps.getDynamicPickupDistances searchReq.providerId searchReq.merchantOperatingCityId (Just searchReq.id.getId) $
            Maps.GetDistancesReq
              { origins = (.driverPoolResult) <$> (d :| ds),
                destinations = EMaps.getCoordinates searchReq.fromLocation :| [],
                travelMode = Just Maps.CAR,
                sourceDestinationMapping = Nothing,
                distanceUnit = searchReq.distanceUnit
              }
      case result of
        Right results ->
          pure $ M.fromList $ foldr (\r acc -> (r.origin.driverId.getId, (r.distance, r.duration)) : acc) [] results
        Left err -> do
          logWarning $ "Display pickup distance/duration fetch failed for searchReq " <> searchReq.id.getId <> ", falling back to the pooling provider's values: " <> show err
          pure M.empty

-- The fare a driver is offered. A shared-route run is offered at its floor (sharing = Nothing: no seats counted, so
-- minSeats are charged); its fare is settled on the seats that rode at ride end (Domain.Action.UI.Ride.EndRide).
getBaseFare ::
  ( MonadFlow m,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["version" ::: DeploymentVersion],
    EsqDBFlow m r,
    Esq.EsqDBReplicaFlow m r,
    CacheFlow m r
  ) =>
  DST.SearchTry ->
  DSR.SearchRequest ->
  DFP.FullFarePolicy ->
  Maybe Months ->
  SDP.TripQuoteDetail ->
  DTR.TransporterConfig ->
  m HighPrecMoney
getBaseFare searchTry searchReq farePolicy vehicleAge tripQuoteDetail transporterConfig = do
  mbDomainDiscountPct <- CQDDC.resolveDomainDiscountPercentage searchReq.merchantOperatingCityId searchTry.emailDomain searchTry.businessEmailDomain searchTry.billingCategory farePolicy.vehicleServiceTier
  let farePolicy' =
        farePolicy
          { DFullFarePolicy.businessDiscountPercentage = mbDomainDiscountPct <|> farePolicy.businessDiscountPercentage,
            DFullFarePolicy.personalDiscountPercentage = mbDomainDiscountPct <|> farePolicy.personalDiscountPercentage
          } ::
          DFP.FullFarePolicy
  addOnCharges <- SAddOn.addOnChargesTotal searchTry.addOnData
  mbExcessLuggageHalfUnits <- SPL.findExcessLuggageHalfUnits searchReq.merchantOperatingCityId farePolicy.vehicleServiceTier searchReq.numberOfCheckInBags searchReq.numberOfCabinBags
  fareParams <-
    Fare.calculateFareParameters
      Fare.CalculateFareParametersParams
        { farePolicy = farePolicy',
          sharing = Nothing,
          computationPhase = Fare.FCEstimate,
          mbCapConfig = Nothing,
          mbEstimateFareParams = Nothing,
          paymentChargeDetails = searchTry.paymentChargeDetails,
          buyerOfferDiscount = offerDiscountForEstimate tripQuoteDetail.estimateOrQuoteId searchTry.estimateOfferDiscounts,
          actualDistance = searchReq.estimatedDistance,
          estimatedDistance = searchReq.estimatedDistance,
          rideTime = searchReq.startTime,
          returnTime = searchReq.returnTime,
          roundTrip = fromMaybe False searchReq.roundTrip,
          waitingTime = Nothing,
          stopWaitingTimes = [],
          actualRideDuration = Nothing,
          petCharges = tripQuoteDetail.petCharges,
          addOnCharges = addOnCharges,
          negotiatedFareDelta = Nothing,
          rideEditCharge = Nothing,
          shouldApplyBusinessDiscount = searchTry.billingCategory == SLT.BUSINESS,
          shouldApplyPersonalDiscount = searchTry.billingCategory == SLT.PERSONAL,
          noOfStops = length searchReq.stops,
          estimatedRideDuration = searchReq.estimatedDuration,
          estimatedRideStaticDuration = searchReq.estimatedStaticDuration,
          estimatedCongestionCharge = Nothing,
          isScheduled = searchReq.isScheduled,
          driverSelectedFare = Nothing,
          customerExtraFee = Nothing,
          negativeFareAdjustment = Nothing,
          nightShiftCharge = Nothing,
          customerCancellationDues = searchReq.customerCancellationDues,
          customerCancellationDuesTaxBreakup = searchReq.customerCancellationDuesTaxBreakup,
          nightShiftOverlapChecking = DTC.isFixedNightCharge tripQuoteDetail.tripCategory,
          timeDiffFromUtc = Just transporterConfig.timeDiffFromUtc,
          tollCharges = Nothing,
          isManualTollCharge = False,
          vehicleAge = vehicleAge,
          currency = searchReq.currency,
          distanceUnit = searchReq.distanceUnit,
          merchantOperatingCityId = searchReq.merchantOperatingCityId,
          mbAdditonalChargeCategories = Nothing,
          numberOfLuggages = searchReq.numberOfLuggages,
          excessLuggageHalfUnits = mbExcessLuggageHalfUnits,
          pickupGateId = searchReq.pickupGateId,
          fareSettlementType = farePolicy'.fareSettlementType,
          isParkingFeeExempt = False
        }
  pure $ Fare.fareSum fareParams $ Just []

-- | Per-driver DB reads for one batch, keyed by driver id. Fetched once per batch so the
-- per-driver builder does no DB reads of its own.
data BatchDriverReads = BatchDriverReads
  { driverStatsById :: M.Map Text DDS.DriverStats,
    favouriteById :: M.Map Text Bool,
    -- | Live parallel search requests per driver (same ZCOUNT window as 'SDP.getValidSearchRequestCount').
    parallelCountById :: M.Map Text Int
  }

fetchBatchDriverReads ::
  ( MonadFlow m,
    Redis.HedisFlow m r,
    EsqDBFlow m r,
    Esq.EsqDBReplicaFlow m r,
    CacheFlow m r
  ) =>
  Id DM.Merchant ->
  Maybe (Id RiderDetails) ->
  [SDP.DriverPoolWithActualDistResult] ->
  m BatchDriverReads
fetchBatchDriverReads merchantId riderId dispatchPool = do
  let driverIds = map (\dp -> dp.driverPoolResult.driverId) dispatchPool
  now <- getCurrentTime
  -- Each read is optional context for the request row: if one fails the batch still goes out.
  -- A missing parallel count falls back to a single ZCOUNT per driver in the builder; missing
  -- stats and favourites take the same defaults as a driver with no row.
  -- One Redis pipeline for every driver, instead of one ZCOUNT per driver.
  parallelCounts <- orEmptyOnFailure "parallelCounts" $ SDP.getValidSearchRequestCounts merchantId driverIds now
  stats <- orEmptyOnFailure "driverStats" $ runInReplica $ QDriverStatsExtra.findAllByDriverIdListInBatch driverIds
  correlations <- orEmptyOnFailure "riderDriverCorrelations" $ maybe (pure []) (\rid -> QRDCExtra.findAllByRiderIdAndDriverIds rid (cast <$> driverIds)) riderId
  pure
    BatchDriverReads
      { driverStatsById = M.fromList $ map (\st -> (st.driverId.getId, st)) stats,
        favouriteById = M.fromList $ map (\c -> (c.driverId.getId, c.favourite)) correlations,
        parallelCountById = M.fromList [(dId.getId, c) | (dId, Just c) <- parallelCounts]
      }

orEmptyOnFailure :: MonadFlow m => Text -> m [a] -> m [a]
orEmptyOnFailure name action =
  withTryCatch ("batchDriverRead:" <> name) action >>= \case
    Right rows -> pure rows
    Left err -> do
      logWarning $ "Batch driver read '" <> name <> "' failed, dispatching without it: " <> show err
      pure []

fetchDriverPersons ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  [SDP.DriverPoolWithActualDistResult] ->
  m (M.Map Text DPerson.Person)
fetchDriverPersons dispatchPool
  | null dispatchPool = pure M.empty
  | otherwise = do
    let driverIds = map (\dp -> dp.driverPoolResult.driverId) dispatchPool
    persons <- QPersonExtra.getDriversByIdInBatch driverIds
    let found = M.fromList $ map (\p -> (p.id.getId, p)) persons
        missing = filter ((`M.notMember` found) . (.getId)) driverIds
    -- A person missing here would be pushed with the default service config (no clientId/clientDevice),
    -- so load him the way the single-driver path does instead of dropping him silently.
    if null missing
      then pure found
      else do
        logWarning $ "Batch person read missed " <> show (length missing) <> " of " <> show (length driverIds) <> " drivers, reading them one by one: " <> show (map (.getId) missing)
        -- One failing read must not drop the others: that driver stays out of the map (and gets the
        -- default service config), the rest of the batch and its rows carry on.
        extra <-
          fmap catMaybes . forM missing $ \driverId ->
            withTryCatch "fetchDriverPersons:findById" (QPerson.findById (cast driverId)) >>= \case
              Right mbPerson -> pure mbPerson
              Left err -> do
                logError $ "Could not read person of driver " <> driverId.getId <> ", dispatching without it: " <> show err
                pure Nothing
        pure $ found <> M.fromList (map (\p -> (p.id.getId, p)) extra)

-- | Extracted from sendSearchRequestToDrivers' where-clause so DriverPoolUnified's priority-assign path can reuse it too.
-- Single-driver form: fetches its own reads.
buildSearchRequestForDriver ::
  ( MonadFlow m,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["version" ::: DeploymentVersion],
    EsqDBFlow m r,
    Esq.EsqDBReplicaFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    ClickhouseFlow m r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool
  ) =>
  DST.SearchTry ->
  DSR.SearchRequest ->
  HashMap.HashMap DVST.ServiceTierType SDP.TripQuoteDetail ->
  Int ->
  UTCTime ->
  DTR.TransporterConfig ->
  Maybe (Id RiderDetails) ->
  M.Map DVST.ServiceTierType (Maybe Int) ->
  M.Map Text DFC.FleetConfig ->
  UTCTime ->
  Bool ->
  Maybe Meters ->
  Maybe (Meters, Seconds) ->
  SDP.DriverPoolWithActualDistResult ->
  m SearchRequestForDriver
buildSearchRequestForDriver searchTry searchReq tripQuoteDetailsHashMap batchNumber defaultValidTill transporterConfig riderId coinConfigCache fleetConfigs localTime isAutoAccepted autoAssignMaxPickupDistance mbDynamicPickup dpwRes = do
  driverReads <- fetchBatchDriverReads searchReq.providerId riderId [dpwRes]
  buildSearchRequestForDriverWith driverReads searchTry searchReq tripQuoteDetailsHashMap batchNumber defaultValidTill transporterConfig coinConfigCache fleetConfigs localTime isAutoAccepted autoAssignMaxPickupDistance mbDynamicPickup dpwRes

buildSearchRequestForDriverWith ::
  ( MonadFlow m,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["version" ::: DeploymentVersion],
    EsqDBFlow m r,
    Esq.EsqDBReplicaFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    ClickhouseFlow m r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool
  ) =>
  BatchDriverReads ->
  DST.SearchTry ->
  DSR.SearchRequest ->
  HashMap.HashMap DVST.ServiceTierType SDP.TripQuoteDetail ->
  Int ->
  UTCTime ->
  DTR.TransporterConfig ->
  M.Map DVST.ServiceTierType (Maybe Int) ->
  M.Map Text DFC.FleetConfig ->
  UTCTime ->
  Bool ->
  Maybe Meters ->
  Maybe (Meters, Seconds) ->
  SDP.DriverPoolWithActualDistResult ->
  m SearchRequestForDriver
buildSearchRequestForDriverWith driverReads searchTry searchReq tripQuoteDetailsHashMap batchNumber defaultValidTill transporterConfig coinConfigCache fleetConfigs localTime isAutoAccepted autoAssignMaxPickupDistance mbDynamicPickup dpwRes = do
  let currency = searchTry.currency
  guid <- generateGUID
  now <- getCurrentTime
  let dpRes = dpwRes.driverPoolResult
  let driverStats = M.lookup dpRes.driverId.getId driverReads.driverStatsById
  tripQuoteDetail <- HashMap.lookup dpRes.serviceTier tripQuoteDetailsHashMap & fromMaybeM (VehicleServiceTierNotFound $ show dpRes.serviceTier)
  -- A driver missing from the pipeline result (failed reply) falls back to a single ZCOUNT. If that
  -- fails too the count stays unknown (Nothing) and the row is still built: it must not abort the batch.
  parallelSearchRequestCount <- case M.lookup dpRes.driverId.getId driverReads.parallelCountById of
    Just count -> pure (Just count)
    Nothing ->
      withTryCatch "parallelSearchRequestCount" (SDP.getValidSearchRequestCount searchReq.providerId dpRes.driverId now) >>= \case
        Right count -> pure (Just count)
        Left err -> do
          logWarning $ "Could not read parallel request count of driver " <> dpRes.driverId.getId <> ", leaving it unknown: " <> show err
          pure Nothing

  let driverCoinsRewardedOnGoldTierRideRequest = join $ M.lookup dpRes.serviceTier coinConfigCache

  logInfo $ "Coins rewarded on gold tier ride request: " <> show driverCoinsRewardedOnGoldTierRideRequest

  baseFare <- case tripQuoteDetail.tripCategory of
    DTC.Ambulance _ -> do
      farePolicy <- getFarePolicyByEstOrQuoteId Nothing (Just $ EMaps.getCoordinates searchReq.fromLocation) (Just . EMaps.getCoordinates =<< searchReq.toLocation) searchReq.fromLocGeohash searchReq.toLocGeohash searchReq.estimatedDistance searchReq.estimatedDuration searchReq.merchantOperatingCityId tripQuoteDetail.tripCategory dpRes.serviceTier searchReq.area searchTry.estimateId Nothing Nothing searchReq.dynamicPricingLogicVersion (Just searchReq.transactionId) searchReq.configInExperimentVersions searchReq.specialLocationName
      getBaseFare searchTry searchReq farePolicy dpRes.vehicleAge tripQuoteDetail transporterConfig
    _ -> pure tripQuoteDetail.baseFare
  deploymentVersion <- asks (.version)
  let isFavourite = M.lookup dpRes.driverId.getId driverReads.favouriteById
  mgSource <- MgCampaign.resolveMgPerkSourceFromDriverTags localTime dpRes.driverTags
  let fleetForbidsCancellation =
        case MgCampaign.mgForbidsDriverCancellation mgSource of
          Just forbid -> forbid
          Nothing -> fleetForbidsDriverCancellation (dpRes.fleetOwnerId >>= (`M.lookup` fleetConfigs))
      searchRequestForDriver =
        SearchRequestForDriver
          { id = guid,
            batchingMode = searchTry.batchingMode,
            requestId = searchReq.id,
            searchTryId = searchTry.id,
            vehicleCategory = tripQuoteDetail.vehicleCategory,
            estimateId = Just tripQuoteDetail.estimateOrQuoteId,
            startTime = searchTry.startTime,
            merchantId = Just searchReq.providerId,
            fromLocGeohash = searchReq.fromLocGeohash,
            tripEstimatedDistance = searchReq.estimatedDistance,
            tripEstimatedDuration = searchReq.estimatedDuration,
            vehicleAge = dpRes.vehicleAge,
            merchantOperatingCityId = searchReq.merchantOperatingCityId,
            -- Extend the response window by the split-stagger delay for EVERY delayed
            -- split (not just pickup zones): the driver's countdown otherwise starts
            -- before the popup is even shown, so a 10s-staggered driver on a 25s window
            -- sees a card with 15s left — measured as a 3.2% -> 1.1% accept-rate decay
            -- across stagger buckets.
            searchRequestValidTill = addUTCTime (fromIntegral dpwRes.keepHiddenForSeconds) defaultValidTill,
            driverId = cast dpRes.driverId,
            fleetOwnerId = Id <$> dpRes.fleetOwnerId,
            vehicleNumber = dpRes.vehicleNumber,
            vehicleVariant = dpRes.variant,
            vehicleServiceTier = tripQuoteDetail.vehicleServiceTier,
            vehicleServiceTierName = Just tripQuoteDetail.vehicleServiceTierName,
            airConditioned = dpRes.isAirConditioned,
            actualDistanceToPickup = dpwRes.actualDistanceToPickup,
            straightLineDistanceToPickup = dpRes.distanceToPickup,
            durationToPickup = dpwRes.actualDurationToPickup,
            displayDistanceToPickup = fst <$> mbDynamicPickup,
            displayDurationToPickup = snd <$> mbDynamicPickup,
            status = Active,
            lat = Just dpRes.lat,
            lon = Just dpRes.lon,
            createdAt = now,
            updatedAt = Just now,
            response = Nothing,
            driverMinExtraFee = tripQuoteDetail.driverMinFee,
            driverMaxExtraFee = tripQuoteDetail.driverMaxFee,
            driverStepFee = tripQuoteDetail.driverStepFee,
            driverDefaultStepFee = tripQuoteDetail.driverDefaultStepFee,
            rideRequestPopupDelayDuration = dpwRes.intelligentScores.rideRequestPopupDelayDuration,
            baseFare = Just baseFare,
            currency,
            distanceUnit = searchReq.distanceUnit,
            isPartOfIntelligentPool = dpwRes.isPartOfIntelligentPool,
            acceptanceRatio = dpwRes.intelligentScores.acceptanceRatio,
            cancellationRatio = dpwRes.intelligentScores.cancellationRatio,
            driverAvailableTime = dpwRes.intelligentScores.availableTime,
            driverSpeed = dpwRes.intelligentScores.driverSpeed,
            keepHiddenForSeconds = dpwRes.keepHiddenForSeconds,
            pickupZone = dpwRes.pickupZone,
            mode = dpRes.mode,
            goHomeRequestId = dpwRes.goHomeReqId,
            rideFrequencyScore = dpwRes.intelligentScores.rideFrequency,
            customerCancellationDues = fromMaybe 0 searchReq.customerCancellationDues,
            clientSdkVersion = dpRes.clientSdkVersion,
            reactBundleVersion = dpRes.reactBundleVersion,
            clientBundleVersion = dpRes.clientBundleVersion,
            clientConfigVersion = dpRes.clientConfigVersion,
            clientDevice = dpRes.clientDevice,
            backendConfigVersion = dpRes.backendConfigVersion,
            backendAppVersion = Just deploymentVersion.getDeploymentVersion,
            isForwardRequest = dpwRes.isForwardRequest,
            previousDropGeoHash = dpwRes.previousDropGeoHash,
            driverTags = Just $ addSpecialLocWarriorPreferredSpecialLocId dpwRes.specialLocWarriorPreferredSpecialLocId dpRes.driverTags,
            customerTags = dpRes.customerTags,
            poolingLogicVersion = dpwRes.poolingLogicVersion <|> searchReq.poolingLogicVersion,
            poolingConfigVersion = searchReq.poolingConfigVersion,
            notificationSource = Nothing,
            totalRides = fromMaybe (-1) (driverStats <&> (.totalRides)),
            renderedAt = Nothing,
            respondedAt = Nothing,
            middleStopCount = Just $ length searchReq.stops,
            upgradeCabRequest = Just tripQuoteDetail.eligibleForUpgrade,
            isFavourite = isFavourite,
            parcelType = searchReq.parcelType,
            parcelQuantity = searchReq.parcelQuantity,
            driverTagScore = dpwRes.score,
            preferenceMatchScore = Just dpwRes.preferenceMatchScore,
            hasApplicablePreferences = Just dpwRes.hasApplicablePreferences,
            autoAssignMaxPickupDistance = autoAssignMaxPickupDistance,
            conditionalCharges = [],
            isSafetyPlus = Just False,
            coinsRewardedOnGoldTierRide = driverCoinsRewardedOnGoldTierRideRequest,
            commissionCharges = tripQuoteDetail.commissionCharges,
            driverCancellationNotAllowed = if fleetForbidsCancellation then Just True else tripQuoteDetail.driverCancellationNotAllowed,
            isAutoAccepted = Just isAutoAccepted,
            hasAvailableForRidesTag = Just $ AvailableForRides.hasAvailableForRidesTag dpRes.driverTags,
            ..
          }
  pure searchRequestForDriver
  where
    addSpecialLocWarriorPreferredSpecialLocId mbSpecialLocId driverTags =
      case mbSpecialLocId of
        Nothing -> driverTags
        Just specialLocId ->
          let tagKey = AK.fromString "SpecialLocWarriorPreferredSpecialLoc"
              tagValue = String specialLocId.getId
           in case driverTags of
                Object keymap -> Object $ AKM.insert tagKey tagValue keymap
                _ -> Object $ AKM.singleton tagKey tagValue

buildTranslatedSearchReqLocation :: (TranslateFlow m r, EsqDBFlow m r, CacheFlow m r) => DLoc.Location -> Maybe Maps.Language -> m DLoc.Location
buildTranslatedSearchReqLocation DLoc.Location {..} mbLanguage = do
  areaRegional <- case mbLanguage of
    Nothing -> return address.area
    Just lang -> do
      mAreaObj <- translate ENGLISH lang `mapM` address.area
      let translation = (\areaObj -> listToMaybe areaObj._data.translations) =<< mAreaObj
      return $ (.translatedText) <$> translation
  pure
    DLoc.Location
      { address =
          DLoc.LocationAddress
            { area = areaRegional,
              street = address.street,
              door = address.door,
              city = address.city,
              state = address.state,
              country = address.country,
              building = address.building,
              areaCode = address.areaCode,
              fullAddress = address.fullAddress,
              instructions = Nothing,
              extras = Nothing
            },
        ..
      }

translateSearchReq ::
  ( TranslateFlow m r,
    EsqDBFlow m r,
    CacheFlow m r
  ) =>
  DSR.SearchRequest ->
  Maps.Language ->
  m DSR.SearchRequest
translateSearchReq DSR.SearchRequest {..} language = do
  from <- buildTranslatedSearchReqLocation fromLocation (Just language)
  to <- (\loc -> buildTranslatedSearchReqLocation loc (Just language)) `mapM` toLocation
  pure
    DSR.SearchRequest
      { fromLocation = from,
        toLocation = to,
        ..
      }

addLanguageToDictionary ::
  ( TranslateFlow m r,
    CacheFlow m r,
    EncFlow m r,
    EsqDBFlow m r,
    C.MonadCatch m
  ) =>
  DTR.TransporterConfig ->
  DSR.SearchRequest ->
  LanguageDictionary ->
  SDP.DriverPoolWithActualDistResult ->
  m LanguageDictionary
addLanguageToDictionary transporterConfig searchReq dict dPoolRes = do
  let language = fromMaybe Maps.ENGLISH dPoolRes.driverPoolResult.language
  if language `elem` transporterConfig.languagesToBeTranslated
    then
      if isJust $ M.lookup language dict
        then return dict
        else do
          result :: Either SomeException DSR.SearchRequest <- C.try $ translateSearchReq searchReq language
          case result of
            Right translatedSearchReq -> pure $ M.insert language translatedSearchReq dict
            Left err -> do
              logWarning $ "Translation to " <> show language <> " failed for searchReq " <> searchReq.id.getId <> ", sending the untranslated request: " <> show err
              pure $ M.insert language searchReq dict
    else return dict

-- | Before broadcast, try to silently direct-assign one AutoAssign#<tier>-tagged driver nearest-first; on success returns [], else the batch unchanged.
attemptPriorityDirectAssign ::
  forall m r c.
  ( AcceptDynamicOfferFlow m r c,
    HasField "quoteRespondCoolDown" r Int,
    HasField "driverUnlockDelay" r Seconds,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    TM.HasDriverSearchRequestResponseMetrics m r,
    EncFlow m r,
    Analytics.PublishesFleetAnalytics m,
    JobCreator r m,
    LT.HasLocationService m r,
    C.MonadCatch m,
    Finance.HasActorInfo m r,
    PaymentBeamFlow.BeamFlow m r
  ) =>
  DM.Merchant ->
  DSR.SearchRequest ->
  DST.SearchTry ->
  [SDP.TripQuoteDetail] ->
  [VST.VehicleServiceTier] ->
  DriverPoolConfig ->
  SDP.PoolBatchNum ->
  DTR.TransporterConfig ->
  Map.Map DVST.ServiceTierType (Maybe Int) ->
  Map.Map Text DFC.FleetConfig ->
  UTCTime ->
  [SDP.DriverPoolWithActualDistResult] ->
  m [SDP.DriverPoolWithActualDistResult]
attemptPriorityDirectAssign merchant searchReq searchTry tripQuoteDetails cityServiceTiers driverPoolCfg batchNum transporterConfig coinConfigCache fleetConfigs localTime batch = do
  mgEligiblePriority <- filterM mgAllowsSilentAssignM sortedPriority
  if null mgEligiblePriority
    then filterBatchForMgAreaPreference batch
    else do
      now <- getCurrentTime
      let validTill = fromIntegral driverPoolCfg.singleBatchProcessTime `addUTCTime` now
      quoteRespondCoolDown <- asks (.quoteRespondCoolDown)
      assigned <- tryAssign validTill quoteRespondCoolDown mgEligiblePriority
      -- On success return [] -- broadcasting the remainder would still notify for an already-taken ride.
      if assigned
        then pure []
        else filterBatchForMgAreaPreference batch
  where
    tripQuoteDetailsHashMap = HashMap.fromList $ (\tqd -> (tqd.vehicleServiceTier, tqd)) <$> tripQuoteDetails
    mgAllowsSilentAssignM dp = do
      mgSource <- MgCampaign.resolveMgPerkSourceFromDriverTags localTime dp.driverPoolResult.driverTags
      pure $
        case mgSource of
          MgCampaign.UseNoCampaign -> True
          MgCampaign.CampaignMember {} ->
            isJust (MgCampaign.mgAutoAssignConfig mgSource)
              && meetsMinFare dp (MgCampaign.mgAutoAssignMinFare mgSource dp.driverPoolResult.serviceTier)
    -- Below the campaign's minimum fare the driver still gets the normal broadcast, just no silent assign.
    meetsMinFare _ Nothing = True
    meetsMinFare dp (Just minFare) =
      maybe False ((>= minFare) . (.baseFare)) (HashMap.lookup dp.driverPoolResult.serviceTier tripQuoteDetailsHashMap)
    -- Closes over the outer args; only validTill, the cooldown, and the candidate list vary per call.
    tryAssign :: UTCTime -> Int -> [SDP.DriverPoolWithActualDistResult] -> m Bool
    tryAssign _ _ [] = pure False
    tryAssign validTill quoteRespondCoolDown (dp : rest) = do
      let driverId = cast dp.driverPoolResult.driverId
          unlockThisDriver = Redis.unlockRedis (offerQuoteLockKeyWithCoolDown driverId)
      locked <- Redis.tryLockRedis (offerQuoteLockKeyWithCoolDown driverId) quoteRespondCoolDown
      if not locked
        then tryAssign validTill quoteRespondCoolDown rest
        else do
          result :: Either SomeException Bool <- C.try $ do
            now <- getCurrentTime
            mbFreshPoolData <-
              listToMaybe
                <$> ( DPD.getDriverPoolDataBatch [driverId]
                        >>= DPDBuilder.refreshPreferenceLocks merchant.onlinePayment (fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled)
                    )
            walletMinBalanceEnforced <- isMinBalanceEnforced counterpartyDriver transporterConfig
            fleetPaysSubscription <- isFleetWalletSubscriptionCity transporterConfig
            let stillHasTierSelected = maybe False ((dp.driverPoolResult.serviceTier `elem`) . (.selectedServiceTiers)) mbFreshPoolData
                stillHasAutoAcceptTierSelected = maybe False ((dp.driverPoolResult.serviceTier `elem`) . fromMaybe [] . (.selectedAutoAcceptTiers)) mbFreshPoolData
            stillMgAllowsSilent <- mgAllowsSilentAssignM dp
            -- Deliberately NO dispatch-time wallet balance re-check here: the opt-in write gate
            -- (checkMinWalletBalance in postDriverUpdateServiceTiers) admits only sufficient
            -- balances and the debit-driven auto-revoke strips selections synchronously with
            -- every wallet decrease, so selectedAutoAcceptTiers + the cohort tag together are
            -- treated as the standing guarantee of eligibility. A stale selection in the ms
            -- window between debit commit and revoke strip is the accepted trade-off, chosen
            -- over one wallet DB read per candidate in the dispatch hot loop.
            -- Mirrors the pool-time guard in GetNearestDrivers.buildDriverResult and must stay
            -- identical to it: `subscribed` is a postpaid dues flag, so it is only the authority
            -- for a postpaid driver. A prepaid driver (including every fleet driver, who settles
            -- against the fleet owner's wallet) never carries it, so re-checking it here would
            -- reject at dispatch every driver that pooling just admitted.
            let isPrepaidEnabled = fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled
                isBillingEligible d = d.subscribed || isExemptFromPostpaidDuesFlag isPrepaidEnabled (DPD.financeFleetOwnerIdOf d) d.rideBillingModel
                isStillLive =
                  maybe False (\d -> not d.blocked && d.enabled && not (fromMaybe False d.isDisabledReasonFlag) && isBillingEligible d && isWalletMinBalanceEligible walletMinBalanceEnforced fleetPaysSubscription now cityServiceTiers d && isDriverModeEligibleHelper d.mode d.active) mbFreshPoolData
                    && stillHasTierSelected
                    && stillHasAutoAcceptTierSelected
                    && stillMgAllowsSilent
                -- No LTS entry at all reads as on-ride/unavailable, never as eligible.
                onRide = maybe True (.onRide) mbFreshPoolData
                -- Post-ride cool-off: skip silent-assign only, broadcast unaffected.
                coolOffPeriod = secondsToNominalDiffTime (fromMaybe 0 transporterConfig.driverCoolOffPeriod)
                inCoolOff = maybe False (\d -> maybe False (\endedAt -> diffUTCTime now endedAt < coolOffPeriod) d.lastRideEndedAt) mbFreshPoolData
            -- The Redis lock above expires after quoteRespondCoolDown while a quote stays Active for
            -- driverQuoteExpirationSeconds, so the lock alone does NOT rule out a live quote or a
            -- confirmed booking -- re-run the two DB guards respondQuote's Accept branch enforces.
            driverUnlockDelay <- asks (.driverUnlockDelay)
            activeQuotes <- QDrQt.findActiveQuotesByDriverId driverId driverUnlockDelay
            mbActiveBooking <-
              if DTC.isDynamicOfferTrip searchTry.tripCategory
                then runInMasterRedis $ QBE.findByTransactionIdAndStatuses searchReq.transactionId [DRB.NEW, DRB.TRIP_ASSIGNED]
                else pure Nothing
            if onRide || inCoolOff || not isStillLive || not (null activeQuotes) || isJust mbActiveBooking
              then pure False
              else do
                when (fromMaybe False ((.onNudgeRide) =<< mbFreshPoolData)) $
                  NudgeRide.endNudgeRideForAutoAssign (cast driverId)
                sReqFD <- buildSearchRequestForDriver searchTry searchReq tripQuoteDetailsHashMap batchNum validTill transporterConfig searchReq.riderId coinConfigCache fleetConfigs localTime True driverPoolCfg.autoAssignMaxPickupDistance Nothing dp
                -- Nested try: a failure after the SRFD row exists must retract it, otherwise the
                -- driver can still poll and manually accept an offer this loop already abandoned.
                assignResult :: Either SomeException [SearchRequestForDriver] <- C.try $ do
                  QSRD.createMany [sReqFD]
                  driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
                  driverStats <- QDriverStats.findById driverId >>= fromMaybeM DriverInfoNotFound
                  -- first Nothing: the allocator's silent-assign already bailed on any reused (NEW) booking above, so it never needs the reallocation assign.
                  (driverFCMPulledList, _) <- acceptDynamicOfferDriverRequest Nothing Nothing merchant.id searchReq.merchantOperatingCityId merchant searchTry searchReq driver sReqFD Nothing Nothing Nothing Nothing Nothing Nothing driverStats transporterConfig Nothing Nothing
                  respondedAt <- getCurrentTime
                  QSRD.updateDriverResponse (Just Accept) Inactive Nothing (Just respondedAt) (Just respondedAt) sReqFD.id
                  -- The same post-accept bundle respondQuote runs, so silent and manual accepts
                  -- stay indistinguishable to analytics, funnel metrics, score/pool counters, and IJ rrAccepted.
                  Analytics.recordFleetOperatorAnalytics transporterConfig (Analytics.OfferAccepted driverId searchTry.id.getId)
                  cityLabel <- SML.getCityLabel searchReq.merchantOperatingCityId
                  TM.incrementDriverResponseCounter merchant.shortId.getShortId cityLabel (show sReqFD.vehicleServiceTier) (show sReqFD.batchNumber) (show Accept) (SML.driverSearchReqFunnelLabels (SML.distanceBucketEdges transporterConfig) sReqFD)
                  -- Accept: city bt: + campaign rrAccepted (same as respondQuote).
                  -- Silent assign empties dispatchPool, so SRD rrReceived never runs — bump receive below.
                  -- setInactiveBySTId + AlreadyAccepted block a later manual Accept bump.
                  SLJourney.recordQuoteResponseAndCampaignMetrics
                    merchant.id
                    searchReq.merchantOperatingCityId
                    transporterConfig.timeDiffFromUtc
                    driverId
                    Accept
                  SLJourney.bumpCampaignSilentAssignMetrics
                    driverId
                    merchant.id
                    searchReq.merchantOperatingCityId
                    transporterConfig.timeDiffFromUtc
                  pure driverFCMPulledList
                case assignResult of
                  Left err -> do
                    logError $ "attemptPriorityDirectAssign: silent assign failed for driverId " <> driverId.getId <> ", searchTryId " <> searchTry.id.getId <> ": " <> show err
                    QSRD.updateDriverResponse Nothing Inactive Nothing Nothing Nothing sReqFD.id
                    pure False
                  Right driverFCMPulledList -> do
                    -- Retract any earlier-batch Active SRFDs so Nearby/Accept cannot re-accept this try.
                    QSRD.setInactiveBySTId Nothing searchTry.id.getId
                    LDS.driverScoreEventHandler searchReq.merchantOperatingCityId $
                      LDST.OnDriverAcceptingSearchRequest
                        { merchantId = merchant.id,
                          driverId,
                          searchTryId = searchTry.id,
                          searchReqId = searchReq.id,
                          restDriverIds = map (.driverId) driverFCMPulledList,
                          response = Accept
                        }
                    pure True
          case result of
            Right True -> pure True -- lock stays held; initializeRide releases it (same as manual accept)
            Left err -> do
              logError $ "attemptPriorityDirectAssign: candidate check failed for driverId " <> driverId.getId <> ", searchTryId " <> searchTry.id.getId <> ": " <> show err
              unlockThisDriver >> tryAssign validTill quoteRespondCoolDown rest
            Right False -> unlockThisDriver >> tryAssign validTill quoteRespondCoolDown rest
    -- True when the driver is an MgCampaign member AND has area preference set
    -- but the ride's drop falls outside it. Non-campaign drivers and drivers
    -- with no area preference set (Nothing = not applicable) are never filtered.
    isMgCampaignAreaPreferenceMismatch dp = do
      mgSource <- MgCampaign.resolveMgPerkSourceFromDriverTags localTime dp.driverPoolResult.driverTags
      case mgSource of
        MgCampaign.UseNoCampaign -> pure False
        MgCampaign.CampaignMember {} ->
          if not (MgCampaign.mgSkipBookingOutsideGeo mgSource)
            then pure False
            else case AreaPref.dropAreaMatch dp.driverPoolResult.driverTags (EMaps.getCoordinates <$> searchReq.toLocation) searchReq.toLocGeohash of
                   Just False -> do
                     logInfo $ "MgCampaign driver " <> dp.driverPoolResult.driverId.getId <> " filtered from batch: area preference mismatch for searchTry " <> searchTry.id.getId
                     pure True
                   _ -> pure False
    filterBatchForMgAreaPreference = filterM (fmap not . isMgCampaignAreaPreferenceMismatch)
    autoAcceptanceConfigForTier tier =
      DL.find (\vst -> vst.serviceTierType == tier) cityServiceTiers >>= (.autoAcceptanceConfig)
    isAutoAssignEnabledForTier tier =
      maybe False (.enabled) (autoAcceptanceConfigForTier tier)
    -- Checked against DriverPoolResult's typed field, not a driverTags marker -- avoids encode/decode mismatch.
    isPriorityCandidate dp =
      isAutoAssignEnabledForTier dp.driverPoolResult.serviceTier
        && UI.hasPriorityTag (show dp.driverPoolResult.serviceTier) dp
        && dp.driverPoolResult.serviceTier `elem` dp.driverPoolResult.selectedAutoAcceptTiers
        && dp.preferenceMatchScore == 1.0
        -- Farther-than-threshold drivers still get the normal broadcast, just no silent assign.
        && maybe True (dp.actualDistanceToPickup <=) driverPoolCfg.autoAssignMaxPickupDistance
    priorityCandidates = DL.filter isPriorityCandidate batch
    sortedPriority = DL.sortOn (.actualDistanceToPickup) priorityCandidates
