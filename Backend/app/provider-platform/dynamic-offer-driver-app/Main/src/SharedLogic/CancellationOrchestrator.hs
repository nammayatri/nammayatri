{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The single entry point for every consequence of a ride cancellation
-- (docs/backend/design/cancellation-consequence-matrix-plan.md).
--
-- Both cancel flows (customer via Domain.Action.Beckn.Cancel, driver/ops via
-- Domain.Action.UI.Ride.CancelRide.Internal) run the same three steps:
--
--   1. 'decideCancellationConsequences' — signals → fault verdict → consequence-matrix
--      row, resolved ONCE (Redis-cached per ride) into a 'CancellationDecision'.
--   2. 'applyImmediateConsequences'     — driver-side consequences: driver→rider
--      blacklist, driver overlay notification, the coin event, the driver money
--      penalty/credit, driver cancellation-rate counting, and IJ campaign
--      cancel behaviour metrics (dxCancel / dafCancel via Lib.BehaviorTracker.CampaignCancel).
--   3. 'applyTerminalConsequences'      — the customer-side money consequences.
--
-- BOTH run on every cancellation with an assigned ride, regardless of whether the
-- booking reallocates afterwards: the matrix (fault verdict + row) alone decides who
-- pays what — reallocation is booking-lifecycle mechanics, not a consequence gate.
--
-- Each matrix output column has exactly ONE dedicated executor function here; an executor
-- self-gates on its own column (absent column = no-op), so adding a consequence means one
-- column + one executor — no dispatch scattered across the codebase.
module SharedLogic.CancellationOrchestrator
  ( -- * The one decision every consequence reads
    CancellationDecision (..),
    ConsequenceCtx (..),
    cancellationSourceToType,
    decideCancellationConsequences,
    previewCancellationConsequences,

    -- * Consequence executors
    applyImmediateConsequences,
    applyTerminalConsequences,
    driverCancelMetricsWouldBump,

    -- * Charge computation (also used by soft-cancel + penalty previews)
    CancellationChargesOutcome (..),
    buildCancellationContext,
    getCancellationCharges,
    dropZeroCharge,
    cancellationPaymentChargeOf,

    -- * Location helpers
    driverDistanceToPickup,
    getDistanceToPickup,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import BecknV2.OnDemand.FareBreakup.Tax (TaxBreakup, mkTaxBreakup)
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified BecknV2.OnDemand.Settlement as Settlement
import qualified Data.HashMap.Strict as HM
import qualified Data.HashMap.Strict as HMS
import qualified Data.Map as M
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.CancellationConsequenceMatrix as DCCM
import qualified Domain.Types.CancellationReason as DTCR
import qualified Domain.Types.ConsequenceCollectionMode as CollectionMode
import Domain.Types.DriverLocation
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Merchant as DMerc
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.TransporterConfig as DTC
import qualified Environment
import EulerHS.Prelude hiding (whenJust)
import Kernel.External.Maps
import Kernel.Prelude hiding (any, elem, map, mapM_, notElem)
import Kernel.Storage.Clickhouse.Config
import qualified Kernel.Storage.Clickhouse.Config as CH
import qualified Kernel.Storage.ClickhouseV2 as CHV2
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer, KafkaProducerTools)
import Kernel.Types.Id
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common
import qualified Lib.BehaviorTracker.CampaignCancel as BTCancel
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.DriverCoins.Coins as DC
import qualified Lib.DriverCoins.Types as DCT
import qualified Lib.DriverScore as DS
import qualified Lib.DriverScore.Types as DST
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import Lib.Scheduler (SchedulerType)
import Lib.SessionizerMetrics.Types.Event
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.BehaviourManagement.AutoAcceptCancellation as AutoAcceptCancellation
import qualified SharedLogic.BehaviourManagement.ConsequenceDispatcher as BehaviorDispatch
import qualified SharedLogic.BehaviourManagement.PickupStallState as PickupStallState
import SharedLogic.CallBAPInternal
import qualified SharedLogic.CancellationConsequence as CancellationConsequence
import qualified SharedLogic.CancellationDues as SCD
import qualified SharedLogic.CancellationFault as CancellationFault
import qualified SharedLogic.CancellationSignals as CancellationSignals
import qualified SharedLogic.DriverCancellationPenalty as DCP
import qualified SharedLogic.DriverPool as DP
import qualified SharedLogic.DriverPool.AvailableForRides as AvailableForRides
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified SharedLogic.FareCalculator as FC
import SharedLogic.Finance.PostActions (PostActionsEnv)
import SharedLogic.GoogleTranslate (TranslateFlow)
import qualified SharedLogic.IncentiveJourney as SLJourney
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.CancellationConsequenceMatrix as CQCCM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RiderDetails as QRiderDetails
import Tools.Error
import qualified Tools.EventTracking as ET
import qualified Tools.Fields as Fields
import qualified Tools.Maps as Maps
import qualified Tools.Metrics as Metrics
import TransactionLogs.Types

depositForfeitFee :: SRB.Booking -> Maybe CancellationFault.FaultVerdict -> Maybe HighPrecMoney
depositForfeitFee booking mbVerdict = do
  deposit <- booking.bookingDeposit
  guard (CancellationFault.isCustomerAtFault mbVerdict && deposit > 0)
  pure deposit

hasPositiveDeposit :: SRB.Booking -> Bool
hasPositiveDeposit booking = maybe False (> 0) booking.bookingDeposit

-- | Everything a consequence executor may read, resolved exactly once per cancellation.
data CancellationDecision = CancellationDecision
  { signals :: CancellationSignals.CancellationSignals,
    faultVerdict :: Maybe CancellationFault.FaultVerdict,
    consequenceRow :: Maybe DCCM.CancellationConsequenceMatrix,
    cancelledBy :: DCT.CancellationType,
    reasonCode :: Maybe DTCR.CancellationReasonCode,
    disToPickup :: Maybe Meters
  }
  deriving (Generic)

-- | Call context shared by both executors; 'source' is the raw cancellation source
-- (ByUser / ByDriver / ByMerchant / ...) and gates the few source-specific legacy
-- behaviours (coin event only for user/driver cancels, DriverScore blocking only for
-- driver cancels, rider counters only for user cancels).
data ConsequenceCtx = ConsequenceCtx
  { merchant :: DMerc.Merchant,
    booking :: SRB.Booking,
    ride :: DRide.Ride,
    transporterConfig :: DTC.TransporterConfig,
    driver :: DP.Person,
    source :: SBCR.CancellationSource,
    decision :: CancellationDecision
  }
  deriving (Generic)

-- | Same flags as 'applyDriverCancellationRateCount': True when this cancel bumps the
-- driver's sliding-window cancel rate and/or bt: RIDE_CANCELLATION ACTION_COUNT.
-- Callers (IJ behavior tick) should publish only when this is True.
driverCancelMetricsWouldBump :: ConsequenceCtx -> Bool
driverCancelMetricsWouldBump ctx =
  let row = ctx.decision.consequenceRow
      countsTowardRate = maybe False (.countsTowardDriverCancellationRate) row
      countsTowardCount =
        maybe
          (ctx.source == SBCR.ByDriver)
          ((== CancellationFault.DriverAtFault) . (.atFault))
          ctx.decision.faultVerdict
   in countsTowardRate || countsTowardCount

-- | Map the persisted cancellation source to the type the verdict rules / matrix / coin
-- engine consume. This is the ONLY place this mapping lives — flows must never hardcode
-- CancellationByDriver/CancellationByCustomer (ops/merchant cancels used to be
-- mislabelled as driver cancels that way).
cancellationSourceToType :: SBCR.CancellationSource -> DCT.CancellationType
cancellationSourceToType = \case
  SBCR.ByUser -> DCT.CancellationByCustomer
  SBCR.ByDriver -> DCT.CancellationByDriver
  SBCR.ByMerchant -> DCT.CancellationByMerchant
  SBCR.ByAllocator -> DCT.CancellationByAllocator
  SBCR.ByApplication -> DCT.CancellationByApplication
  SBCR.ByFleetOwner -> DCT.CancellationByFleetOwner

-- | Shared by the real and preview resolution paths (decide/preview): fetch the city's
-- matrix rows ONCE and reuse them for both the cohort gate and resolution. Only pay for the
-- per-driver cohort lookup when the city actually has a cohort-targeted matrix row;
-- otherwise the driver's cohort ids can't change the outcome, so it's skipped on the hot
-- path. 'mbDriver' is the already-loaded Person when the caller has it (decide) — no extra
-- read; when it's Nothing (preview) and the gate is open, the Person is loaded here.
resolveCohortConsequenceRow ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  SRB.Booking ->
  DRide.Ride ->
  Maybe DP.Person ->
  Maybe CancellationFault.FaultVerdict ->
  DCT.CancellationType ->
  DTC.TransporterConfig ->
  m (Maybe DCCM.CancellationConsequenceMatrix)
resolveCohortConsequenceRow booking ride mbDriver mbFaultVerdict cancelledBy transporterConfig = do
  consequenceRows <- CQCCM.findAllByMerchantOpCityId booking.merchantOperatingCityId
  driverCohortJourneyMappingIds <-
    if CancellationConsequence.cityRowsHaveCohort consequenceRows
      then do
        now <- getCurrentTime
        mbTags <- case mbDriver of
          Just driver -> pure driver.driverTag
          Nothing -> ((.driverTag) =<<) <$> QPerson.findById ride.driverId
        pure (SLJourney.cohortJourneyMappingIdsFromTags mbTags now)
      else pure []
  consequenceInput <- CancellationConsequence.buildConsequenceInputFromBooking booking ride mbFaultVerdict cancelledBy transporterConfig ride.driverId driverCohortJourneyMappingIds
  CancellationConsequence.resolveConsequenceFromRows consequenceRows consequenceInput

decideCancellationConsequences ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    ClickhouseFlow m r
  ) =>
  SRB.Booking ->
  DRide.Ride ->
  DP.Person ->
  DTC.TransporterConfig ->
  SBCR.CancellationSource ->
  Maybe DTCR.CancellationReasonCode ->
  Maybe Meters ->
  m CancellationDecision
decideCancellationConsequences booking ride driver transporterConfig source reasonCode disToPickup = do
  let cancelledBy = cancellationSourceToType source
  (signals, mbFaultVerdict) <- buildCancellationContext booking ride transporterConfig cancelledBy reasonCode disToPickup
  mbConsequenceRow <- resolveCohortConsequenceRow booking ride (Just driver) mbFaultVerdict cancelledBy transporterConfig
  pure
    CancellationDecision
      { signals = signals,
        faultVerdict = mbFaultVerdict,
        consequenceRow = mbConsequenceRow,
        cancelledBy = cancelledBy,
        reasonCode = reasonCode,
        disToPickup = disToPickup
      }

-- | Consequences that apply to EVERY cancellation with an assigned ride, regardless of
-- whether the booking subsequently reallocates: a customer forced to cancel because the
-- driver never moved must still produce the driver-side consequences (including IJ
-- campaign dxCancel/dafCancel behaviour bumps).
applyImmediateConsequences ::
  ( EncFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    Metrics.HasBPPMetrics m r,
    HasKafkaProducer r,
    HasField "searchRequestExpirationSeconds" r NominalDiffTime,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    Metrics.HasSendSearchRequestToDriverMetrics m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "singleBatchProcessingTempDelay" r NominalDiffTime,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ltsCfg" ::: LT.LocationTrackingeServiceConfig],
    HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    TranslateFlow m r,
    LT.HasLocationService m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasShortDurationRetryCfg r c,
    Redis.HedisFlow m r,
    EventStreamFlow m r,
    Metrics.HasCoreMetrics r,
    HasFlowEnv m r '["appBackendBapInternal" ::: AppBackendBapInternal],
    PostActionsEnv r,
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    HasField "blackListedJobs" r [Text],
    HasField "enableLtsPoolDataForPooling" r Bool,
    Redis.HedisLTSFlowEnv r,
    ClickhouseFlow m r,
    Finance.HasActorInfo m r,
    IJBeamFlow.BeamFlow m r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    Metrics.CoreMetrics m
  ) =>
  ConsequenceCtx ->
  Maybe Bool ->
  m ()
applyImmediateConsequences ctx doCancellationRateBasedBlocking = do
  -- consequences never block the cancel itself: any failure here is logged and dropped
  resultE <- withTryCatch "applyImmediateConsequences" $ do
    applyDriverRiderBlacklist
    applyDriverOverlayNotification
    applyDriverCoinEvent
    applyCancellationAnalytics
    applyCancellationTrackingEvent
    applyDriverMoneyConsequence ctx.driver
    applyDriverCancellationRateCount ctx.driver
    applyCampaignCancelBehaviorMetrics
    applyAutoAcceptCancellationBehaviour
    applyAvailableForRidesRevocation
  case resultE of
    Left err -> logError $ "applyImmediateConsequences failed for rideId " <> ctx.ride.id.getId <> ": " <> show err
    Right _ -> pure ()
  where
    row = ctx.decision.consequenceRow

    -- column: blacklistDriverForRiderSeconds — keep this driver out of this rider's pool
    -- (must run BEFORE any reallocation decision so the reallocated search excludes them)
    applyDriverRiderBlacklist =
      whenJust ((.blacklistDriverForRiderSeconds) =<< row) $ \blacklistTtl ->
        whenJust ctx.booking.riderId (DP.addDriverToRiderCancelledList blacklistTtl ctx.ride.driverId)

    -- column: driverNotificationKey — overlay to the driver explaining the consequence
    applyDriverOverlayNotification =
      whenJust ((.driverNotificationKey) =<< row) $ \overlayKey ->
        fork "cancellationConsequenceDriverNotify" $
          void $ BehaviorDispatch.sendOverlayByKey (BehaviorDispatch.DispatchContext {merchantId = ctx.transporterConfig.merchantId, merchantOperatingCityId = ctx.booking.merchantOperatingCityId, counterConfig = Nothing, actionEvent = Nothing}) ctx.ride.driverId overlayKey Nothing

    -- column: driverDeduction (COIN variant, consumed inside the coin engine) — fires for
    -- genuine customer/driver cancels only, never ops ones
    applyDriverCoinEvent =
      when (ctx.source == SBCR.ByUser || ctx.source == SBCR.ByDriver) $
        fork "cancellationConsequenceCoinEvent" $
          DC.driverCoinsEvent ctx.ride.driverId Nothing ctx.merchant.id ctx.booking.merchantOperatingCityId (DCT.Cancellation ctx.ride.createdAt ctx.booking.distanceToPickup ctx.decision.disToPickup ctx.decision.cancelledBy (fromMaybe (DTCR.CancellationReasonCode "OTHER") ctx.decision.reasonCode) (CancellationConsequence.driverCoinDeduction =<< row) ((.id.getId) <$> row)) (Just ctx.ride.id.getId) ctx.ride.vehicleVariant (Just ctx.booking.vehicleServiceTier) (Just ctx.booking.configInExperimentVersions) Nothing

    -- external analytics (Breeze etc.): one event per cancelled ride, whoever cancelled
    applyCancellationTrackingEvent =
      fork "track driver ride cancelled event" $
        ET.trackEvent ctx.ride.merchantOperatingCityId $ ET.DriverRideCancelled ctx.ride.driverId.getId ctx.ride.id.getId (show ctx.source)

    -- source-based cancellation analytics + operator dashboard counters (moved from the
    -- retired RideCancel tag computation — the fault verdict is the judgment now)
    applyCancellationAnalytics =
      Analytics.updateCancellationAnalyticsAndDriverStats ctx.transporterConfig ctx.ride ctx.source ((.atFault) <$> ctx.decision.faultVerdict)

    -- column: driverDeduction (MoneyDeduction charges the driver via DriverFee/wallet;
    -- MoneyAddition credits them, wallet only — the adapter in CancellationConsequence
    -- turns the constructor into the signed amount DCP expects). Row-driven for every
    -- source, so customer-at-fault rows can compensate the driver with money.
    applyDriverMoneyConsequence driver =
      whenJust ((\r -> CancellationConsequence.driverMoneyDeduction r (FC.netRideFare ctx.booking.fareParams ctx.booking.estimatedFare)) =<< row) $ \signedAmount ->
        fork "cancellationConsequenceDriverMoney" $ do
          -- read off the search request, not the booking: reallocating near pickup books the
          -- next driver with booking.isScheduled = False (SharedLogic.Cancel). booking.isScheduled
          -- is only the fallback for a missing search request — it is never True for an instant search.
          isScheduledSearch <- maybe ctx.booking.isScheduled (.isScheduled) <$> QSRLite.findByTransactionIdAndMerchantIdLite ctx.booking.transactionId ctx.booking.providerId
          let isWalletEnabled = fromMaybe False ctx.merchant.prepaidSubscriptionAndWalletEnabled || ctx.transporterConfig.driverWalletConfig.enableDriverWallet
              isScheduledRidePenaltyOrRewardApplicable = isScheduledSearch && fromMaybe False ctx.transporterConfig.scheduledRideConfig.enableScheduledRidePenaltyOrReward
          DCP.accumulateCancellationPenalty (isWalletEnabled || isScheduledRidePenaltyOrRewardApplicable) ctx.booking ctx.ride (Just signedAmount) ctx.transporterConfig driver

    applyAvailableForRidesRevocation =
      when (CancellationFault.isDriverAtFault ctx.decision.faultVerdict) $ do
        now <- getCurrentTime
        when (AvailableForRides.holdsLiveTag now ctx.driver.driverTag) $ do
          logInfo $ "AvailableForRides turned off for driver " <> ctx.ride.driverId.getId <> " after at-fault cancellation of ride " <> ctx.ride.id.getId
          AvailableForRides.dropTag AvailableForRides.DRIVER_AT_FAULT_CANCELLATION ctx.ride.driverId

    -- column: countsTowardDriverCancellationRate — driver-initiated cancels go through the
    -- full DriverScore event (rate counter + repeat-offender blocking); customer-initiated
    -- cancels judged against the driver bump only the sliding-window counter.
    -- The bt: RIDE_CANCELLATION ACTION_COUNT (pool cancelledRidesToday/Weekly, cancellation
    -- ratio) counts DriverAtFault verdicts whoever cancelled; in a city with no fault rules
    -- (no verdict) it counts driver-initiated cancels.
    applyDriverCancellationRateCount driver = do
      let countsTowardRate = maybe False (.countsTowardDriverCancellationRate) row
          countsTowardCount =
            maybe
              (ctx.source == SBCR.ByDriver)
              ((== CancellationFault.DriverAtFault) . (.atFault))
              ctx.decision.faultVerdict
      -- Gate on the fault verdict, not on who pressed cancel. A driver who stalls until the
      -- rider cancels is at fault just the same; those cancels already bumped the counters but
      -- never triggered an evaluation, so the driver was judged only on their next self-cancel.
      -- The handler owns both counter increments now, and keeps its driver-cancel-only side
      -- effects behind cancelledByDriver. Ops cancels (ByApplication / ByMerchant) still never
      -- reach the ladder.
      let cancelledByDriver = ctx.source == SBCR.ByDriver
          riderPressedButDriverAtFault = ctx.source == SBCR.ByUser && (countsTowardCount || countsTowardRate)
      when (cancelledByDriver || riderPressedButDriverAtFault) $
        DS.driverScoreEventHandler ctx.ride.merchantOperatingCityId DST.OnDriverCancellation {countsTowardCancellationRate = countsTowardRate, countsTowardCancellationCount = countsTowardCount, merchantId = ctx.merchant.id, driver = driver, rideFare = Just ctx.booking.estimatedFare, currency = ctx.booking.currency, distanceUnit = ctx.booking.distanceUnit, doCancellationRateBasedBlocking = doCancellationRateBasedBlocking, cancelledByDriver = cancelledByDriver}

    applyAutoAcceptCancellationBehaviour =
      when (ctx.booking.isAutoAccepted == Just True) $
        fork "autoAcceptCancellationBehaviour" $
          AutoAcceptCancellation.recordAutoAcceptCancellation ctx.transporterConfig ctx.ride.driverId ctx.ride.merchantOperatingCityId ctx.ride.id ctx.booking.vehicleServiceTier (CancellationFault.mkFaultVerdictData ctx.decision.signals ctx.decision.cancelledBy ctx.decision.reasonCode) ctx.decision.faultVerdict

    -- Campaign cancellationRate = (dxCancel + dafCancel) / rrAccepted.
    -- Independent bumps (both may fire on one event) — Lib.BehaviorTracker.CampaignCancel:
    --   dxCancel  = ByDriver && DAF verdict
    --   dafCancel = DAF verdict && not bailableCancel (any canceller)
    -- City/fleet cancel-rate paths (wouldBump / matrix) are unchanged.
    -- bumpCampaignBehaviorMetric publishes BehaviourMetricTick; do not also publish a bare
    -- RIDE_CANCELLATION tick (would double-count / mis-attribute ByUser cancels).
    applyCampaignCancelBehaviorMetrics = do
      let cancelSource = case ctx.source of
            SBCR.ByDriver -> BTCancel.CancelByDriver
            SBCR.ByUser -> BTCancel.CancelByCustomer
            _ -> BTCancel.CancelByOther
          isDaf = CancellationFault.isDriverAtFault ctx.decision.faultVerdict
          bailableCancel = CancellationFault.isBailableCancel ctx.decision.faultVerdict
          bumps = BTCancel.resolveCampaignCancelBumps cancelSource isDaf bailableCancel
      mapM_
        ( \bump ->
            SLJourney.bumpCampaignBehaviorMetric
              ctx.ride.driverId
              ctx.merchant.id
              ctx.booking.merchantOperatingCityId
              ctx.transporterConfig.timeDiffFromUtc
              bump.metric
              1
              bump.actionType
        )
        bumps

-- | Customer-side money consequences, applied on every cancelled ride — including when
-- the booking reallocates (the row decides whether the customer pays; on a reallocated
-- booking the charge lands as dues and is collected on the next ride). Owns: the charge
-- outcome (soft-cancel fee reuse for user cancels, else the matrix), the dues write
-- (SCD — the only dues writer), the ride charge total, the rider counters, and the
-- finance ledger entries (via the passed callback, so the ledger implementation stays
-- with the cancel internals without an import cycle).
--
-- Never throws: any failure is logged and reported as "no charge".
applyTerminalConsequences ::
  ( EncFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasKafkaProducer r,
    HasField "shortDurationRetryCfg" r RetryCfg,
    HasFlowEnv m r '["ltsCfg" ::: LT.LocationTrackingeServiceConfig],
    HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    ClickhouseFlow m r
  ) =>
  ConsequenceCtx ->
  -- | create finance ledger entries: base -> gst -> prepaid-balance debit -> m ()
  (HighPrecMoney -> Maybe TaxBreakup -> Maybe HighPrecMoney -> m ()) ->
  m (Maybe CancellationChargesOutcome)
applyTerminalConsequences ctx createLedgerEntries = do
  let booking = ctx.booking
      ride = ctx.ride
      transporterConfig = ctx.transporterConfig
      decision = ctx.decision
      isWalletEnabled = fromMaybe False ctx.merchant.prepaidSubscriptionAndWalletEnabled || transporterConfig.driverWalletConfig.enableDriverWallet
      depositOutcome =
        depositForfeitFee booking decision.faultVerdict <&> \d ->
          CancellationChargesOutcome
            { fee = Just d,
              feeTax = Nothing,
              commission = Nothing,
              commissionTax = Nothing,
              feeTaxConfig = Nothing,
              consequenceRowId = Nothing,
              collectionMode = Nothing
            }
  case booking.riderId of
    Nothing -> pure Nothing
    Just riderId -> do
      chargesE <- withTryCatch "applyTerminalConsequences" $ do
        -- column: (implicit) rider lifetime cancel counter — customer-initiated cancels only
        when (ctx.source == SBCR.ByUser) $
          void $ QRiderDetails.updateCancelledRidesCount riderId.getId
        -- column: countsTowardCustomerCancellationStats
        when (maybe False (.countsTowardCustomerCancellationStats) decision.consequenceRow) $
          QRiderDetails.updateValidCancellationsCount riderId.getId
        -- columns: customerDeduction + customerCommissionAndTax + collectionMode
        mbOutcome <-
          if hasPositiveDeposit booking
            then pure Nothing
            else case (ctx.source == SBCR.ByUser, ride.cancellationFeeIfCancelled, ride.cancellationConsequenceRowIdIfCancelled) of
              (True, Just softCancelTotal, Just quotedRowId) ->
                softCancelOutcome softCancelTotal (fromMaybe 0 ride.cancellationFeeTaxIfCancelled) quotedRowId
              _ ->
                if transporterConfig.canAddCancellationFee
                  then do
                    mbO <- chargesOutcomeFromRow booking decision.consequenceRow
                    pure (dropZeroCharge <$> mbO)
                  else pure Nothing
        whenJust mbOutcome $ \outcome ->
          whenJust outcome.fee $ \baseFee -> do
            let gst = Tax.taxTotal outcome.feeTax
                totalCharges = baseFee + gst
                mbCancellationPaymentCharge = cancellationPaymentChargeOf booking outcome.collectionMode totalCharges
                carriesForwardDues = CancellationConsequence.shouldCarryForwardDues decision.consequenceRow
            logTagInfo ("bookingId-" <> booking.id.getId) ("cancellation charge applied: base=" <> show baseFee <> " tax=" <> show gst <> " row=" <> show outcome.consequenceRowId)
            -- a NEGATIVE total is a customer CREDIT (matrix addition): it only reduces
            -- outstanding dues inside SCD (clamped at zero) — no ride charge, no counters,
            -- no ledger entries
            when (totalCharges > 0) $
              QRide.updateCancellationChargesOnCancel (Just totalCharges) ride.id
            whenJust ((,) <$> booking.taxRates <*> outcome.feeTaxConfig) $ \(rates, feeTaxConfig) ->
              QRB.updateTaxRates (Just Tax.DriverTaxRates {regime = rates.regime, riderPayable = rates.riderPayable {FB.cancellationFee = Just feeTaxConfig}, driverDeductible = rates.driverDeductible}) booking.id
            SCD.applyCancellationCharge
              SCD.ApplyCancellationChargeReq
                { ride = ride,
                  riderId = riderId,
                  totalCharges = totalCharges,
                  currency = booking.currency,
                  cancellationFee = outcome.fee,
                  cancellationFeeTax = outcome.feeTax,
                  cancellationCommission = outcome.commission,
                  cancellationCommissionTax = outcome.commissionTax,
                  paymentCharge = fst <$> mbCancellationPaymentCharge,
                  paymentChargeTax = snd =<< mbCancellationPaymentCharge,
                  consequenceRowId = outcome.consequenceRowId,
                  collectionMode = outcome.collectionMode,
                  carryForwardEnabled = carriesForwardDues
                }
            when (ctx.source == SBCR.ByUser && totalCharges > 0 && carriesForwardDues) $
              QRiderDetails.updateCancellationDueRidesCount riderId.getId
            let driverCancellationEarnings = baseFee + (if fromMaybe False booking.fareParams.isVatTaxType then gst else 0)
            when (isWalletEnabled && totalCharges > 0 && not carriesForwardDues) $
              createLedgerEntries baseFee outcome.feeTax ((\r -> CancellationConsequence.driverRideCreditDeduction r driverCancellationEarnings) =<< decision.consequenceRow)
        let mbTotalCharges = mbOutcome >>= \o -> (\fee -> fee + Tax.taxTotal o.feeTax) <$> o.fee
            isFreeCancellation = maybe True (== 0) mbTotalCharges
        when (ctx.source == SBCR.ByUser && isWalletEnabled && isFreeCancellation && not (hasPositiveDeposit booking)) $
          createLedgerEntries 0 Nothing Nothing
        pure mbOutcome
      case chargesE of
        Left err -> do
          logError $ "applyTerminalConsequences failed for rideId " <> ctx.ride.id.getId <> ": " <> show err
          pure depositOutcome
        Right res -> pure (depositOutcome <|> res)
  where
    softCancelOutcome softCancelTotal quotedTax rowId = do
      rows <- CQCCM.findAllByMerchantOpCityId ctx.booking.merchantOperatingCityId
      let mbRow = listToMaybe (filter (\r -> r.id.getId == rowId) rows)
          base = softCancelTotal - quotedTax
          -- same basis as the real-charge path: this supplies only the
          -- commission (fee and tax come from the quote), but a percentage must be
          -- reckoned on the pass-through-free fare wherever it is taken.
          breakup = mbRow <&> \row -> CancellationConsequence.computeCustomerCharge row (FC.customerCancellationFareBasis ctx.booking.fareParams ctx.booking.estimatedFare) ctx.booking.bookingDeposit
      pure $
        Just
          CancellationChargesOutcome
            { fee = Just base,
              feeTax = mfilter ((== quotedTax) . (.total)) (breakup >>= (.feeTax)) <|> mkTaxBreakup (mfilter (> 0) (Just quotedTax)) Nothing Nothing Nothing,
              commission = breakup >>= (.commission),
              commissionTax = breakup >>= (.commissionTax),
              feeTaxConfig = CancellationConsequence.customerFeeTaxConfig =<< mbRow,
              consequenceRowId = Just rowId,
              collectionMode = show <$> (mbRow >>= (.collectionMode))
            }

-- | Cancellation charge outcome for the customer side: the fee/tax pair and the
--   platform's commission on it. Every field is optional —
--   a Nothing fee means no charge applies (downstream skips the dues/counter writes).
data CancellationChargesOutcome = CancellationChargesOutcome
  { fee :: Maybe HighPrecMoney,
    feeTax :: Maybe TaxBreakup,
    commission :: Maybe HighPrecMoney,
    commissionTax :: Maybe TaxBreakup,
    feeTaxConfig :: Maybe Tax.TaxConfig,
    -- id of the CancellationConsequenceMatrix row that produced this outcome (audit trail)
    consequenceRowId :: Maybe Text,
    -- show ConsequenceCollectionMode from the row; persisted on the dues row so the BAP
    -- handoff (immediate capture vs next-ride dues) can consume it later
    collectionMode :: Maybe Text
  }
  deriving (Generic, Show)

-- | Build the canonical cancellation signals and the (cached, once-per-ride) fault
-- verdict for a cancel flow. Callers fetch the driver's current distance to pickup
-- themselves so flows that already have it don't pay for a second LTS call.
buildCancellationContext ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    ClickhouseFlow m r
  ) =>
  SRB.Booking ->
  DRide.Ride ->
  DTC.TransporterConfig ->
  DCT.CancellationType ->
  Maybe DTCR.CancellationReasonCode ->
  Maybe Meters ->
  m (CancellationSignals.CancellationSignals, Maybe CancellationFault.FaultVerdict)
buildCancellationContext booking ride transporterConfig cancelledBy reasonCode cancellationDisToPickup = do
  signals <- buildRideCancellationSignals booking ride transporterConfig cancellationDisToPickup
  mbFaultVerdict <-
    CancellationFault.getOrComputeFaultVerdict ride (Just booking.transactionId) transporterConfig.timeDiffFromUtc $
      CancellationFault.mkFaultVerdictData signals cancelledBy reasonCode
  pure (signals, mbFaultVerdict)

buildRideCancellationSignals ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    ClickhouseFlow m r
  ) =>
  SRB.Booking ->
  DRide.Ride ->
  DTC.TransporterConfig ->
  Maybe Meters ->
  m CancellationSignals.CancellationSignals
buildRideCancellationSignals booking ride transporterConfig cancellationDisToPickup =
  CancellationSignals.buildCancellationSignals
    CancellationSignals.CancellationSignalsReq
      { ride = ride,
        quoteId = booking.quoteId,
        bookingCreatedAt = Just booking.createdAt,
        scheduledPickupTime = Just booking.startTime,
        fallbackDurationToPickup = booking.dqDurationToPickup,
        initialDisToPickup = booking.distanceToPickup,
        cancellationDisToPickup = cancellationDisToPickup,
        arrivedPickupThreshold = transporterConfig.arrivedPickupThreshold,
        isScheduled = booking.isScheduled,
        includePickupJourney = PickupStallState.runBehaviourEngineForRide booking.isScheduled (transporterConfig.pickupStallMonitoringConfig >>= (.runBehaviourEngineForScheduled))
      }

-- | Dry-run twin of 'decideCancellationConsequences' for previews (driver penalty check,
-- what-if screens): the SAME signals → fault verdict → matrix row pipeline, but WITHOUT
-- the per-ride Redis caches or the ride-row verdict persistence — the cancellation may
-- never happen, so nothing may be left behind.
previewCancellationConsequences ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    ClickhouseFlow m r
  ) =>
  SRB.Booking ->
  DRide.Ride ->
  DTC.TransporterConfig ->
  SBCR.CancellationSource ->
  Maybe DTCR.CancellationReasonCode ->
  Maybe Meters ->
  m CancellationDecision
previewCancellationConsequences booking ride transporterConfig source reasonCode disToPickup = do
  let cancelledBy = cancellationSourceToType source
  signals <- buildRideCancellationSignals booking ride transporterConfig disToPickup
  mbFaultVerdict <-
    CancellationFault.computeFaultVerdictDryRun ride (Just booking.transactionId) transporterConfig.timeDiffFromUtc $
      CancellationFault.mkFaultVerdictData signals cancelledBy reasonCode
  -- Preview has no pre-loaded Person; the shared helper loads it only when the cohort gate
  -- is open (cohort-targeted city), so non-cohort previews pay nothing extra.
  mbConsequenceRow <- resolveCohortConsequenceRow booking ride Nothing mbFaultVerdict cancelledBy transporterConfig
  pure
    CancellationDecision
      { signals = signals,
        faultVerdict = mbFaultVerdict,
        consequenceRow = mbConsequenceRow,
        cancelledBy = cancelledBy,
        reasonCode = reasonCode,
        disToPickup = disToPickup
      }

-- | Build the customer charge outcome from an (already resolved) matrix row — shared by
-- the real-cancel calculation and the dry-run soft-cancel preview.
chargesOutcomeFromRow ::
  (MonadFlow m) =>
  SRB.Booking ->
  Maybe DCCM.CancellationConsequenceMatrix ->
  m (Maybe CancellationChargesOutcome)
chargesOutcomeFromRow booking = \case
  Nothing -> pure Nothing
  Just row -> do
    let breakup = CancellationConsequence.computeCustomerCharge row (FC.customerCancellationFareBasis booking.fareParams booking.estimatedFare) booking.bookingDeposit
    logTagInfo ("bookingId-" <> getId booking.id) ("consequence matrix row " <> row.id.getId <> ": fee=" <> show breakup.fee <> " tax=" <> show breakup.feeTax <> " commission=" <> show breakup.commission)
    pure $
      Just
        CancellationChargesOutcome
          { fee = breakup.fee,
            feeTax = breakup.feeTax,
            commission = breakup.commission,
            commissionTax = breakup.commissionTax,
            feeTaxConfig = CancellationConsequence.customerFeeTaxConfig row,
            consequenceRowId = Just row.id.getId,
            collectionMode = show <$> row.collectionMode
          }

cancellationPaymentChargeOf :: SRB.Booking -> Maybe Text -> HighPrecMoney -> Maybe (HighPrecMoney, Maybe TaxBreakup)
cancellationPaymentChargeOf booking mbCollectionMode totalCharges = do
  details <- booking.paymentChargeDetails
  guard (mbCollectionMode `elem` (Just . show <$> [CollectionMode.ImmediateCapture, CollectionMode.PayBeforeNextRide]) && maybe False (`notElem` [DMPM.Cash, DMPM.BoothOnline]) booking.paymentInstrument)
  let charge = Settlement.chargeOn details totalCharges
  pure (charge.taxExclusive, Tax.taxOn (maybe Tax.VAT Tax.chargeRegime details.chargeTax) details.chargeTax (Tax.Exclusive charge.taxExclusive))

-- | A computed-but-zero total charge means "nothing to collect": drop the fee (and with it
-- the commission) so downstream skips the dues/counter writes.
dropZeroCharge :: CancellationChargesOutcome -> CancellationChargesOutcome
dropZeroCharge o = case o.fee of
  Just charges
    | charges + Tax.taxTotal o.feeTax == 0 ->
      CancellationChargesOutcome {fee = Nothing, feeTax = Nothing, commission = Nothing, commissionTax = Nothing, feeTaxConfig = Nothing, consequenceRowId = o.consequenceRowId, collectionMode = o.collectionMode}
  _ -> o

-- | Compute (without applying) the customer cancellation charge — used by the
-- soft-cancel preview (API.Beckn.Cancel). Fully DRY-RUN: no Redis caches, no ride-row
-- verdict persistence, no cached matrix row. A preview must never freeze a verdict for a
-- cancellation that may not happen — riders opening the cancel screen used to persist a
-- customer-attributed verdict (typically early_customer_cancel) that a later REAL cancel,
-- even a driver one, then reused from the cache.
getCancellationCharges ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    HasKafkaProducer r,
    EsqDBReplicaFlow m r,
    HasField "shortDurationRetryCfg" r RetryCfg,
    HasFlowEnv m r '["ltsCfg" ::: LT.LocationTrackingeServiceConfig],
    HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    ClickhouseFlow m r
  ) =>
  SRB.Booking ->
  DRide.Ride ->
  SBCR.CancellationSource ->
  Maybe DTCR.CancellationReasonCode ->
  m (Maybe CancellationChargesOutcome)
getCancellationCharges booking ride source reasonCode = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  case booking.riderId of
    Nothing -> return Nothing
    Just _rid
      | hasPositiveDeposit booking -> do
        (cancellationDisToPickup, _mbLocation) <- getDistanceToPickup booking (Just ride)
        decision <- previewCancellationConsequences booking ride transporterConfig source reasonCode cancellationDisToPickup
        return $
          depositForfeitFee booking decision.faultVerdict <&> \deposit ->
            CancellationChargesOutcome
              { fee = Just deposit,
                feeTax = Nothing,
                commission = Nothing,
                commissionTax = Nothing,
                feeTaxConfig = Nothing,
                consequenceRowId = Nothing,
                collectionMode = Nothing
              }
      | transporterConfig.canAddCancellationFee -> do
        (cancellationDisToPickup, _mbLocation) <- getDistanceToPickup booking (Just ride)
        decision <- previewCancellationConsequences booking ride transporterConfig source reasonCode cancellationDisToPickup
        mbOutcome <- chargesOutcomeFromRow booking decision.consequenceRow
        return (dropZeroCharge <$> mbOutcome)
      | otherwise -> return Nothing

driverDistanceToPickup ::
  ( EncFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    Maps.HasCoordinates tripStartPos,
    Maps.HasCoordinates tripEndPos,
    ToJSON tripStartPos,
    ToJSON tripEndPos,
    HasKafkaProducer r
  ) =>
  SRB.Booking ->
  tripStartPos ->
  tripEndPos ->
  m Meters
driverDistanceToPickup booking tripStartPos tripEndPos = do
  distRes <-
    Maps.getDistanceForCancelRide booking.providerId booking.merchantOperatingCityId (Just booking.id.getId) $
      Maps.GetDistanceReq
        { origin = tripStartPos,
          destination = tripEndPos,
          travelMode = Just Maps.CAR,
          distanceUnit = booking.distanceUnit,
          sourceDestinationMapping = Nothing
        }
  return $ distRes.distance

getDistanceToPickup ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    HasField "shortDurationRetryCfg" r RetryCfg,
    EncFlow m r,
    HasKafkaProducer r,
    HasFlowEnv m r '["ltsCfg" ::: LT.LocationTrackingeServiceConfig],
    HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    EsqDBReplicaFlow m r
  ) =>
  SRB.Booking ->
  Maybe DRide.Ride ->
  m (Maybe Meters, Maybe DriverLocation)
getDistanceToPickup booking mbRide = do
  case mbRide of
    Just ride -> do
      mbDriver <- QPerson.findById ride.driverId
      mbLocation <- do
        driverLocations <- withTryCatch "driversLocation:getDistanceToPickup" $ LF.driversLocationByCloudType [ride.driverId] (mbDriver >>= (.cloudType))
        case driverLocations of
          Left err -> do
            logError ("Failed to fetch Driver Location with error : " <> show err)
            return Nothing
          Right locations -> return $ listToMaybe locations
      case mbLocation of
        Just location -> do
          distance <- driverDistanceToPickup booking (getCoordinates location) (getCoordinates booking.fromLocation)
          return (Just distance, Just location)
        Nothing -> return (Nothing, Nothing)
    _ -> return (Nothing, Nothing)
