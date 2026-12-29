{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Ride.EndRide.Internal
  ( endRideTransaction,
    processEndRideFinance,
    processEndRideFollowUps,
    createEndRideFollowUpsJob,
    KeyClaim (..),
    lockEndRideFollowUps,
    unlockEndRideFollowUps,
    isSameRideEnd,
    putDiffMetric,
    getRouteAndDistanceBetweenPoints,
    safeMod,
    getCurrentDate,
    getRidesAndDistancefromZscore,
    getRouteInfoWithShortestDuration,
    mkDriverFeeCalcJobFlagKey,
    getDriverFeeCalcJobFlagKey,
    getPlan,
    pickWaypoints,
    getDriverFeeBillNumberKey,
    mkDriverFeeBillNumberKey,
    mkDriverFee,
    getDriverFeeCalcJobCache,
    setDriverFeeCalcJobCache,
    makeDriverLeaderBoardKey,
    getMonth,
    pickedWaypointsForEditDestination,
    pickNWayPoints,
    makeSubscriptionRunningBalanceLockKey,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified BecknV2.OnDemand.Settlement as Fields
import qualified Data.HashMap.Strict as HM
import qualified Data.List as DL
import qualified Data.Map as M
import qualified Data.Text as T
import Data.Time hiding (getCurrentTime, secondsToNominalDiffTime)
import qualified Domain.Action.Dashboard.Common as DCommon
import qualified Domain.Action.Internal.DriverMode as DDriverMode
import qualified Domain.Action.UI.Plan as Plan
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.CancellationCharges as DCC
import qualified Domain.Types.ConditionalCharges as DAC
import qualified Domain.Types.DriverFee as DF
import qualified Domain.Types.DriverInformation as DI
import Domain.Types.DriverPlan
import Domain.Types.Extra.MerchantPaymentMethod
import Domain.Types.Extra.RideEndFastPath (RideEndLevel (..))
import qualified Domain.Types.FareParameters as DFare
import qualified Domain.Types.FarePolicy as DFP
import Domain.Types.FinancialYear (financialYearOf)
import "beckn-spec" Domain.Types.Invoice (IssuedToType (..))
import qualified "beckn-spec" Domain.Types.Invoice as BeckInvoice
import qualified Domain.Types.LeaderBoardConfigs as LConfig
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as Fields
import Domain.Types.PaymentChargeBearer (PaymentChargeBearer (..))
import qualified Domain.Types.Person as DP
import Domain.Types.Plan
import qualified Domain.Types.Ride as Ride
import qualified Domain.Types.RiderDetails as RD
import Domain.Types.SubscriptionConfig as DSC
import qualified Domain.Types.SubscriptionPurchase as DSP
import Domain.Types.TranslationKeys (DriverPushKey (..))
import Domain.Types.TransporterConfig hiding (InvoiceConfig)
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleVariant as Variant
import qualified Domain.Types.VendorFee as DVF
import qualified Domain.Types.VendorSplitDetails as Fields
import qualified Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (any, elem, foldr, id, length, map, mapM_, null, readMaybe)
import GHC.Float (double2Int)
import Kernel.External.Maps
import qualified Kernel.External.Notification.FCM.Types as FCM
import Kernel.Prelude hiding (find, forM_, map, whenJust)
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import qualified Kernel.Storage.Clickhouse.Config as CH
import qualified Kernel.Storage.Esqueleto as Esq
import Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Common hiding (getCurrentTime)
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.DriverScore as DS
import qualified Lib.DriverScore.Types as DST
import Lib.Finance (AccountRole (..), FinanceCtx (supplierId), InvoiceConfig (..), InvoiceLineItem (..), ItemType (..), LineItemDescription (..), invoice, transfer, transferPending, transfer_, withMasterReads, withOwnerLock)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import Lib.Finance.Domain.Types.LedgerEntry (LedgerEntryMetadata (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Lib.Finance.Invoice.Email (currencySymbol)
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.Invoice as QFInvoice
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import Lib.Scheduler.Environment (JobCreator, JobCreatorEnv)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn, createJobInOrThrow)
import Lib.Scheduler.Types (SchedulerType)
import Lib.SessionizerMetrics.Types.Event (EventStreamFlow)
import Lib.Types.SpecialLocation hiding (Merchant, MerchantOperatingCity)
import qualified Lib.Types.SpecialLocation as SL
import qualified SharedLogic.ActiveDriversList as ADL
import SharedLogic.Allocator
import SharedLogic.CallBAPInternal (AppBackendBapInternal)
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified SharedLogic.CancellationDues as SCD
import SharedLogic.DriverFee (calcNumRides, calculatePlatformFeeAttr)
import qualified SharedLogic.DriverFyEarnings as SDFE
import SharedLogic.DriverOnboarding
import qualified SharedLogic.DriverSupplyCounter as DSC
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.FareCalculator
import qualified SharedLogic.FareCalculator as FC
import SharedLogic.FarePolicy
import qualified SharedLogic.Finance.B2CQRCode as B2CQRCode
import SharedLogic.Finance.GstBreakdown
import SharedLogic.Finance.OfferPayout (createOfferPayoutRequest, hasOfferPayoutRequest)
import SharedLogic.Finance.PostActions (PostActionsEnv, runFinance)
import SharedLogic.Finance.Prepaid
import SharedLogic.Finance.RideInvoice (markBookingInvoicesStatus)
import qualified SharedLogic.Finance.TdsRate as STds
import SharedLogic.Finance.Wallet
import SharedLogic.Finance.WalletAccount (isDriverWalletSubscriptionCity, isFleetWalletSubscriptionCity)
import qualified SharedLogic.MetricsLabels as SML
import SharedLogic.Payment (roundToTwoDecimalPlaces)
import SharedLogic.Ride (makeSubscriptionRunningBalanceLockKey, multipleRouteKey, searchRequestKey, updateOnRideStatusWithAdvancedRideCheck)
import qualified SharedLogic.RideEvents.Publisher as RideEventsPublisher
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.Toll ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import qualified Storage.CachedQueries.PlanExtra as CQP
import qualified Storage.CachedQueries.SubscriptionConfig as CQSC
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.CachedQueries.VendorSplitDetails as CQVSD
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.CancellationCharges as QCC
import qualified Storage.Queries.DriverFee as QDF
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverPanCard as QPanCard
import Storage.Queries.DriverPlan (findByDriverIdWithServiceName)
import qualified Storage.Queries.DriverPlan as QDPlan
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.FareParameters as QFare
import Storage.Queries.FleetDriverAssociationExtra as QFDAE
import Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RiderDetails as QRD
import qualified Storage.Queries.RiderDetails as QRiderDetails
import qualified Storage.Queries.SubscriptionPurchaseExtra as QSPE
import qualified Storage.Queries.VendorFee as QVF
import Toll.SharedLogic.TollsDetector
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Maps as Maps
import qualified Tools.Metrics as Metrics
import Tools.Notifications
import qualified Tools.PaymentNudge as PaymentNudge
import Tools.Utils

endRideTransaction ::
  ( CacheFlow m r,
    Metrics.HasBPPMetrics m r,
    EsqDBFlow m r,
    EncFlow m r,
    Finance.HasActorInfo m r,
    Esq.EsqDBReplicaFlow m r,
    HasField "maxShards" r Int,
    EventStreamFlow m r,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    LT.HasLocationService m r,
    HasShortDurationRetryCfg r c,
    ClickhouseFlow m r,
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasField "kafkaClickhouseCfg" r CH.ClickhouseCfg,
    HasField "kafkaClickhouseEnv" r CH.ClickhouseEnv,
    HasField "blackListedJobs" r [Text],
    HasField "activeDriversListKeyShards" r Int,
    HasField "enableDriverFeeShardedFanOut" r Bool,
    HasFlowEnv m r '["appBackendBapInternal" ::: AppBackendBapInternal],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "rideEventsPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    HasKafkaProducer r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    CoreMetrics m,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r
  ) =>
  RideEndLevel ->
  Id DP.Driver ->
  SRB.Booking ->
  Ride.Ride ->
  Maybe DFare.FareParameters ->
  Maybe (Id RD.RiderDetails) ->
  DFare.FareParameters ->
  TransporterConfig ->
  HighPrecMoney ->
  -- | The driver info with the flow status the ride's end gave it.
  m DI.DriverInformation
endRideTransaction rideEndLevel driverId booking ride mbFareParams mbRiderDetailsId newFareParams thresholdConfig fareBeforePaymentCharge = do
  -- Whether what the reply does not need is left to processEndRideFollowUps, which runs after this.
  let followUpsAfterSave = rideEndLevel >= AllChanges
  (merchantLabel, cityLabel) <- SML.getMetricsLabels booking.providerId booking.merchantOperatingCityId
  DSC.recordOnRideChange booking.merchantOperatingCityId False
  let (pickupZone, dropZone) = SML.specialZoneLabels booking.area
  Metrics.incrementRideCompletedCount merchantLabel cityLabel (show booking.vehicleServiceTier) (SML.distanceBucketLabel (SML.distanceBucketEdges thresholdConfig) booking.estimatedDistance) pickupZone dropZone
  let vstLabel = show booking.vehicleServiceTier
      distBucketLabel = SML.distanceBucketLabel (SML.distanceBucketEdges thresholdConfig) booking.estimatedDistance
      chargeableMeters = realToFrac (fromMaybe 0 ride.chargeableDistance) :: Double
      rideFareValue = realToFrac (fromMaybe 0 ride.fare) :: Double
  fork "BPP completed-stage ride-value histograms" $ do
    Metrics.observeRideDistanceMeters merchantLabel cityLabel vstLabel distBucketLabel "completed" chargeableMeters
    when (chargeableMeters > 0) $
      Metrics.observePricePerKm merchantLabel cityLabel vstLabel distBucketLabel "completed" (rideFareValue / (chargeableMeters / 1000))
    whenJust newFareParams.congestionCharge $ \congestionChargeVal ->
      Metrics.observeCongestionCharge merchantLabel cityLabel vstLabel distBucketLabel "completed" (realToFrac congestionChargeVal)
    whenJust ride.distanceToPickup $ \pickupDistanceVal ->
      Metrics.observePickupDistanceMeters merchantLabel cityLabel vstLabel distBucketLabel "completed" (realToFrac pickupDistanceVal)
  updateOnRideStatusWithAdvancedRideCheck ride.driverId (Just ride)
  oldDriverInfo <- QDI.findById (cast ride.driverId) >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  let newFlowStatus = DDriverMode.getDriverFlowStatus oldDriverInfo.mode oldDriverInfo.active
  DDriverMode.updateDriverModeAndFlowStatus driverId thresholdConfig oldDriverInfo.active Nothing newFlowStatus oldDriverInfo (Just False) Nothing
  let driverInfo = oldDriverInfo {DI.driverFlowStatus = Just newFlowStatus}
  unless followUpsAfterSave $
    whenJust mbRiderDetailsId $ \riderDetailsId -> do
      QRiderDetails.updateCompletedRidesCount riderDetailsId.getId
  whenJust mbFareParams QFare.create
  merchant <- CQM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  mbFinanceFleetOwnerId <- QFDAE.resolveFinanceFleetOwner ride.driverId ride.fleetOwnerId
  let settlementOwnerId = maybe ride.driverId.getId (.getId) mbFinanceFleetOwnerId
  when (fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled) $
    markPrepaidSettlementPending settlementOwnerId ride.id.getId
  QRB.updateStatus booking.id SRB.COMPLETED
  QRide.updateAll ride.id ride
  unless followUpsAfterSave $ do
    let safetyPlusCharges = find (\ac -> ac.chargeCategory == DAC.SAFETY_PLUS_CHARGES) (fromMaybe newFareParams mbFareParams).conditionalCharges
    -- driverRideCount is incremented here for stats persistence; RC-stats-reminders and
    -- fleet/operator-dashboard side-effects now run in kafka-consumers RIDE_EVENTS_CONSUMER.
    void $ QDriverStats.incrementTotalRidesAndTotalDistAndIdleTime (cast ride.driverId) (fromMaybe 0 ride.chargeableDistance) Nothing
    whenJust safetyPlusCharges $ \safetyPlus -> QDriverStats.incSafetyPlusRiderCountAndEarnings (cast ride.driverId) safetyPlus.charge
    clearEndedRideCaches booking
  -- Keyed by the driver, so it stays here: a late clear would wipe the next ride's toll state.
  clearTollStartGateBatchCache ride.driverId.getId
  mbRiderDetails <- join <$> QRD.findById `mapM` mbRiderDetailsId
  let currency = booking.currency
  let customerCancellationDues = fromMaybe 0.0 newFareParams.customerCancellationDues
  logInfo $ "customerCancellationDues: newFareParams.customerCancellationDues: " <> show customerCancellationDues <> " ride.id: " <> show ride.id.getId <> " thresholdConfig.canAddCancellationFee: " <> show thresholdConfig.canAddCancellationFee
  let cancellationDues = fromMaybe 0.0 booking.fareParams.customerCancellationDues
  logInfo $ "cancellationDues: booking cancellationDues: " <> show cancellationDues <> " ride.id: " <> show ride.id.getId <> " thresholdConfig.canAddCancellationFee: " <> show thresholdConfig.canAddCancellationFee
  when (thresholdConfig.canAddCancellationFee && cancellationDues > 0.0) $ do
    case mbRiderDetails of
      Just riderDetails -> do
        id <- generateGUID
        let cancellationCharges =
              DCC.CancellationCharges
                { driverId = cast driverId,
                  rideId = Just ride.id,
                  cancellationCharges = cancellationDues,
                  ..
                }
        QRD.updateCancellationDuesPaid cancellationDues riderDetails.id.getId
        QRD.updateNoOfTimesCanellationDuesPaid riderDetails.id.getId
        QCC.create cancellationCharges
        -- Settle only the dues that actually rode on this fare (oldest rows first) and
        -- decrement the balance by that amount — dues accrued after the fare was quoted
        -- stay PENDING and attach to the next ride instead of being wiped.
        settledRideIds <- SCD.settleCancellationDuesUpTo riderDetails.id cancellationDues
        let bppRideIds = (.getId) <$> settledRideIds
        unless (null bppRideIds) $ do
          appBackendBapInternal <- asks (.appBackendBapInternal)
          fork "updateCancellationFeeStatusOnBAP" $ do
            void $
              CallBAPInternal.updateCancellationFeeStatus
                appBackendBapInternal.apiKey
                appBackendBapInternal.url
                (CallBAPInternal.UpdateCancellationFeeStatusReq {bppRideIds = bppRideIds})
      _ -> logWarning $ "Unable to update customer cancellation dues as RiderDetailsId is NULL with rideId " <> ride.id.getId

  -- A wallet-subscription city runs the end-ride finance (fee accrual, wallet postings incl. GST) as a
  -- retried job, so a crash after the ride is COMPLETED can't lose it. Every other city keeps the fork.
  walletSubscriptionCity <- isDriverWalletSubscriptionCity thresholdConfig
  unless followUpsAfterSave $
    if walletSubscriptionCity
      then
        createJobIn @_ @'ProcessEndRideFinance (Just booking.providerId) (Just booking.merchantOperatingCityId) 0 $
          ProcessEndRideFinanceJobData {rideId = ride.id, bookingId = booking.id}
      else fork "processEndRideFinance" $ processEndRideFinance merchant ride booking newFareParams driverId driverInfo thresholdConfig
  -- The daily wallet integrity check (pool balance drift): a wallet-subscription city schedules it after
  -- the nightly fee run, any other city with the wallet on from here.
  when (thresholdConfig.driverWalletConfig.enableDriverWallet && not walletSubscriptionCity) $ do
    firstToday <- Redis.setNxExpire ("WalletIntegrityDaily:" <> booking.merchantOperatingCityId.getId) (24 * 3600) True
    when firstToday $ do
      now <- getCurrentTime
      createJobIn @_ @'WalletIntegrityCheck (Just booking.providerId) (Just booking.merchantOperatingCityId) 3600 $
        WalletIntegrityCheckJobData {merchantId = booking.providerId, merchantOperatingCityId = booking.merchantOperatingCityId, startTime = addUTCTime (-24 * 3600) now, endTime = now}

  -- Driver operating-city migration on relocation is handled by kafka-consumers'
  -- RIDE_EVENTS_CONSUMER (Processor.RideEvents.Handlers.handleDriverCityMigration), off the
  -- RideEndedEvent published below (from AllChanges on: by processEndRideFollowUps) -- not here. See that
  -- module for the full design.

  unless followUpsAfterSave $ do
    -- Best-effort publish; failures here never affect ride completion. For what the consumer does with
    -- the event see processEndRideFollowUps.
    void $ RideEventsPublisher.publishRideEnded booking ride mbRiderDetailsId (isValidRide ride) fareBeforePaymentCharge
    DS.driverScoreEventHandler booking.merchantOperatingCityId DST.OnRideCompletion {merchantId = booking.providerId, driverId = cast driverId, ride = ride, fareParameter = Just newFareParams, ..}
  pure driverInfo

-- | Keyed by the ended ride's search transaction and quote: nothing reads them once the ride is completed.
clearEndedRideCaches :: (CacheFlow m r, EsqDBFlow m r, Esq.EsqDBReplicaFlow m r) => SRB.Booking -> m ()
clearEndedRideCaches booking = do
  Hedis.del $ multipleRouteKey booking.transactionId
  Hedis.del $ searchRequestKey booking.transactionId
  clearCachedFarePolicyByEstOrQuoteId booking.quoteId

-- | The safety net of 'processEndRideFollowUps': created before the ride is saved and due after the server is
--   normally done, so a restart at any point after the save can't lose the work. False if it could not be stored.
createEndRideFollowUpsJob ::
  (JobCreator r m, Finance.HasActorInfo m r) =>
  SRB.Booking ->
  Ride.Ride ->
  DFare.FareParameters ->
  HighPrecMoney ->
  m Bool
createEndRideFollowUpsJob booking ride newFareParams fareBeforePaymentCharge = do
  requestActor <- asks (.actorInfo)
  created <-
    withTryCatch "createEndRideFollowUpsJob" $
      createJobInOrThrow @_ @'ProcessEndRideFollowUps (Just booking.providerId) (Just booking.merchantOperatingCityId) 30 $
        ProcessEndRideFollowUpsJobData
          { rideId = ride.id,
            bookingId = booking.id,
            riderDetailsId = booking.riderId,
            fareBeforePaymentCharge,
            endedFareParams = Just newFareParams,
            endedAt = ride.tripEndTime,
            endedBy = Just requestActor,
            coversAllSteps = Just True
          }
  pure $ isRight created

-- | Stops the server and the job from running 'processEndRideFollowUps' for one ride at the same time. The
--   server takes it before the ride is saved, so the job can't start while the save is still writing.
--   It expires, so the job gets it after a crash.
lockEndRideFollowUps :: (Redis.HedisFlow m r, MonadFlow m) => Id Ride.Ride -> m KeyClaim
lockEndRideFollowUps rideId = claimKey (endRideFollowUpsLockKey rideId) 120

unlockEndRideFollowUps :: (Redis.HedisFlow m r, MonadFlow m) => Id Ride.Ride -> m ()
unlockEndRideFollowUps rideId =
  void . withTryCatch "unlockEndRideFollowUps" $ Redis.del (endRideFollowUpsLockKey rideId)

data KeyClaim
  = Claimed
  | HeldByOther
  | -- | Redis did not answer, so the key may or may not be ours.
    ClaimUnknown
  deriving (Eq, Show)

-- | Takes a key that only one caller can have. 'Redis.setNxExpire' says False both for a key that is taken and
--   for a reply that got lost, so after a False the key is read back: it holds the id of the attempt that got it.
claimKey :: (Redis.HedisFlow m r, MonadFlow m) => Text -> Redis.ExpirationTime -> m KeyClaim
claimKey key expiresIn = do
  attemptId :: Text <- generateGUID
  answer <- withTryCatch "claimKey:set" $ Redis.setNxExpire key expiresIn attemptId
  case answer of
    Right True -> pure Claimed
    _ -> do
      holder <- withTryCatch "claimKey:readBack" $ Redis.withMasterRedis $ Redis.get key
      pure $ case holder of
        Right (Just holderId) | holderId == attemptId -> Claimed
        Right (Just _) -> HeldByOther
        _ -> ClaimUnknown

-- | Whether the stored ride was completed by the ride end with this trip end time, and not by another attempt.
--   Compared to the millisecond, because the DB keeps fewer digits than the job data.
isSameRideEnd :: Maybe UTCTime -> Ride.Ride -> Bool
isSameRideEnd endedAt savedRide = case (endedAt, savedRide.tripEndTime) of
  (Just endTime, Just savedEndTime) -> abs (diffUTCTime endTime savedEndTime) < 0.001
  _ -> False

endRideFollowUpsLockKey :: Id Ride.Ride -> Text
endRideFollowUpsLockKey rideId = "EndRideFollowUps:Lock:" <> rideId.getId

-- | The end-ride work the reply does not wait for. The server runs it right after the ride is saved, and the
--   ProcessEndRideFollowUps job runs it again later to finish what is missing, so every step is guarded:
--
--   * A count is claimed before it is made: after a crash in between it is lost, but it is never made twice.
--   * The ride event and the BAP message are marked done after they succeeded, so they can be sent twice and
--     are never lost. Both receivers handle a repeat: the event consumer claims each of its handlers once per
--     ride, and the BAP acknowledges a ride it has completed already.
--   * The driver score adds the ride's earnings to the driver's totals, so it is claimed like a count.
--
--   Keep the counts before the event and the score, which read them. The BAP message runs beside them. Throws
--   when a step is still to be done, after trying the others, so that the job is retried.
processEndRideFollowUps ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    Finance.HasActorInfo m r,
    Esq.EsqDBReplicaFlow m r,
    HasField "maxShards" r Int,
    EventStreamFlow m r,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    LT.HasLocationService m r,
    HasShortDurationRetryCfg r c,
    ClickhouseFlow m r,
    HasField "blackListedJobs" r [Text],
    HasField "activeDriversListKeyShards" r Int,
    HasField "enableDriverFeeShardedFanOut" r Bool,
    HasField "rideEventsPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    HasKafkaProducer r,
    PostActionsEnv r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    CoreMetrics m
  ) =>
  -- | Whether the pair counter, the BAP message and the finance are to be done here too.
  Bool ->
  -- | Tells the BAP that the ride is completed.
  m () ->
  SRB.Booking ->
  Ride.Ride ->
  Maybe (Id RD.RiderDetails) ->
  HighPrecMoney ->
  DFare.FareParameters ->
  DI.DriverInformation ->
  TransporterConfig ->
  m ()
processEndRideFollowUps coversAllSteps notifyCompleteToBAP booking ride mbRiderDetailsId fareBeforePaymentCharge newFareParams driverInfo thresholdConfig = do
  mbNotifyFork <-
    if coversAllSteps
      then Just <$> awaitableFork "endRideFollowUps->notifyCompleteToBAP" (untilDone "notifyBAP" notifyUnlessCompletedOnBAP)
      else pure Nothing
  countsResult <- withTryCatch "endRideFollowUps:countsAndEvent" countsAndEvent
  financeResult <- withTryCatch "endRideFollowUps:finance" $ when coversAllSteps finance
  mbNotifyResult <- mapM (L.await Nothing) mbNotifyFork
  let failedSteps =
        ["counts and event" | isLeft countsResult]
          <> ["finance" | isLeft financeResult]
          <> ["BAP message" | maybe False isLeft mbNotifyResult]
  unless (null failedSteps) $
    throwError . InternalError $ "End-ride follow-ups not finished for ride " <> ride.id.getId <> ": " <> T.intercalate ", " failedSteps
  where
    countsAndEvent = do
      -- Safe to repeat. The response is built without the cached fare policy.
      clearEndedRideCaches booking
      when coversAllSteps $
        countOnce "pairRideCount" $ QRide.incrementDriverRiderRideCountForDay ride.driverId mbRiderDetailsId
      whenJust mbRiderDetailsId $ \riderDetailsId ->
        countOnce "riderRideCount" $ QRiderDetails.updateCompletedRidesCount riderDetailsId.getId
      -- driverRideCount is incremented here for stats persistence; RC-stats-reminders and
      -- fleet/operator-dashboard side-effects now run in kafka-consumers RIDE_EVENTS_CONSUMER.
      countOnce "driverTotals" $
        void $ QDriverStats.incrementTotalRidesAndTotalDistAndIdleTime (cast ride.driverId) (fromMaybe 0 ride.chargeableDistance) ride.tripEndTime
      whenJust (find (\ac -> ac.chargeCategory == DAC.SAFETY_PLUS_CHARGES) newFareParams.conditionalCharges) $ \safetyPlus ->
        countOnce "safetyPlus" $ QDriverStats.incSafetyPlusRiderCountAndEarnings (cast ride.driverId) safetyPlus.charge
      -- Publish RideEndedEvent to the configured sinks (Redis Stream and/or Kafka topic). kafka-consumers
      -- RIDE_EVENTS_CONSUMER fans this out to: analytics Kafka events, ride-interpolation,
      -- namma tags, fleet/operator stats, GPS-toll-behavior, RC stats reminders, ride-end
      -- notifications, and leaderboard updates.
      -- Referral FCM and driver-to-driver referral reward moved to kafka-consumers
      -- RIDE_EVENTS_CONSUMER (handleReferral). See SharedLogic.RideEvents.Handlers.
      eventResult <-
        withTryCatch "endRideFollowUps:rideEndedEvent" . untilDone "rideEndedEvent" $ do
          published <- RideEventsPublisher.publishRideEnded booking ride mbRiderDetailsId (isValidRide ride) fareBeforePaymentCharge
          unless published . throwError . InternalError $ "The ride-ended event of ride " <> ride.id.getId <> " was not published"
      countOnce "driverScore" $
        DS.driverScoreEventHandler booking.merchantOperatingCityId DST.OnRideCompletion {merchantId = booking.providerId, driverId = ride.driverId, ride = ride, fareParameter = Just newFareParams, ..}
      either throwM pure eventResult

    -- A wallet-subscription city runs the finance as its own retried job, whose steps are idempotent per ride,
    -- so creating that job twice is harmless. In any other city the finance is not safe to repeat: it is
    -- claimed first, and a run that did not finish is only reported.
    finance = do
      financeDone <- isMarked "financeDone"
      unless financeDone $ do
        startedBefore <- isMarked "financeStarted"
        walletSubscriptionCity <- isDriverWalletSubscriptionCity thresholdConfig
        if
            | startedBefore -> reportUnfinishedFinance
            | walletSubscriptionCity -> do
              createJobInOrThrow @_ @'ProcessEndRideFinance (Just booking.providerId) (Just booking.merchantOperatingCityId) 0 $
                ProcessEndRideFinanceJobData {rideId = ride.id, bookingId = booking.id}
              mark "financeDone"
            | otherwise -> do
              merchant <- CQM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
              claimed <- claim "financeStarted"
              if claimed
                then do
                  result <- withTryCatch "processEndRideFinance" $ processEndRideFinance merchant ride booking newFareParams (cast ride.driverId) driverInfo thresholdConfig
                  either (const reportUnfinishedFinance) (const $ mark "financeDone") result
                else reportUnfinishedFinance
    reportUnfinishedFinance = logError $ "End-ride finance of ride " <> ride.id.getId <> " was started but did not finish; it is not repeated, needs a manual check"

    notifyUnlessCompletedOnBAP =
      withTryCatch "notifyCompleteToBAP" notifyCompleteToBAP >>= \case
        Right () -> pure ()
        Left err
          | any (`T.isInfixOf` show err) ["already completed", "already PAID for bookingId"] ->
            logInfo $ "The BAP has completed ride " <> ride.id.getId <> " already"
          | otherwise -> throwM err

    countOnce step action = do
      claimed <- claim step
      when claimed $
        withTryCatch ("endRideFollowUps:" <> step) action >>= \case
          Right () -> pure ()
          Left err -> logError $ "End-ride step " <> step <> " of ride " <> ride.id.getId <> " failed and is not repeated: " <> show err
    untilDone step action = do
      alreadyDone <- isMarked step
      unless alreadyDone $ action >> mark step

    claim step =
      claimKey (stepKey step) stepKeyTtl >>= \case
        Claimed -> pure True
        HeldByOther -> pure False
        ClaimUnknown -> throwError . InternalError $ "Could not claim end-ride step " <> step <> " of ride " <> ride.id.getId
    -- Text, as 'claimKey' stores: a value that does not decode is deleted by 'Redis.get'.
    isMarked step = do
      marker :: Maybe Text <- Redis.withMasterRedis $ Redis.get (stepKey step)
      pure $ isJust marker
    mark step = Redis.setExp (stepKey step) ("done" :: Text) stepKeyTtl
    stepKey step = "EndRideFollowUp:" <> step <> ":" <> ride.id.getId
    stepKeyTtl = 7 * 24 * 3600

processEndRideFinance ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    Finance.HasActorInfo m r,
    Esq.EsqDBReplicaFlow m r,
    HasField "maxShards" r Int,
    EventStreamFlow m r,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    LT.HasLocationService m r,
    HasShortDurationRetryCfg r c,
    PostActionsEnv r,
    HasField "blackListedJobs" r [Text],
    HasField "activeDriversListKeyShards" r Int,
    HasField "enableDriverFeeShardedFanOut" r Bool,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    CoreMetrics m
  ) =>
  Merchant ->
  Ride.Ride ->
  SRB.Booking ->
  DFare.FareParameters ->
  Id DP.Driver ->
  DI.DriverInformation ->
  TransporterConfig ->
  m ()
processEndRideFinance merchant ride booking newFareParams driverId driverInfo thresholdConfig = do
  let walletFinanceEnabled = settlementWalletFinanceEnabled merchant thresholdConfig
      totalFare = fromMaybe 0 ride.fare
      baseFare = FC.netRideFare newFareParams totalFare
      vehicleCategoryScopedPrepaidEnabled = fromMaybe False thresholdConfig.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
      -- When wallet isolation is enabled, scope all prepaid ops to the ride's vehicle category.
      mbVehicleCategory = if vehicleCategoryScopedPrepaidEnabled then Just (Variant.castServiceTierToVehicleCategory booking.vehicleServiceTier) else Nothing

  -- Determine owner type and subscription
  mbFinanceFleetOwnerId <- QFDAE.resolveFinanceFleetOwner ride.driverId ride.fleetOwnerId
  mbPerson <- case mbFinanceFleetOwnerId of
    Just _ -> pure Nothing
    Nothing -> Just <$> (QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId))
  (ownerType, ownerId) <- case mbFinanceFleetOwnerId of
    Just fleetOwnerId -> pure (DSP.FLEET_OWNER, fleetOwnerId.getId)
    Nothing -> do
      person <- fromMaybeM (PersonNotFound driverId.getId) mbPerson
      if DCommon.checkFleetOwnerRole person.role
        then pure (DSP.FLEET_OWNER, person.id.getId)
        else pure (DSP.DRIVER, person.id.getId)

  allActivePrepaidPurchases <- QSPE.findAllActiveByOwnerAndServiceName ownerId ownerType PREPAID_SUBSCRIPTION mbVehicleCategory
  nowForPrepaidExpiry <- getCurrentTime
  let expiredPrepaidPurchases = filter (\p -> maybe False (<= nowForPrepaidExpiry) p.expiryDate) allActivePrepaidPurchases
      liveServiceName = if not (null allActivePrepaidPurchases) then PREPAID_SUBSCRIPTION else YATRI_SUBSCRIPTION
      routeKey = "EndRideFinanceRoute:" <> ride.id.getId
  -- A retried job keeps the first run's route: that run's prepaid debit can exhaust the last purchase,
  -- and a retry routed by the live purchases would then accrue a subscription fee for a prepaid ride.
  _ <- Redis.setNxExpire routeKey (3 * 24 * 3600) liveServiceName
  serviceName <- fromMaybe liveServiceName <$> Redis.withMasterRedis (Redis.get routeKey)

  let rideTax = fromMaybe 0 newFareParams.govtCharges
      isVat = fromMaybe False newFareParams.isVatTaxType
  rideTaxOnFee <-
    if rideTax == 0 || isVat || walletFinanceEnabled
      then pure 0
      else do
        let forceOnline = fromMaybe False thresholdConfig.driverWalletConfig.forceOnlineLedger
        mbPaymentMethod <- forM booking.paymentMethodId $ \paymentMethodId ->
          CQMPM.findByIdAndMerchantOpCityId paymentMethodId booking.merchantOperatingCityId
            >>= fromMaybeM (MerchantPaymentMethodNotFound paymentMethodId.getId)
        let paidOnline = forceOnline || maybe False (isOnlinePaymentInstrument . (.paymentInstrument)) mbPaymentMethod
        pure (if paidOnline then 0 else rideTax)

  -- 1. Subscription Flow — route by serviceName.
  case serviceName of
    PREPAID_SUBSCRIPTION -> processEndRidePrepaidSubscription mbFinanceFleetOwnerId baseFare mbVehicleCategory expiredPrepaidPurchases
    _ | thresholdConfig.subscription -> do
      -- createDriverFee adds this ride onto the day's ongoing fee; the marker keeps a retried
      -- end-ride finance job from adding it twice. createDriverFee sets it right after the fee write, so a
      -- failure in the steps after it can't re-add the ride. Check, accrual and marker run under a per-driver
      -- lock, so two runs of the job can't both see "not accrued" and two rides can't both add onto the same
      -- fee. The fee is a driver_fee row, not a ledger posting, so the kernel's once-per-reference posting
      -- can't guard it.
      let accrualKey = "DriverFeeAccrued:" <> ride.id.getId
      Redis.withWaitAndLockRedis ("DriverFeeAccrualLock:" <> driverId.getId) 10 1000 $ do
        -- Read from the master: the previous run's marker may not be on a replica yet.
        alreadyAccrued <- fromMaybe False <$> Redis.withMasterRedis (Redis.get accrualKey)
        unless alreadyAccrued $
          createDriverFee booking.providerId booking.merchantOperatingCityId driverId ride.fare ride.currency newFareParams rideTaxOnFee driverInfo booking serviceName mbFinanceFleetOwnerId (Redis.setExp accrualKey True (3 * 24 * 3600))
    _ -> pure ()

  -- 2. Wallet Flow
  when walletFinanceEnabled $ do
    createDriverWalletTransaction ride booking newFareParams driverInfo thresholdConfig mbPerson mbFinanceFleetOwnerId
  where
    finalizeDeferredExpiry expiredPurchases ownerId ownerType mbVC = do
      clearPrepaidSettlementPending ownerId ride.id.getId
      unless (null expiredPurchases) $ do
        logInfo $ "Finalizing deferred subscription expiry after end-ride debit for: " <> show ((.getId) . (.id) <$> expiredPurchases)
        anyExpired <- handleSubscriptionExpiries expiredPurchases
        when anyExpired $ do
          mbActivated <- activateNextQueuedPurchaseExpiry ownerId ownerType mbVC
          whenJust mbActivated $ \(nextPurchaseId, expiry) -> do
            now <- getCurrentTime
            createJobIn @_ @'ExpireSubscriptionPurchase
              (Just booking.providerId)
              (Just booking.merchantOperatingCityId)
              (diffUTCTime expiry now)
              $ ExpireSubscriptionPurchaseJobData
                { subscriptionPurchaseId = nextPurchaseId
                }

    processEndRidePrepaidSubscription mbFinanceFleetOwnerId fare mbVC expiredPurchases = do
      case mbFinanceFleetOwnerId of
        Just fleetOwnerId -> do
          Redis.withWaitAndLockRedisWithTimeout (makeSubscriptionRunningBalanceLockKey fleetOwnerId.getId) 10 10 50000 $ do
            revenueAmount <- getPrepaidRevenueAmount mbFinanceFleetOwnerId fare mbVC
            mbMetadata <- mkRideDebitAllocationMetadata counterpartyFleetOwner fleetOwnerId.getId DSP.FLEET_OWNER fare mbVC
            _ <-
              debitPrepaidBalance
                counterpartyFleetOwner
                fleetOwnerId.getId
                fare
                revenueAmount
                ride.currency
                booking.providerId.getId
                booking.merchantOperatingCityId.getId
                booking.id.getId
                mbMetadata
                mbVC
                >>= fromEitherM (\err -> InternalError ("Failed to debit prepaid balance: " <> show err))
            (contributingPurchaseIds, anyExhausted) <- checkAndMarkExhaustedSubscriptions counterpartyFleetOwner fleetOwnerId.getId DSP.FLEET_OWNER mbVC
            unless (null contributingPurchaseIds) $
              QRide.updateSubscriptionPurchaseIds (Just contributingPurchaseIds) ride.id
            when anyExhausted $ do
              mbActivated <- activateNextQueuedPurchaseExpiry fleetOwnerId.getId DSP.FLEET_OWNER mbVC
              whenJust mbActivated $ \(nextPurchaseId, expiry) -> do
                now <- getCurrentTime
                let delay = diffUTCTime expiry now
                createJobIn @_ @'ExpireSubscriptionPurchase
                  (Just booking.providerId)
                  (Just booking.merchantOperatingCityId)
                  delay
                  $ ExpireSubscriptionPurchaseJobData
                    { subscriptionPurchaseId = nextPurchaseId
                    }
            finalizeDeferredExpiry expiredPurchases fleetOwnerId.getId DSP.FLEET_OWNER mbVC
        Nothing -> do
          Redis.withWaitAndLockRedisWithTimeout (makeSubscriptionRunningBalanceLockKey ride.driverId.getId) 10 10 50000 $ do
            revenueAmount <- getPrepaidRevenueAmount mbFinanceFleetOwnerId fare mbVC
            mbMetadata <- mkRideDebitAllocationMetadata counterpartyDriver ride.driverId.getId DSP.DRIVER fare mbVC
            newBalance <-
              debitPrepaidBalance
                counterpartyDriver
                ride.driverId.getId
                fare
                revenueAmount
                ride.currency
                booking.providerId.getId
                booking.merchantOperatingCityId.getId
                booking.id.getId
                mbMetadata
                mbVC
                >>= fromEitherM (\err -> InternalError ("Failed to debit prepaid balance: " <> show err))
            driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
            content <- buildMerchantPNContentWithFallback driver.merchantOperatingCityId driver.language DriverPush_Prepaid_BalanceUpdated [("balance", show newBalance)] ("Subscription balance updated!", "Thank you for taking the ride. Your updated subscription balance is " <> currencySymbol ride.currency <> show newBalance)
            sendNotificationToDriver driver.merchantOperatingCityId FCM.SHOW Nothing FCM.PREPAID_BALANCE_UPDATE content driver driver.deviceToken
            (contributingPurchaseIds, anyExhausted) <- checkAndMarkExhaustedSubscriptions counterpartyDriver ride.driverId.getId DSP.DRIVER mbVC
            unless (null contributingPurchaseIds) $
              QRide.updateSubscriptionPurchaseIds (Just contributingPurchaseIds) ride.id
            when anyExhausted $ do
              mbActivated <- activateNextQueuedPurchaseExpiry ride.driverId.getId DSP.DRIVER mbVC
              whenJust mbActivated $ \(nextPurchaseId, expiry) -> do
                now' <- getCurrentTime
                let delay = diffUTCTime expiry now'
                createJobIn @_ @'ExpireSubscriptionPurchase
                  (Just booking.providerId)
                  (Just booking.merchantOperatingCityId)
                  delay
                  $ ExpireSubscriptionPurchaseJobData
                    { subscriptionPurchaseId = nextPurchaseId
                    }
            let subscriptionConfig = thresholdConfig.subscriptionConfig
            let prepaidSubscriptionThreshold = subscriptionConfig.prepaidSubscriptionThreshold
            when (newBalance < fromMaybe 0 prepaidSubscriptionThreshold) $ do
              logInfo $ "Prepaid subscription balance is less than threshold for driver: " <> show driverId.getId
              lowBalanceContent <- buildMerchantPNContentWithFallback driver.merchantOperatingCityId driver.language DriverPush_Prepaid_LowBalance [] ("Low Balance Alert!", "Your subscription balance is low. Please recharge to get rides")
              sendNotificationToDriver driver.merchantOperatingCityId FCM.SHOW Nothing FCM.DRIVER_UNSUBSCRIBED lowBalanceContent driver driver.deviceToken
            finalizeDeferredExpiry expiredPurchases ride.driverId.getId DSP.DRIVER mbVC

    mkRideDebitAllocationMetadata counterpartyType ownerId ownerType fare mbVC = do
      allActive <- QSPE.findAllActiveByOwnerAndServiceName ownerId ownerType PREPAID_SUBSCRIPTION mbVC
      mbBalance <- getPrepaidBalanceByOwner counterpartyType ownerId mbVC
      let balanceBefore = fromMaybe 0 mbBalance
          sortedActive = DL.sortOn (.purchaseTimestamp) allActive
          allocations = computeFifoSubscriptionAllocations fare balanceBefore sortedActive
      pure $
        if null allocations
          then Nothing
          else
            Just
              LedgerEntryMetadata
                { subscriptionAllocations = Just allocations,
                  reason = Nothing,
                  driverPayable = Nothing,
                  payoutOrderId = Nothing,
                  d2cReferralEarnings = Nothing,
                  d2dReferralEarnings = Nothing,
                  dailyStatsId = Nothing
                }

    getPrepaidRevenueAmount mbFinanceFleetOwnerId fare mbVC = do
      (ownerType', ownerId') <- case mbFinanceFleetOwnerId of
        Just fleetOwnerId -> pure (DSP.FLEET_OWNER, fleetOwnerId.getId)
        Nothing -> do
          person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
          if DCommon.checkFleetOwnerRole person.role
            then pure (DSP.FLEET_OWNER, person.id.getId)
            else pure (DSP.DRIVER, person.id.getId)
      mbPurchase <- latestSubscriptionPurchase <$> QSPE.findAllActiveByOwnerAndServiceName ownerId' ownerType' PREPAID_SUBSCRIPTION mbVC
      let mbSyntheticPlan = Plan.mkSyntheticDriverPlanFromPurchase <$> mbPurchase
      plan <- getPlan mbSyntheticPlan PREPAID_SUBSCRIPTION booking.merchantOperatingCityId Nothing Nothing
      case plan of
        Nothing -> pure 0
        Just plan_ -> do
          let (fee, _cgst, _sgst) = calculatePlatformFeeAttr plan_.registrationAmount plan_
              totalCredit =
                case plan_.planBaseAmount of
                  PERRIDE_BASE amount -> amount
                  DAILY_BASE amount -> amount
                  WEEKLY_BASE amount -> amount
                  MONTHLY_BASE amount -> amount
                  RECHARGE_BASE amount -> amount
          if totalCredit > 0
            then pure $ (fare * fee) / totalCredit
            else pure 0

createDriverWalletTransaction ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    Finance.HasActorInfo m r,
    BeamFlow m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "blackListedJobs" r [Text],
    PostActionsEnv r,
    IJBeamFlow.BeamFlow m r,
    CoreMetrics m
  ) =>
  Ride.Ride ->
  SRB.Booking ->
  DFare.FareParameters ->
  DI.DriverInformation ->
  TransporterConfig ->
  Maybe DP.Person ->
  Maybe (Id DP.Person) ->
  m ()
createDriverWalletTransaction ride booking fareParams driverInfo transporterConfig mbDriver mbFinanceFleetOwnerId = do
  let isVat = fromMaybe False fareParams.isVatTaxType
      taxRegime = if isVat then Tax.VAT else Tax.GST
      totalFare = fromMaybe 0 ride.fare
      taxAmount = fromMaybe 0 fareParams.govtCharges
      tollAmount = fromMaybe 0 fareParams.tollCharges
      tollVatAmount = fromMaybe 0 fareParams.tollFareTax
      edcParkingCollected = SL.edcCollectsParking fareParams.fareSettlementType
      parkingAmount = if edcParkingCollected then 0 else fromMaybe 0 fareParams.parkingCharge
      parkingVatAmount = if edcParkingCollected then 0 else fromMaybe 0 fareParams.parkingChargeTax
      airportFeeAmount = if edcParkingCollected then 0 else fromMaybe 0 fareParams.airportEntryFee
      airportFeeTaxAmount = if edcParkingCollected then 0 else fromMaybe 0 fareParams.airportEntryFeeTax
      carriedDuesTaxAmount = fromMaybe 0 fareParams.cancellationDuesTax
      carriedDuesBaseAmount = max 0 (fromMaybe 0 fareParams.customerCancellationDues - carriedDuesTaxAmount)
      commissionTaxPct = (.tax) <$> (booking.taxRates >>= (.driverDeductible.commission))
      commissionAmount = fromMaybe 0 ride.commission
      (commissionBaseAmount, commissionVatAmount) = splitGrossByTaxPct commissionTaxPct commissionAmount
      cancellationCommissionAmount = fromMaybe 0 ride.cancellationDuesCommission
      cancellationCommissionVat = Tax.taxTotal ride.cancellationDuesCommissionTaxBreakup
      cancellationCommissionBase = cancellationCommissionAmount - cancellationCommissionVat
      rawBaseFare = totalFare - taxAmount - tollAmount - tollVatAmount - parkingAmount - parkingVatAmount - airportFeeAmount - airportFeeTaxAmount - fromMaybe 0 fareParams.customerCancellationDues - fromMaybe 0 fareParams.paymentProcessingFee - fromMaybe 0 fareParams.paymentProcessingFeeTax
      customerDiscountAmount = fromMaybe 0 ride.discountAmount
      tipAmount = fromMaybe 0 ride.tipAmount
      -- A fixed-price discount above the discountable fare pays for the charges it includes, line by line as the
      -- rider side books it; the rest comes off the ride fare and then the ride tax.
      chargesDiscount = maybe (pure (0, 0)) (\includedCharges -> FC.includedChargesDiscount includedCharges fareParams customerDiscountAmount) booking.fixedPriceIncludedCharges
      (tollDiscountAmount, tollVatDiscountAmount) = chargesDiscount.toll
      (parkingDiscountAmount, parkingVatDiscountAmount) = chargesDiscount.parking
      (airportFeeDiscountAmount, airportFeeTaxDiscountAmount) = chargesDiscount.airportEntryFee
      (carriedDuesDiscountAmount, carriedDuesTaxDiscountAmount) = chargesDiscount.cancellationFee
      chargesDiscountAmount = FB.chargesDiscountTotal chargesDiscount
      rideDiscountAmount = customerDiscountAmount - chargesDiscountAmount
      rideFareDiscountAmount = min rideDiscountAmount (max 0 rawBaseFare)
      rideTaxDiscountAmount = min (rideDiscountAmount - rideFareDiscountAmount) taxAmount
      discountSubsidyAmount = rideFareDiscountAmount + rideTaxDiscountAmount + chargesDiscountAmount
      baseFare = rawBaseFare - rideFareDiscountAmount
      -- A fixed-price ride without a method is paid by hand.
      manualOfferRedemption = FC.isManualOfferRedemption booking.fixedPriceIncludedCharges booking.fixedPriceRedemptionMethod customerDiscountAmount

  let driverOrFleetPersonId = fromMaybe ride.driverId mbFinanceFleetOwnerId
      (holdCounterparty, holdOwnerId) = case mbFinanceFleetOwnerId of
        Just fleetOwnerId -> (counterpartyFleetOwner, fleetOwnerId.getId)
        Nothing -> (counterpartyDriver, ride.driverId.getId)
  let requireBapConfirm = fromMaybe False transporterConfig.driverWalletConfig.requireBapSettlementConfirmation
      forceOnline = fromMaybe False transporterConfig.driverWalletConfig.forceOnlineLedger
  -- one payment-method read, outside the wallet lock and only when the BAP check or the online check needs it
  mbPaymentMethod <-
    if requireBapConfirm || not forceOnline
      then forM booking.paymentMethodId $ \paymentMethodId ->
        CQMPM.findByIdAndMerchantOpCityId paymentMethodId booking.merchantOperatingCityId
          >>= fromMaybeM (MerchantPaymentMethodNotFound paymentMethodId.getId)
      else pure Nothing
  let isCollectedByBap = maybe False ((== BAP) . (.collectedBy)) mbPaymentMethod
  isExternalBap <- if requireBapConfirm && isCollectedByBap then not <$> CQVAN.isValueAddNP booking.bapId else pure False
  let shouldSetBapPending = requireBapConfirm && isCollectedByBap && isExternalBap
      initialSettlementStatus = if shouldSetBapPending then Just LE.EXTERNAL_PENDING else Nothing
  withOwnerLock driverOrFleetPersonId.getId $ do
    voidWalletHoldByReference holdCounterparty holdOwnerId booking.id.getId "Ride completed - replaced by actual deductions"

    isOnline <- do
      let resolvedIsOnline = forceOnline || maybe False (isOnlinePaymentInstrument . (.paymentInstrument)) mbPaymentMethod
      -- Persist the computed ledger write mode on the booking for reconciliation
      QRB.updateLedgerWriteMode booking.id (Just resolvedIsOnline)
      pure resolvedIsOnline

    -- The stored rate is authoritative; 'ensureTdsRateFor' materialises it from
    -- the cohort when the column is empty, so the rate charged here and the rate
    -- recorded against the person can never disagree. Legacy merchants (cohort
    -- off) still get the one-time defaultTdsRate backfill.
    (mbFleetInfo, mbTdsRate) <- case mbFinanceFleetOwnerId of
      Just fleetOwnerId -> do
        mbFleetInfo' <- QFOI.findByPrimaryKey (cast fleetOwnerId)
        rate <- STds.ensureTdsRateFor transporterConfig fleetOwnerId True (mbFleetInfo' >>= (.tdsRate))
        pure (mbFleetInfo', rate)
      Nothing -> do
        rate <- STds.ensureTdsRateFor transporterConfig ride.driverId False driverInfo.tdsRate
        pure (Nothing, rate)

    mbPanCard <- QPanCard.findByDriverId driverOrFleetPersonId
    let tdsBaseAmount = max 0 (baseFare + tollAmount - tollDiscountAmount + parkingAmount - parkingDiscountAmount + airportFeeAmount - airportFeeDiscountAmount + carriedDuesBaseAmount - carriedDuesDiscountAmount)
        effectiveTdsRate = computeEffectiveTdsRate mbPanCard mbTdsRate transporterConfig.taxConfig
        fyStartMonth = transporterConfig.analyticsConfig.financialYearStartMonth
    -- Bucket by the ride's own merchant-local date (its end time), never by "now": a retried job that runs
    -- after a quarter or FY boundary must still count the ride in its own period.
    nowForTds <- getCurrentTime
    let rideLocalDate = utctDay (addUTCTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) (fromMaybe nowForTds ride.tripEndTime))
    -- Threshold gating (section 194O) against FY-to-date net take home.
    -- Keyed on driverOrFleetPersonId so a fleet owner's threshold is their own;
    -- this read-decide-write must be serialised per person, hence the dedicated
    -- lock -- the enclosing wallet lock is keyed on driverId and so would not
    -- serialise two drivers of the same fleet.
    mbTdsAmount <-
      -- withWaitAndLockRedis (not withWaitAndLockRedisWithTimeout, which returns ()) because
      -- the gate's decision has to come back out of the lock. 10s expiry, 1ms retry backoff
      -- slept only while the lock is contended.
      Redis.withWaitAndLockRedis (SDFE.makeFyEarningsLockKey driverOrFleetPersonId.getId) 10 1000 $ do
        -- Read from the master, so a retry sees the previous run's TDS stamp.
        mbPersistedFareParams <- join <$> forM ride.fareParametersId (withMasterReads . QFare.findById)
        case mbPersistedFareParams of
          Just fp | isJust fp.tdsProcessedAt -> pure fp.tdsAmount
          _ -> do
            -- A retried job that already added this ride's earnings (but failed before the TDS stamp below)
            -- reuses that run's amount, so the ride is counted in the FY earnings once.
            let earningsAddedKey = "TdsEarningsAdded:" <> ride.id.getId
            mbAddedAmount <- Redis.withMasterRedis (Redis.get earningsAddedKey)
            mbAmount <- case mbAddedAmount of
              Just addedAmount -> pure $ if addedAmount > 0 then Just addedAmount else Nothing
              Nothing -> do
                fyToDate <- SDFE.getFyToDateNetEarnings driverOrFleetPersonId (financialYearOf fyStartMonth rideLocalDate)
                let gated = do
                      rate <- effectiveTdsRate
                      let rawAmount = tdsBaseAmount * realToFrac rate -- tdsRate is already decimal (0.01 = 1%)
                          gatedAmount = applyThresholdBenefit transporterConfig.taxConfig (Just fyToDate) mbPanCard tdsBaseAmount rawAmount
                      if gatedAmount > 0 then Just gatedAmount else Nothing
                -- Net take home = TDS base - TDS. Written after the gate, since the
                -- deduction is not known until it runs.
                SDFE.addQuarterNetEarnings driverOrFleetPersonId fyStartMonth rideLocalDate (tdsBaseAmount - fromMaybe 0 gated) (fromMaybe 0 gated)
                Redis.setExp earningsAddedKey (fromMaybe 0 gated) (3 * 24 * 3600)
                pure gated
            processedAt <- getCurrentTime
            whenJust ride.fareParametersId $ QFare.updateTdsDeduction mbAmount effectiveTdsRate processedAt
            pure mbAmount

    rideGstBreakdown <-
      computeGstBreakdownForRideOwner
        transporterConfig.taxConfig.rideGst
        booking.fromLocation
        ride
        mbFleetInfo
        (Just driverInfo)
        (taxAmount + tollVatAmount + parkingVatAmount + airportFeeTaxAmount + carriedDuesTaxAmount + fromMaybe 0 fareParams.paymentProcessingFeeTax)
    ctx <- buildFinanceCtx booking ride mbDriver mbPanCard (Just driverInfo) transporterConfig isOnline initialSettlementStatus
    let mbPaymentBearer = (readMaybe . T.unpack =<< ride.paymentChargeBearer) <|> (booking.paymentChargeDetails <&> (.bearer))
        paymentChargeGross = fromMaybe 0 ride.paymentCharge
        (paymentChargeAmt, paymentChargeVatAmt) = splitGrossByTaxPct ((.tax) <$> (booking.paymentChargeDetails >>= (.chargeTax))) paymentChargeGross
        customerBearsPayment = mbPaymentBearer == Just PAYMENT_CUSTOMER
        paymentChargeTaxRef = walletReferencePGPaymentChargesTax taxRegime
    let rideLineItems =
          let -- Tagged Fare/Tax pair: groupId pairs the two lines so the renderer
              -- collapses them into one main-table row.
              mkPair gId ty isExt desc descType amt =
                if amt > 0
                  then
                    Just
                      InvoiceLineItem
                        { description = desc,
                          descriptionType = Just descType,
                          quantity = 1,
                          unitPrice = amt,
                          lineTotal = amt,
                          isExternalCharge = isExt,
                          groupId = Just gId,
                          itemType = Just ty
                        }
                  else Nothing
              -- Adjustment line (Tip positive / Platform Commission negative).
              -- Renders below "Total" in the right-block ladder; contributes to Net Total.
              mkAdjustment desc descType signedAmt =
                if signedAmt /= 0
                  then
                    Just
                      InvoiceLineItem
                        { description = desc,
                          descriptionType = Just descType,
                          quantity = 1,
                          unitPrice = signedAmt,
                          lineTotal = signedAmt,
                          isExternalCharge = False,
                          groupId = Nothing,
                          itemType = Just Adjustment
                        }
                  else Nothing
              rideAndTollLines =
                [ mkPair "g-ride" Fare False "Ride Fare" BaseFare rawBaseFare,
                  mkPair "g-ride" Tax False "Ride Tax" RideTax taxAmount,
                  mkPair "g-toll" Fare True "Toll Charges" TollCharges tollAmount,
                  mkPair "g-toll" Tax True "Toll Charges Tax" TollChargesTax tollVatAmount,
                  mkPair "g-parking" Fare True "Parking Charges" ParkingCharges parkingAmount,
                  mkPair "g-parking" Tax True "Parking Charges Tax" ParkingChargesTax parkingVatAmount,
                  mkPair "g-airport" Fare True "Airport Entry Fee" AirportEntryFeeCharge airportFeeAmount,
                  mkPair "g-airport" Tax True "Airport Entry Fee Tax" AirportEntryFeeChargeTax airportFeeTaxAmount,
                  mkPair "g-cancel" Fare False "Customer Cancellation Fee" CustomerCancellationFee carriedDuesBaseAmount,
                  mkPair "g-cancel" Tax False "Customer Cancellation Fee Tax" (if isVat then CancellationFeeVat else GstOnCancellationFee) carriedDuesTaxAmount
                ]
              commonLines =
                [ if customerBearsPayment then mkPair "g-payment" Fare False "Payment Charge" PaymentCharge (fromMaybe 0 fareParams.paymentProcessingFee) else Nothing,
                  if customerBearsPayment then mkPair "g-payment" Tax False "Payment Charge VAT" PaymentChargeTax (fromMaybe 0 fareParams.paymentProcessingFeeTax) else Nothing,
                  mkAdjustment "Discount" OfferDiscount (negate discountSubsidyAmount),
                  mkAdjustment "Tip" Tip tipAmount
                ]
           in catMaybes (rideAndTollLines <> commonLines)
        -- GST place of supply = the pickup State.
        mbPlaceOfSupply = gstPlaceOfSupply booking.fromLocation
        -- Per-tax-entry taxable base: each ledger entry hitting GovtIndirect carries
        -- a referenceType matching one of these keys; this map tells Invoice/Service
        -- which fare component's base amount to stamp on that ITT row's taxable_value
        -- (so cgst/sgst/igst/tax_rate are self-consistent per row AND sum to the
        -- invoice's actual breakdown across rows). Zero-amount keys are harmless —
        -- the corresponding tax entry doesn't fire so the map entry is unused.
        rideTaxableBaseByEntryRef =
          M.fromList
            [ (walletReferenceRideTax taxRegime, baseFare),
              (walletReferenceTollChargesTax taxRegime, tollAmount),
              (walletReferenceParkingChargesTax taxRegime, parkingAmount),
              (walletReferenceAirportEntryFeeChargesTax taxRegime, airportFeeAmount),
              (walletReferenceCustomerCancellationTax taxRegime, carriedDuesBaseAmount)
            ]
        rideInvoiceConfig =
          InvoiceConfig
            { invoiceType = BeckInvoice.Ride,
              issuedToType = CUSTOMER,
              issuedToId = maybe "" (.getId) booking.riderId,
              issuedToName = booking.riderName,
              issuedToAddress = booking.fromLocation.address.fullAddress,
              issuedById = ctx.supplierId,
              lineItems = rideLineItems,
              gstBreakdown = rideGstBreakdown,
              taxableBaseByEntryRef = rideTaxableBaseByEntryRef,
              referenceId = Just booking.id.getId,
              isVat = isVat,
              issuedToTaxNo = Nothing,
              issuedByTaxNo = Nothing,
              paymentMode = Just (if isOnline then "ONLINE" else "CASH"),
              periodStart = Nothing,
              periodEnd = Nothing
            }
    let taxRef = walletReferenceRideTax taxRegime
        tdsRef = walletReferenceTDSDeduction
    -- Uniform accounting model — same ledger entries are posted regardless of
    -- payment mode; for cash rides, the ride-earning + Tips entries are
    -- immediately reversed so the net balance lands at 0 (driver got the
    -- money from the rider directly; BPP's books didn't hold it). See the
    -- module-level table at the top of this file for the full matrix.
    -- Retry safety (a retried end-ride finance job): the kernel posts each leg at most once (a leg already in
    -- the ledger is returned, not posted again), so a run that stopped part way is completed and never
    -- doubled; the invoices are created only if missing.
    -- From the master, like the ledger once-checks: a retry must see invoices the previous run created.
    existingRideInvoices <- withMasterReads (QFInvoice.findByReferenceId (Just booking.id.getId))
    let existingRideInvoice = find (\inv -> inv.invoiceType == BeckInvoice.Ride && inv.status `Kernel.Prelude.notElem` [FInvoice.Voided, FInvoice.Cancelled]) existingRideInvoices
    result <- runFinance ctx $ do
      -- Ride-earning components. Online: 2-leg pass-through (BAP cash in via
      -- BuyerExternal, then credited to driver wallet). Cash: single leg
      -- BuyerControl → OwnerControl — dedicated tracking accounts so A/R and
      -- driver wallet stay untouched for cash that flowed rider → driver
      -- directly.
      let passThroughTaxComponents =
            [ (tollVatAmount - tollVatDiscountAmount, walletReferenceTollChargesTax taxRegime),
              (parkingVatAmount - parkingVatDiscountAmount, walletReferenceParkingChargesTax taxRegime),
              (airportFeeTaxAmount - airportFeeTaxDiscountAmount, walletReferenceAirportEntryFeeChargesTax taxRegime)
            ]
          passThroughComponents =
            filter ((> 0) . fst) $
              [ (tollAmount - tollDiscountAmount, walletReferenceTollCharges),
                (parkingAmount - parkingDiscountAmount, walletReferenceParkingCharges),
                (airportFeeAmount - airportFeeDiscountAmount, walletReferenceAirportEntryFeeCharges)
              ]
                <> (if isVat then passThroughTaxComponents else [])
          postEarning (amt, ref) =
            if isOnline
              then do
                if shouldSetBapPending
                  then void $ transferPending BuyerAsset BuyerExternal amt ref
                  else transfer_ BuyerAsset BuyerExternal amt ref
                void $ transfer BuyerExternal OwnerLiability amt ref Nothing
              else void $ transfer BuyerControl OwnerControl amt ref Nothing
      if isVat
        then do
          let rideEarningComponents =
                [ (baseFare, walletReferenceBaseRide),
                  (taxAmount - rideTaxDiscountAmount, taxRef)
                ]
                  <> passThroughComponents
          forM_ rideEarningComponents postEarning
        else do
          let rideEarningComponents =
                (baseFare, walletReferenceBaseRide) : passThroughComponents
          forM_ rideEarningComponents postEarning
          -- GST tax: online → BAP routes customer's GST to govt via BPP (2-leg);
          --          cash   → driver remits cash-collected GST from wallet.
          -- A tax a fixed-price discount paid for reaches the wallet with the subsidy, so the wallet passes it on. On a cash
          -- ride the wallet also remits the collected tax, so both parts go in one leg: a leg is posted once per reference.
          let govtTaxComponents =
                (taxAmount - rideTaxDiscountAmount, rideTaxDiscountAmount, taxRef) :
                filter
                  (\(collectedTax, discountedTax, _) -> collectedTax + discountedTax > 0)
                  [ (tollVatAmount - tollVatDiscountAmount, tollVatDiscountAmount, walletReferenceTollChargesTax taxRegime),
                    (parkingVatAmount - parkingVatDiscountAmount, parkingVatDiscountAmount, walletReferenceParkingChargesTax taxRegime),
                    (airportFeeTaxAmount - airportFeeTaxDiscountAmount, airportFeeTaxDiscountAmount, walletReferenceAirportEntryFeeChargesTax taxRegime)
                  ]
          forM_ govtTaxComponents $ \(collectedTax, discountedTax, govtTaxRef) ->
            if isOnline
              then do
                when (collectedTax > 0 || discountedTax == 0) $ do
                  if shouldSetBapPending
                    then void $ transferPending BuyerAsset BuyerExternal collectedTax govtTaxRef
                    else transfer_ BuyerAsset BuyerExternal collectedTax govtTaxRef
                  void $ transfer BuyerExternal GovtIndirect collectedTax govtTaxRef Nothing
                when (discountedTax > 0) $
                  void $ transfer OwnerLiability GovtIndirect discountedTax govtTaxRef Nothing
              else void $ transfer OwnerLiability GovtIndirect (collectedTax + discountedTax) govtTaxRef Nothing
      let carriedDuesTaxRef = walletReferenceCustomerCancellationTax taxRegime
          carriedDuesBaseOwed = carriedDuesBaseAmount - carriedDuesDiscountAmount
          carriedDuesTaxOwed = carriedDuesTaxAmount - carriedDuesTaxDiscountAmount
      when (carriedDuesBaseOwed > 0) $
        if isOnline
          then void $ transfer BuyerAsset OwnerLiability carriedDuesBaseOwed walletReferenceCustomerCancellationCharges Nothing
          else void $ transfer BuyerControl OwnerControl carriedDuesBaseOwed walletReferenceCustomerCancellationCharges Nothing
      -- On a cash GST ride the wallet remits the collected and the discounted dues tax in one leg, as for the ride tax.
      case (isVat, isOnline) of
        (True, True) -> when (carriedDuesTaxOwed > 0) $ void $ transfer BuyerAsset OwnerLiability carriedDuesTaxOwed carriedDuesTaxRef Nothing
        (True, False) -> when (carriedDuesTaxOwed > 0) $ void $ transfer BuyerControl OwnerControl carriedDuesTaxOwed carriedDuesTaxRef Nothing
        (False, True) -> do
          when (carriedDuesTaxOwed > 0) $ void $ transfer BuyerAsset GovtIndirect carriedDuesTaxOwed carriedDuesTaxRef Nothing
          when (carriedDuesTaxDiscountAmount > 0) $ void $ transfer OwnerLiability GovtIndirect carriedDuesTaxDiscountAmount carriedDuesTaxRef Nothing
        (False, False) -> when (carriedDuesTaxAmount > 0) $ void $ transfer OwnerLiability GovtIndirect carriedDuesTaxAmount carriedDuesTaxRef Nothing
      -- TDS — driver wallet reduces in both modes (cash driver owes platform).
      whenJust mbTdsAmount $ \tdsAmount ->
        void $ transfer OwnerLiability GovtDirect tdsAmount tdsRef Nothing
      -- BAP subsidy — BAP remits to BPP in both modes (2-leg pass-through); credits driver wallet.
      -- A cash ride's fixed-price offer amount is paid to the driver by hand, so it stays out of the wallet.
      let discountsRef = walletReferenceDiscounts
      when (discountSubsidyAmount > 0 && not (manualOfferRedemption && not isOnline)) $ do
        if shouldSetBapPending
          then void $ transferPending BuyerAsset BuyerExternal discountSubsidyAmount discountsRef
          else transfer_ BuyerAsset BuyerExternal discountSubsidyAmount discountsRef
        void $ transfer BuyerExternal OwnerLiability discountSubsidyAmount discountsRef Nothing
      -- Tip — online: BuyerAsset → OwnerLiability (1 leg). Cash: Control.
      when (tipAmount > 0) $
        if isOnline
          then void $ transfer BuyerAsset OwnerLiability tipAmount walletReferenceTips Nothing
          else void $ transfer BuyerControl OwnerControl tipAmount walletReferenceTips Nothing
      if isJust existingRideInvoice then pure Nothing else invoice rideInvoiceConfig
    case result of
      Left err -> fromEitherM (\e -> InternalError ("Failed to create wallet transaction: " <> show e)) (Left err)
      Right (mbPostedInvoiceId, _entryIds) -> do
        let mbInvoiceId = mbPostedInvoiceId <|> (existingRideInvoice <&> (.id))
        -- A newly created invoice, or a retry of a run that stopped before the booking was linked to its
        -- invoice. The booking link is written last, so it also marks these steps as finished; the steps
        -- themselves are safe to repeat.
        when (isNothing existingRideInvoice || isNothing booking.financeInvoiceId) $ do
          whenJust mbInvoiceId $ \invId -> do
            QFInvoice.updatePlaceOfSupply mbPlaceOfSupply Nothing Nothing invId
            -- B2C self-generated unsigned QR (no IRN) on the customer tax invoice.
            B2CQRCode.generateB2CQRForInvoice transporterConfig invId
            -- Render + store the PDF off the ride-end path, after the place-of-supply and
            -- QR stamps above (a stored PDF is final), so ONDC on_status can attach it.
            when (fromMaybe False (transporterConfig.invoiceConfig >>= (.enableInvoicePdfS3Storage))) $
              createJobIn @_ @'GenerateInvoicePdf (Just booking.providerId) (Just booking.merchantOperatingCityId) 0 $
                GenerateInvoicePdfJobData {invoiceId = invId.getId}
          QRB.updateFinanceInvoiceId booking.id ((.getId) <$> mbInvoiceId)

    unless (maybe False (isOnlinePaymentInstrument . (.paymentInstrument)) mbPaymentMethod) $
      markBookingInvoicesStatus FInvoice.Paid BeckInvoice.Ride booking.id

    -- A cash ride's fixed-price offer amount waits as a pending entry, off the wallet and the ride invoice, until ops approve its payout.
    when (manualOfferRedemption && not isOnline && discountSubsidyAmount > 0) $ do
      -- A re-run must not post a rejected offer amount again.
      alreadyRequested <- hasOfferPayoutRequest ctx
      unless alreadyRequested $ do
        let offerAmount = roundToTwoDecimalPlaces discountSubsidyAmount
        offerResult <- runFinance ctx $ transferPending PlatformAsset OwnerLiability offerAmount walletReferenceOfferAmount
        (mbOfferEntryId, _) <- fromEitherM (\e -> InternalError ("Failed to record the offer amount: " <> show e)) offerResult
        whenJust mbOfferEntryId $
          createOfferPayoutRequest ctx offerAmount

    let commissionAlreadyCollectedAtBooth = SL.commissionCollectedAtBooth booking.fareSettlementType
        existingCommissionInvoice = find (\inv -> inv.invoiceType == BeckInvoice.Commission) existingRideInvoices
    when (commissionAmount + cancellationCommissionAmount > 0) $ do
      (commissionPartyName, commissionPartyAddress) <- driverInvoiceParty ride.merchantOperatingCityId ride.driverId mbFinanceFleetOwnerId
      let commissionRef = walletReferenceCommission
          commissionVatRef = walletReferenceCommissionTax taxRegime
          commissionInvoiceConfig =
            InvoiceConfig
              { invoiceType = BeckInvoice.Commission,
                issuedToType = if isJust mbFinanceFleetOwnerId then FLEET_OWNER else DRIVER,
                issuedToId = driverOrFleetPersonId.getId,
                issuedToName = commissionPartyName,
                issuedToAddress = commissionPartyAddress,
                issuedById = Nothing,
                referenceId = Just booking.id.getId,
                lineItems =
                  catMaybes
                    [ if commissionBaseAmount > 0
                        then Just InvoiceLineItem {description = "Platform Commission", descriptionType = Just PlatformCommission, quantity = 1, unitPrice = commissionBaseAmount, lineTotal = commissionBaseAmount, isExternalCharge = False, groupId = Just "g-commission", itemType = Just Fare}
                        else Nothing,
                      if commissionVatAmount > 0
                        then Just InvoiceLineItem {description = "Commission VAT", descriptionType = Just PlatformCommissionTax, quantity = 1, unitPrice = commissionVatAmount, lineTotal = commissionVatAmount, isExternalCharge = False, groupId = Just "g-commission", itemType = Just Tax}
                        else Nothing,
                      if cancellationCommissionBase > 0
                        then Just InvoiceLineItem {description = "Cancellation Commission", descriptionType = Just CancellationCommission, quantity = 1, unitPrice = cancellationCommissionBase, lineTotal = cancellationCommissionBase, isExternalCharge = False, groupId = Just "g-commission-cancellation", itemType = Just Fare}
                        else Nothing,
                      if cancellationCommissionVat > 0
                        then Just InvoiceLineItem {description = "Cancellation Commission VAT", descriptionType = Just CancellationCommissionTax, quantity = 1, unitPrice = cancellationCommissionVat, lineTotal = cancellationCommissionVat, isExternalCharge = False, groupId = Just "g-commission-cancellation", itemType = Just Tax}
                        else Nothing
                    ],
                gstBreakdown = Nothing,
                taxableBaseByEntryRef = mempty, -- commission entries go to SellerRevenue, not GovtIndirect → no ITT writes
                isVat = isVat,
                issuedToTaxNo = Nothing,
                issuedByTaxNo = Nothing,
                paymentMode = Nothing, -- Commission is deducted from driver earnings; no rider payment involved.
                periodStart = Nothing,
                periodEnd = Nothing
              }
      commissionResult <- runFinance ctx $ do
        void $ transfer OwnerLiability SellerRevenue commissionBaseAmount commissionRef Nothing
        void $ transfer OwnerLiability SellerRevenue commissionVatAmount commissionVatRef Nothing
        void $ transfer OwnerLiability SellerRevenue cancellationCommissionBase walletReferenceCancellationCommission Nothing
        void $ transfer OwnerLiability SellerRevenue cancellationCommissionVat (walletReferenceCancellationCommissionTax taxRegime) Nothing
        when commissionAlreadyCollectedAtBooth $
          void $ transfer SellerRevenue OwnerLiability (commissionBaseAmount + commissionVatAmount + cancellationCommissionBase + cancellationCommissionVat) walletReferenceDeductedAtPaymentByPlatform Nothing
        if isJust existingCommissionInvoice then pure Nothing else invoice commissionInvoiceConfig
      case commissionResult of
        Left err -> fromEitherM (\e -> InternalError ("Failed to create commission invoice: " <> show e)) (Left err)
        Right _ -> pure ()

    whenJust mbPaymentBearer $ \paymentBearer ->
      when (paymentChargeGross > 0) $ case paymentBearer of
        PAYMENT_PLATFORM -> do
          void $
            recordStripeChargeLedger ctx FundByPlatform paymentChargeAmt walletReferencePGPaymentCharges
              >>= fromEitherM (\e -> InternalError ("Failed to post PG payment charge: " <> show e))
          when (paymentChargeVatAmt > 0) $
            void $
              recordStripeChargeLedger ctx FundByPlatform paymentChargeVatAmt paymentChargeTaxRef
                >>= fromEitherM (\e -> InternalError ("Failed to post PG payment charge: " <> show e))
        _ -> do
          paymentChargeResult <- runFinance ctx $ do
            let postChargePaidByCustomer amt ref =
                  if isOnline
                    then do
                      transfer_ BuyerAsset BuyerExternal amt ref
                      void $ transfer BuyerExternal OwnerLiability amt ref Nothing
                    else void $ transfer BuyerControl OwnerControl amt ref Nothing
            when customerBearsPayment $ do
              postChargePaidByCustomer paymentChargeAmt walletReferencePaymentChargePaidByCustomer
              when (paymentChargeVatAmt > 0) $
                postChargePaidByCustomer paymentChargeVatAmt (walletReferencePaymentChargeTaxPaidByCustomer taxRegime)
            void $ transfer OwnerLiability SellerLiability paymentChargeAmt walletReferencePGPaymentCharges Nothing
            void $ transfer OwnerLiability SellerLiability paymentChargeVatAmt paymentChargeTaxRef Nothing
          case paymentChargeResult of
            Left err -> fromEitherM (\e -> InternalError ("Failed to post PG payment charge: " <> show e)) (Left err)
            Right _ -> pure ()

makeDriverLeaderBoardKey :: LConfig.LeaderBoardType -> Bool -> Id DMOC.MerchantOperatingCity -> Day -> Day -> Text
makeDriverLeaderBoardKey leaderBoardType isCached merchantOpCityId fromDate toDate =
  case leaderBoardType of
    LConfig.DAILY -> if isCached then makeCachedDailyDriverLeaderBoardKey else makeDailyDriverLeaderBoardKey
    LConfig.WEEKLY -> if isCached then makeCachedWeeklyDriverLeaderBoardKey else makeWeeklyDriverLeaderBoardKey
    LConfig.MONTHLY -> if isCached then makeCachedMonthlyDriverLeaderBoardKey else makeMonthlyDriverLeaderBoardKey
  where
    makeCachedDailyDriverLeaderBoardKey :: Text
    makeCachedDailyDriverLeaderBoardKey = "DDLBCK:" <> merchantOpCityId.getId <> ":" <> show fromDate

    makeDailyDriverLeaderBoardKey :: Text
    makeDailyDriverLeaderBoardKey = "DDLBK:" <> merchantOpCityId.getId <> ":" <> show fromDate

    makeCachedWeeklyDriverLeaderBoardKey :: Text
    makeCachedWeeklyDriverLeaderBoardKey = "DWLBCK:" <> merchantOpCityId.getId <> ":" <> show fromDate <> ":" <> show toDate

    makeWeeklyDriverLeaderBoardKey :: Text
    makeWeeklyDriverLeaderBoardKey = "DWLBK:" <> merchantOpCityId.getId <> ":" <> show fromDate <> ":" <> show toDate

    makeMonthlyDriverLeaderBoardKey :: Text
    makeMonthlyDriverLeaderBoardKey =
      let month = getMonth fromDate
       in "DMLBK:" <> merchantOpCityId.getId <> ":" <> show month

    makeCachedMonthlyDriverLeaderBoardKey :: Text
    makeCachedMonthlyDriverLeaderBoardKey =
      let month = getMonth fromDate
       in "DMLBCK:" <> merchantOpCityId.getId <> ":" <> show month

getRidesAndDistancefromZscore :: Double -> Int -> (Int, Meters)
getRidesAndDistancefromZscore dzscore dailyZscoreBase =
  let (totalRides, totalDistance) = quotRem (double2Int dzscore) dailyZscoreBase
   in (totalRides, Meters totalDistance)

getCurrentDate :: UTCTime -> Day
getCurrentDate time =
  let currentDate = localDay $ utcToLocalTime timeZoneIST time
   in currentDate

getMonth :: Day -> Int
getMonth = (\(_, m, _) -> m) . toGregorian

putDiffMetric :: (Metrics.HasBPPMetrics m r, CacheFlow m r, EsqDBFlow m r) => Id Merchant -> HighPrecMoney -> Meters -> m ()
putDiffMetric merchantId money mtrs = do
  org <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  Metrics.putFareAndDistanceDeviations org.name (roundToIntegral money) mtrs

getRouteAndDistanceBetweenPoints ::
  ( EncFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasKafkaProducer r
  ) =>
  Id Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Text ->
  LatLong ->
  LatLong ->
  [LatLong] ->
  Meters ->
  m ([LatLong], Meters)
getRouteAndDistanceBetweenPoints merchantId merchantOpCityId entityId origin destination interpolatedPoints estimatedDistance = do
  -- somehow interpolated points pushed to redis in reversed order, so we need to reverse it back
  let pickedWaypoints = origin :| (pickWaypoints interpolatedPoints <> [destination])
  logTagInfo "endRide" $ "pickedWaypoints: " <> show pickedWaypoints
  routeResponse <-
    Maps.getRoutes merchantId merchantOpCityId entityId $
      Maps.GetRoutesReq
        { waypoints = pickedWaypoints,
          mode = Just Maps.CAR,
          calcPoints = True
        }
  let mbShortestRoute = getRouteInfoWithShortestDuration routeResponse
      routePoints = maybe [] (.points) mbShortestRoute
      distance = maybe estimatedDistance (\route -> fromMaybe estimatedDistance route.distance) mbShortestRoute
  -- Next error is impossible, because we never receive empty list from directions api
  --mbShortestRouteDistance & fromMaybeM (InvalidRequest "Couldn't calculate route distance")
  return (routePoints, distance)

-- TODO reuse code from rider-app
getRouteInfoWithShortestDuration :: [Maps.RouteInfo] -> Maybe Maps.RouteInfo
getRouteInfoWithShortestDuration [] = Nothing
getRouteInfoWithShortestDuration (routeInfo : routeInfoArray) =
  if null routeInfoArray
    then Just routeInfo
    else do
      restRouteResult <- getRouteInfoWithShortestDuration routeInfoArray
      Just $ comparator routeInfo restRouteResult
  where
    comparator route1 route2 =
      if route1.duration < route2.duration
        then route1
        else route2

-- for distance api we can't pick more than 10 waypoints
pickWaypoints :: [a] -> [a]
pickWaypoints waypoints = do
  let step = length waypoints `div` 7
  take 7 $ foldr (\(n, waypoint) list -> if n `safeMod` step == 0 then waypoint : list else list) [] $ zip [1 ..] waypoints

-- here pickNWayPoints is used to pick n waypoints from the list of waypoints
pickNWayPoints :: Int -> [a] -> [a]
pickNWayPoints number waypoints
  | null waypoints = []
  | number <= 1 = [last waypoints]
  | length waypoints == 1 = waypoints
  | otherwise = do
    let len = length waypoints
        step = len `div` number
        pickedPoints =
          take (number - 1) $
            foldr
              (\(n, waypoint) list -> if n `safeMod` step == 0 then waypoint : list else list)
              []
              (zip [1 ..] waypoints)
    pickedPoints ++ [last waypoints]

pickedWaypointsForEditDestination :: [(LatLong, Bool)] -> Int -> [LatLong]
pickedWaypointsForEditDestination waypoints numPointsToAdd =
  let n = length waypoints -- Total number of waypoints
      chunks = breakOnTrueInclude waypoints
      remainingPicks = numPointsToAdd :: Int
      weightedChunks =
        [pickNWayPoints (max 1 (remainingPicks * length chunk `div` n)) chunk | chunk <- chunks]
   in concat weightedChunks

breakOnTrueInclude :: [(LatLong, Bool)] -> [[LatLong]]
breakOnTrueInclude [] = []
breakOnTrueInclude latlongs =
  -- take elements until we find a true an
  foldr
    ( \(latlong, bool') acc ->
        if bool'
          then [latlong] : acc
          else case acc of
            [] -> [[latlong]]
            (x : xs) -> (latlong : x) : xs
    )
    []
    latlongs

safeMod :: Int -> Int -> Int
_ `safeMod` 0 = 0
a `safeMod` b = a `mod` b

createDriverFee ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    MonadFlow m,
    JobCreatorEnv r,
    HasField "schedulerType" r SchedulerType,
    HasField "activeDriversListKeyShards" r Int,
    HasField "enableDriverFeeShardedFanOut" r Bool,
    HasKafkaProducer r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Id DP.Driver ->
  Maybe HighPrecMoney ->
  Currency ->
  DFare.FareParameters ->
  HighPrecMoney ->
  DI.DriverInformation ->
  SRB.Booking ->
  ServiceNames ->
  Maybe (Id DP.Person) -> -- the ride's finance fleet owner (Nothing for a driver-owned fleet, 'resolveFinanceFleetOwner')
  m () -> -- marks the ride accrued; run right after the fee and vendor-fee writes
  m ()
createDriverFee merchantId merchantOpCityId driverId rideFare currency newFareParams govtCharges driverInfo booking serviceName mbRideFleetOwnerId markAccrued = do
  unless (newFareParams.platformFeeChargesBy == DFP.None) $ do
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
    fleetOwnerInfo <- maybe (pure Nothing) QFOI.findByPrimaryKey mbRideFleetOwnerId
    let fleetIsSubscriptionEligble = maybe True (.isEligibleForSubscription) fleetOwnerInfo
    fleetPays <- isFleetWalletSubscriptionCity transporterConfig
    mbFleetPlan <- case mbRideFleetOwnerId of
      Just fleetOwnerId | fleetPays -> findByDriverIdWithServiceName fleetOwnerId serviceName
      _ -> pure Nothing
    let mbPayingFleetOwnerId = if isJust mbFleetPlan then mbRideFleetOwnerId else Nothing
    when (fleetPays && isJust mbRideFleetOwnerId && isNothing mbFleetPlan) $
      logWarning $ "createDriverFee: fleet " <> maybe "" (.getId) mbRideFleetOwnerId <> " has no plan, ride of driver " <> driverId.getId <> " charged to the driver"
    freeTrialDaysLeft' <- getFreeTrialDaysLeft transporterConfig.freeTrialDays driverInfo
    let chargeBy = if not fleetIsSubscriptionEligble then DFP.NoCharge else newFareParams.platformFeeChargesBy
    case chargeBy of
      DFP.NoCharge -> pure ()
      _ -> createDriverFee' transporterConfig freeTrialDaysLeft' mbPayingFleetOwnerId
  where
    createDriverFee' transporterConfig freeTrialDaysLeft' mbPayingFleetOwnerId = do
      let currentVehicleCategory = Just $ Variant.castVehicleVariantToVehicleCategory $ Variant.castServiceTierToVariant booking.vehicleServiceTier
          planHolderId = fromMaybe (cast driverId) mbPayingFleetOwnerId
      -- PlanBased behaves like FixedAmount, except the charge is dropped when the driver's plan
      -- waives special ride charges. The plan is resolved here rather than reusing mbDriverPlan
      -- below, because that lookup consumes isSpecialZoneCharge, which this branch is what decides.
      (platformFee, cgst, sgst, isSpecialZoneCharge) <- case newFareParams.platformFeeChargesBy of
        DFP.SlabBased -> case newFareParams.fareParametersDetails of
          DFare.SlabDetails fpDetails -> return (fromMaybe 0 fpDetails.platformFee, fromMaybe 0 fpDetails.cgst, fromMaybe 0 fpDetails.sgst, True)
          _ -> return (0, 0, 0, False)
        DFP.Subscription -> return (0, 0, 0, False)
        DFP.FixedAmount -> return (fromMaybe 0.0 newFareParams.platformFee, fromMaybe 0.0 newFareParams.cgst, fromMaybe 0.0 newFareParams.sgst, True)
        DFP.PlanBased -> do
          let fee = fromMaybe 0.0 newFareParams.platformFee
              feeCgst = fromMaybe 0.0 newFareParams.cgst
              feeSgst = fromMaybe 0.0 newFareParams.sgst
          mbPlanForWaiver <- do
            mbDriverPlanForWaiver <- findByDriverIdWithServiceName planHolderId serviceName
            getPlan mbDriverPlanForWaiver serviceName merchantOpCityId Nothing currentVehicleCategory
          if fromMaybe False (mbPlanForWaiver >>= (.waivesSpecialRideCharges))
            then return (0, 0, 0, False)
            else return (fee, feeCgst, feeSgst, True)
        _ -> return (0, 0, 0, False)
      let totalDriverFee = govtCharges + platformFee + cgst + sgst
      now <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
      subscriptionConfig <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId (Just booking.configInExperimentVersions) serviceName
      let isPlanMandatoryForVariant = maybe False (\vcList -> isJust $ DL.find (\enabledVc -> maybe False (enabledVc ==) currentVehicleCategory) vcList) (subscriptionConfig >>= (.executionEnabledForVehicleCategories))
      (mbDriverPlan, isOnFreeTrial) <- getPlanAndPushToDefualtIfEligible transporterConfig subscriptionConfig freeTrialDaysLeft' isSpecialZoneCharge isPlanMandatoryForVariant currentVehicleCategory mbPayingFleetOwnerId
      let enableCityBasedFeeSwitch = fromMaybe False $ subscriptionConfig <&> (.enableCityBasedFeeSwitch)
      driverFee <- mkDriverFee serviceName now Nothing Nothing merchantId driverId mbPayingFleetOwnerId rideFare govtCharges platformFee cgst sgst currency transporterConfig (Just booking) isSpecialZoneCharge currentVehicleCategory subscriptionConfig
      lastElderSiblingDriverFee <- QDF.findLatestFeeByDriverIdAndServiceName driverId serviceName merchantOpCityId driverFee.startTime driverFee.endTime enableCityBasedFeeSwitch
      restSiblingDriverFee <- do
        case lastElderSiblingDriverFee of
          Just lESDriverFee -> do
            if lESDriverFee.hasSibling == Just True
              then QDF.findAllChildsOFDriverFee merchantOpCityId driverFee.startTime driverFee.endTime DF.ONGOING serviceName [lESDriverFee.id] enableCityBasedFeeSwitch
              else return []
          Nothing -> return []
      let lastDriverFee = DL.find (\dfee -> (Just dfee.vehicleCategory) == currentVehicleCategory && dfee.fleetOwnerId == mbPayingFleetOwnerId) (restSiblingDriverFee <> catMaybes [lastElderSiblingDriverFee])
      let isEnableForVariant = maybe False (\vcList -> isJust $ DL.find (\enabledVc -> maybe False (enabledVc ==) currentVehicleCategory) vcList) (subscriptionConfig >>= (.executionEnabledForVehicleCategories))
      let toUpdateOrCreateDriverfee = (totalDriverFee > 0 || (totalDriverFee <= 0 && isPlanMandatoryForVariant && isJust mbDriverPlan)) && isEnableForVariant
      when (toUpdateOrCreateDriverfee && isEligibleForCharge transporterConfig isOnFreeTrial isSpecialZoneCharge) $ do
        logDebug $ "createDriverFee': updating or creating driverfee: " <> show driverFee
        numRides <- case lastDriverFee of
          Just ldFee ->
            if now >= ldFee.startTime && now < ldFee.endTime
              then do
                planForAccrual <- getPlan mbDriverPlan serviceName merchantOpCityId Nothing currentVehicleCategory
                let perRideCountSoFar = max 0 (calcNumRides ldFee transporterConfig - ldFee.dailyBaseCount)
                    baseAccrual = basePlanAccrual planForAccrual (isNothing mbPayingFleetOwnerId) isSpecialZoneCharge transporterConfig.considerSpecialZoneRidesForPlanCharges perRideCountSoFar (fromMaybe 0 ldFee.perRideBaseAmount) ldFee.dailyBaseCount (fromMaybe 0 ldFee.dailyBaseAmount)
                QDF.updateFee ldFee.id rideFare govtCharges platformFee cgst sgst True booking isSpecialZoneCharge baseAccrual
                return (ldFee.numRides + 1)
              else do
                createWithMbSibling driverFee lastElderSiblingDriverFee ldFee
                return 1
          Nothing -> do
            createWithMbSibling driverFee lastElderSiblingDriverFee driverFee
            return 1
        when (fromMaybe False (subscriptionConfig >>= (.isVendorSplitEnabled))) $ do
          let vehicleVariant = Variant.castServiceTierToVariant booking.vehicleServiceTier
          allVendorSplitDetails <- CQVSD.findAllByAreaIncludingDefaultAndCityAndVariant booking.area merchantOpCityId vehicleVariant
          let allVendorSplitDetailsExcludingDailyPlan = DL.filter (\d -> isNothing d.dailyPlanId) allVendorSplitDetails
          let vendorSplitDetails = case booking.area of
                Just area ->
                  let areaDetails = DL.filter (\detail -> detail.area == area) allVendorSplitDetailsExcludingDailyPlan
                      baseAreaDetails =
                        if null areaDetails && hasGateId area
                          then DL.filter (\detail -> detail.area == stripGateId area) allVendorSplitDetailsExcludingDailyPlan
                          else areaDetails
                   in if null baseAreaDetails
                        then DL.filter (\detail -> detail.area == Default) allVendorSplitDetailsExcludingDailyPlan
                        else baseAreaDetails
                Nothing -> DL.filter (\detail -> detail.area == Default) allVendorSplitDetailsExcludingDailyPlan
          unless (null vendorSplitDetails) $ do
            let vendorData = DL.map (\vendor -> (vendor.vendorId, toRational vendor.splitValue, vendor.maxVendorFeeAmount)) vendorSplitDetails
                -- Pass vendor fee along with its maxVendorFeeAmount limit for cumulative validation
                vendorFeesWithLimit = DL.map (\(vendorId, amount, maxLimit) -> (mkVendorFee (maybe driverFee.id (.id) lastDriverFee) now (vendorId, amount, maxLimit), maxLimit)) vendorData
            unless (null vendorFeesWithLimit) $ do
              case lastDriverFee of
                Just ldFee | now >= ldFee.startTime && now < ldFee.endTime -> QVF.updateManyVendorFeeWithMaxLimit merchantOpCityId vendorFeesWithLimit
                _ -> QVF.createManyWithMaxLimit vendorFeesWithLimit
        -- The rest is a nudge and a once-per-window job, safe to skip on a retry.
        markAccrued

        when (isNothing mbPayingFleetOwnerId) $ do
          plan <- getPlan mbDriverPlan serviceName merchantOpCityId Nothing currentVehicleCategory
          fork "Sending switch plan nudge" $ PaymentNudge.sendSwitchPlanNudge transporterConfig driverInfo plan mbDriverPlan numRides serviceName
        scheduleJobs transporterConfig driverFee merchantId merchantOpCityId now
    mkVendorFee driverFeeId now (vendorId, amount, _) = DVF.VendorFee {amount = HighPrecMoney amount, driverFeeId = driverFeeId, vendorId = vendorId, createdAt = now, updatedAt = now}
    isEligibleForCharge transporterConfig isOnFreeTrial isSpecialZoneCharge = do
      let notOnFreeTrial = not isOnFreeTrial
      if isSpecialZoneCharge
        then transporterConfig.considerSpecialZoneRideChargesInFreeTrial || notOnFreeTrial
        else notOnFreeTrial

    getPlanAndPushToDefualtIfEligible :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => TransporterConfig -> Maybe DSC.SubscriptionConfig -> Int -> Bool -> Bool -> Maybe DVC.VehicleCategory -> Maybe (Id DP.Person) -> m (Maybe DriverPlan, Bool)
    getPlanAndPushToDefualtIfEligible transporterConfig mbSubsConfig freeTrialDaysLeft' isSpecialZoneCharge planMandatory currentVehicleCategory mbPayingFleetOwnerId = case mbPayingFleetOwnerId of
      Just fleetOwnerId -> (,False) <$> findByDriverIdWithServiceName fleetOwnerId serviceName
      Nothing -> do
        mbDriverPlan' <- findByDriverIdWithServiceName (cast driverId) serviceName
        (isOnFreeTrial', _) <- do
          case mbSubsConfig of
            Just subsConfig -> Plan.isOnFreeTrial driverId subsConfig freeTrialDaysLeft' mbDriverPlan'
            Nothing -> return (True, Nothing)
        let chargeSPZRides = transporterConfig.considerSpecialZoneRideChargesInFreeTrial
            isEligibleForDefaultPlanAfterFreeTrial = not isOnFreeTrial' && planMandatory && transporterConfig.allowDefaultPlanAllocation
            isEligibleForDefaultPlanBeforeFreeTrial = isOnFreeTrial' && chargeSPZRides && planMandatory
        if isNothing mbDriverPlan'
          then do
            case (isSpecialZoneCharge, isEligibleForDefaultPlanBeforeFreeTrial, isEligibleForDefaultPlanAfterFreeTrial) of
              (True, True, _) -> (,isOnFreeTrial') <$> assignDefaultPlan currentVehicleCategory
              (_, _, True) -> (,isOnFreeTrial') <$> assignDefaultPlan currentVehicleCategory
              _ -> return (mbDriverPlan', isOnFreeTrial')
          else return (mbDriverPlan', isOnFreeTrial')
    assignDefaultPlan :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Maybe DVC.VehicleCategory -> m (Maybe DriverPlan)
    assignDefaultPlan currentVehicleCategory = do
      case currentVehicleCategory of
        Just vc -> do
          plans <- CQP.findByMerchantOpCityIdAndTypeWithServiceName merchantOpCityId DEFAULT serviceName vc False
          case plans of
            (plan' : _) -> do
              newDriverPlan <- Plan.mkDriverPlan plan' (driverId, merchantId, merchantOpCityId)
              QDPlan.create newDriverPlan
              Plan.updateSubscriptionStatus serviceName (driverId, merchantId, merchantOpCityId) (Just DI.PENDING) Nothing
              QDI.updatPayerVpa Nothing (cast driverId)
              return $ Just newDriverPlan
            _ -> return Nothing
        Nothing -> return Nothing

    createWithMbSibling :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DF.DriverFee -> Maybe DF.DriverFee -> DF.DriverFee -> m ()
    createWithMbSibling driverFee lastElderSiblingDriverFee ldFee = do
      let elderSiblingId = if (lastElderSiblingDriverFee <&> (.id)) == Just ldFee.id then Nothing else lastElderSiblingDriverFee <&> (.id)
      whenJust elderSiblingId $ \elderSiblingId' -> QDF.updateHasSiblingInDriverFee elderSiblingId'
      let driverFeeToCreate = driverFee{DF.siblingFeeId = elderSiblingId}
      QDF.create driverFeeToCreate

scheduleJobs :: (CacheFlow m r, EsqDBFlow m r, JobCreatorEnv r, HasField "schedulerType" r SchedulerType, HasField "activeDriversListKeyShards" r Int, HasField "enableDriverFeeShardedFanOut" r Bool) => TransporterConfig -> DF.DriverFee -> Id Merchant -> Id MerchantOperatingCity -> UTCTime -> m ()
scheduleJobs transporterConfig driverFee merchantId merchantOpCityId now = do
  logDebug $ "scheduleJobs: for driverFee" <> show driverFee
  void $
    case transporterConfig.driverFeeCalculationTime of
      Nothing -> pure ()
      Just dfCalcTime -> Redis.runInMasterCloudRedisCell $ do
        whenWithLockRedis (mkLockKeyForDriverFeeCalculation driverFee.startTime driverFee.endTime merchantOpCityId) 60 $ do
          isDfCaclculationJobScheduled <- getDriverFeeCalcJobCache driverFee.startTime driverFee.endTime merchantOpCityId driverFee.serviceName
          let dfCalculationJobTs = diffUTCTime (addUTCTime dfCalcTime driverFee.endTime) now
          case isDfCaclculationJobScheduled of
            ----- marker ---
            Nothing -> do
              logDebug $ "scheduleJobs: creating job for driverFee" <> show driverFee
              shardNums <- ADL.getShardNumsForFanOut
              forM_ shardNums $ \shardNum ->
                createJobIn @_ @'CalculateDriverFees (Just merchantId) (Just merchantOpCityId) dfCalculationJobTs $
                  CalculateDriverFeesJobData
                    { merchantId = merchantId,
                      merchantOperatingCityId = Just merchantOpCityId,
                      startTime = driverFee.startTime,
                      serviceName = Just (driverFee.serviceName),
                      scheduleNotification = Just True,
                      scheduleOverlay = Just True,
                      scheduleManualPaymentLink = Just True,
                      scheduleDriverFeeCalc = Just True,
                      createChildJobs = Just True,
                      recalculateManualReview = Nothing,
                      endTime = driverFee.endTime,
                      shardNum = shardNum
                    }
              setDriverFeeCalcJobCache driverFee.startTime driverFee.endTime merchantOpCityId driverFee.serviceName dfCalculationJobTs
            _ -> do
              logDebug $ "scheduleJobs: job already scheduled for driverFee" <> show driverFee
              pure ()

mkDriverFee ::
  ( MonadFlow m,
    CoreMetrics m,
    CacheFlow m r,
    EsqDBFlow m r
  ) =>
  ServiceNames ->
  UTCTime ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Id Merchant ->
  Id DP.Driver ->
  Maybe (Id DP.Person) ->
  Maybe HighPrecMoney ->
  HighPrecMoney ->
  HighPrecMoney ->
  HighPrecMoney ->
  HighPrecMoney ->
  Currency ->
  TransporterConfig ->
  Maybe SRB.Booking ->
  Bool ->
  Maybe DVC.VehicleCategory ->
  Maybe DSC.SubscriptionConfig ->
  m DF.DriverFee
mkDriverFee serviceName now startTime' endTime' merchantId driverId fleetOwnerId rideFare govtCharges platformFee cgst sgst currency transporterConfig _mbBooking isSpecialZoneCharge currentVehicleCategory subsConfig = do
  id <- generateGUID
  nowUtc <- getCurrentTime
  let potentialStart = addUTCTime transporterConfig.driverPaymentCycleStartTime (UTCTime (utctDay now) (secondsToDiffTime 0))
      startTime = if now >= potentialStart then potentialStart else addUTCTime (-1 * transporterConfig.driverPaymentCycleDuration) potentialStart
      endTime = addUTCTime transporterConfig.driverPaymentCycleDuration startTime
      payBy = if isNothing transporterConfig.driverFeeCalculationTime then addUTCTime transporterConfig.driverPaymentCycleBuffer endTime else addUTCTime (transporterConfig.driverAutoPayNotificationTime + transporterConfig.driverAutoPayExecutionTime) endTime
      platformFee_ = if isNothing transporterConfig.driverFeeCalculationTime then DF.PlatformFee {fee = platformFee, cgst, sgst, currency} else DF.PlatformFee {fee = 0, cgst = 0, sgst = 0, currency}
      isPlanMandatory = maybe False (\vcList -> isJust $ DL.find (\enabledVc -> maybe False (enabledVc ==) currentVehicleCategory) vcList) (subsConfig >>= (.executionEnabledForVehicleCategories))
      totalFee = platformFee + cgst + sgst
      (specialZoneRideCount, specialZoneAmount) = specialZoneMetricsIntialization totalFee
      numRides = if serviceName == YATRI_SUBSCRIPTION then 1 else 0
  mbDriverPlan <- findByDriverIdWithServiceName (fromMaybe (cast driverId) fleetOwnerId) serviceName -- what if its changed? needed inside lock?
  plan <- getPlan mbDriverPlan serviceName transporterConfig.merchantOperatingCityId Nothing currentVehicleCategory
  -- Wrapped in Just, not left bare: this is a brand-new row that basePlanAccrual has genuinely
  -- run for (even if the result is 0, e.g. still within free rides), so it must be distinguishable
  -- from a legacy/non-ride DriverFee's NULL -- see calcFinalOrderAmounts in DriverFeeUpdates.
  let (perRideBaseAmountAccrued, dailyBaseCount, dailyBaseAmountAccrued) = basePlanAccrual plan (isNothing fleetOwnerId) isSpecialZoneCharge transporterConfig.considerSpecialZoneRidesForPlanCharges 0 0 0 0
      perRideBaseAmount = Just perRideBaseAmountAccrued
      dailyBaseAmount = Just dailyBaseAmountAccrued
  return $
    DF.DriverFee
      { status = DF.ONGOING,
        collectedBy = Nothing,
        collectedAt = Nothing,
        createdAt = nowUtc,
        updatedAt = nowUtc,
        platformFee = platformFee_,
        totalEarnings = fromMaybe 0 rideFare,
        feeType = case (plan, isPlanMandatory) of
          (Nothing, _) -> DF.RECURRING_INVOICE
          (Just plan_, True) -> if plan_.paymentMode == MANUAL then DF.RECURRING_INVOICE else DF.RECURRING_EXECUTION_INVOICE
          (Just _, False) -> DF.RECURRING_INVOICE,
        govtCharges,
        offerId = Nothing,
        planOfferTitle = Nothing,
        autopayPaymentStage = Nothing,
        stageUpdatedAt = Nothing,
        billNumber = Nothing,
        schedulerTryCount = 0,
        feeWithoutDiscount = Nothing, -- Only for NY rn
        overlaySent = False,
        amountPaidByCoin = Nothing,
        planId = plan <&> (.id),
        planMode = plan <&> (.paymentMode),
        notificationRetryCount = 0,
        badDebtDeclarationDate = Nothing,
        badDebtRecoveryDate = Nothing,
        vehicleNumber = case mbDriverPlan <&> (.subscriptionServiceRelatedData) of
          Just (RentedVehicleNumber t) -> Just t
          _ -> Nothing,
        merchantOperatingCityId = transporterConfig.merchantOperatingCityId,
        startTime = fromMaybe startTime startTime',
        endTime = fromMaybe endTime endTime',
        refundEntityId = Nothing,
        refundedAmount = Nothing,
        refundedAt = Nothing,
        refundedBy = Nothing,
        vehicleCategory = fromMaybe DVC.AUTO_CATEGORY currentVehicleCategory,
        hasSibling = Just False,
        siblingFeeId = Nothing,
        splitOfDriverFeeId = Nothing,
        validDays = Nothing,
        cancellationPenaltyAmount = Nothing,
        addedToFeeId = Nothing,
        collectedAtVendorId = Nothing,
        specialZoneRideCharges = if isSpecialZoneCharge then Just (QDF.addSpecialZoneRideCharge totalFee Nothing) else Nothing,
        ..
      }
  where
    specialZoneMetricsIntialization totalFee' = do
      if isSpecialZoneCharge then (1, totalFee') else (0, 0)

-- | Base subscription charge contributed by one ride, given the plan in effect at that moment and
-- what the fee row has accrued so far this window. Returns (perRideAmountInc, dailyCountInc,
-- dailyAmountInc).
--
-- Both sides are accrued incrementally, at ride time, using whichever plan was actually active for
-- that ride -- not derived later from a single frequency branch. A driver can switch plans
-- mid-window, and calcFinalOrderAmounts picks one branch for the whole row based on the plan the
-- row currently points at (which planSwitchGeneric rewrites retroactively), so neither branch can
-- be trusted to have the other frequency's rate in scope: the ("PER_RIDE", RIDE) branch has no
-- daily flat rate available, and ("DAILY", RIDE) has no per-ride rate available. Capturing both
-- amounts here, when each rate actually is in scope, is what survives the switch.
--
-- dailyBaseCount is stored (driver_fee.dailyBaseCount); perRideCountSoFar is not -- the caller
-- derives it from calcNumRides(driverFee, transporterConfig) - driverFee.dailyBaseCount, reusing
-- the existing numRides/specialZoneRideCount columns instead of a fourth new one. Only the count
-- for the *current* ride's own frequency needs to be exact for the freeRideCount gating below, so
-- this derivation is enough even though the tuple's amount fields feed calcFinalOrderAmounts and
-- its count field does not.
--
-- freeRideCount is a ride-count rule, so it is applied against the running count rather than the
-- final one. Special rides are billed through specialZoneAmount regardless, but whether they also
-- accrue toward the base plan charge mirrors calcNumRides's own considerSpecialZoneRidesForPlanCharges
-- gate: when that config is on, calcNumRides counts them into the ride total, so accrual must count
-- them too, or the two would disagree about whether a special ride counts.
basePlanAccrual :: Maybe Plan -> Bool -> Bool -> Bool -> Int -> HighPrecMoney -> Int -> HighPrecMoney -> (HighPrecMoney, Int, HighPrecMoney)
basePlanAccrual mbPlan applyDailyCap isSpecialZoneCharge considerSpecialZoneRidesForPlanCharges perRideCountSoFar perRideAmountSoFar dailyCountSoFar dailyAmountSoFar =
  case mbPlan of
    Just plan | not isSpecialZoneCharge || considerSpecialZoneRidesForPlanCharges -> case plan.planBaseAmount of
      PERRIDE_BASE baseAmount ->
        let chargeable = if perRideCountSoFar + 1 <= plan.freeRideCount then 0 else baseAmount
            uncapped = perRideAmountSoFar + chargeable
            newTotal = if applyDailyCap then min plan.maxAmount uncapped else uncapped
         in (newTotal - perRideAmountSoFar, 0, 0)
      DAILY_BASE baseAmount ->
        -- Flat for the day: charge it once, the first time a daily-plan ride clears free rides.
        let newTotal = if dailyCountSoFar + 1 <= plan.freeRideCount then 0 else baseAmount
         in (0, 1, max 0 (newTotal - dailyAmountSoFar))
      _ -> (0, 0, 0)
    _ -> (0, 0, 0)

getPlan ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Maybe DriverPlan ->
  ServiceNames ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Bool ->
  Maybe DVC.VehicleCategory ->
  m (Maybe Plan)
getPlan mbDriverPlan serviceName merchantOpCityId recalculateManualReview mbVehicleCategory = do
  case mbDriverPlan of
    Just dp -> do
      let planType = if fromMaybe False recalculateManualReview then MANUAL else dp.planType
      CQP.findByIdAndPaymentModeWithServiceName dp.planId planType serviceName
    Nothing -> do
      plans <- maybe (pure []) (\vc -> CQP.findByMerchantOpCityIdAndTypeWithServiceName merchantOpCityId DEFAULT serviceName vc False) mbVehicleCategory
      case plans of
        [] -> pure Nothing
        [pl] -> pure (Just pl)
        _ -> throwError $ InternalError "Multiple default plans found"

getDriverFeeCalcJobCache :: CacheFlow m r => UTCTime -> UTCTime -> Id MerchantOperatingCity -> ServiceNames -> m (Maybe Bool)
getDriverFeeCalcJobCache startTime endTime merchantOpCityId serviceName = Hedis.get (mkDriverFeeCalcJobCacheKey startTime endTime merchantOpCityId serviceName)

mkDriverFeeCalcJobCacheKey :: UTCTime -> UTCTime -> Id MerchantOperatingCity -> ServiceNames -> Text
mkDriverFeeCalcJobCacheKey startTime endTime merchantOpCityId serviceName = "DriverFeeCalculation:MerchantOpCityId:" <> merchantOpCityId.getId <> ":StartTime:" <> show startTime <> ":EndTime:" <> show endTime <> ":ServiceName:" <> show serviceName

mkDriverFeeCalcJobFlagKey :: UTCTime -> UTCTime -> Id MerchantOperatingCity -> ServiceNames -> Text
mkDriverFeeCalcJobFlagKey startTime endTime merchantOpCityId serviceName = "DriverFeeCalculationFlag:MerchantOpCityId:" <> merchantOpCityId.getId <> ":StartTime:" <> show startTime <> ":EndTime:" <> show endTime <> ":ServiceName:" <> show serviceName

getDriverFeeCalcJobFlagKey :: CacheFlow m r => UTCTime -> UTCTime -> Id MerchantOperatingCity -> ServiceNames -> m (Maybe Bool)
getDriverFeeCalcJobFlagKey startTime endTime merchantOpCityId serviceName = Hedis.get (mkDriverFeeCalcJobFlagKey startTime endTime merchantOpCityId serviceName)

setDriverFeeCalcJobCache :: CacheFlow m r => UTCTime -> UTCTime -> Id MerchantOperatingCity -> ServiceNames -> NominalDiffTime -> m ()
setDriverFeeCalcJobCache startTime endTime merchantOpCityId serviceName expTime = do
  Hedis.setExp (mkDriverFeeCalcJobFlagKey startTime endTime merchantOpCityId serviceName) True (round $ expTime + 86399)
  Hedis.setExp (mkDriverFeeCalcJobCacheKey startTime endTime merchantOpCityId serviceName) False (round $ expTime + 86399)

mkDriverFeeBillNumberKey :: Id MerchantOperatingCity -> ServiceNames -> Text -> Text
mkDriverFeeBillNumberKey merchantOpCityId service dateStr = "DriverFeeCalulation:BillNumber:Counter" <> merchantOpCityId.getId <> ":service:" <> show service <> ":" <> dateStr

getDriverFeeBillNumberKey :: CacheFlow m r => Id MerchantOperatingCity -> ServiceNames -> Text -> m (Maybe Int)
getDriverFeeBillNumberKey merchantOpCityId serviceName dateStr = Hedis.get (mkDriverFeeBillNumberKey merchantOpCityId serviceName dateStr)

mkLockKeyForDriverFeeCalculation :: UTCTime -> UTCTime -> Id MerchantOperatingCity -> Text
mkLockKeyForDriverFeeCalculation startTime endTime merchantOpCityId = "DriverFeeCalculation:Lock:MerchantId:" <> merchantOpCityId.getId <> ":StartTime:" <> show startTime <> ":EndTime:" <> show endTime
