{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Lib.DriverScore
  ( driverScoreEventHandler,
    rideNetEarnings,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified Data.Aeson as A
import qualified Data.Text as T
import Data.Time (utctDay)
import qualified Domain.Types.Booking as Fields
import qualified Domain.Types.Common as SRD
import qualified Domain.Types.DailyStats as DDS
import qualified Domain.Types.DriverBlockTransactions as DTDBT
import qualified Domain.Types.DriverInformation as Fields
import qualified Domain.Types.DriverStats as DS
import Domain.Types.FareParameters
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.PaymentChargeBearer (PaymentChargeBearer (..))
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DR
import qualified Domain.Types.SearchRequest as Fields
import qualified Domain.Types.VehicleVariant as DVV
import qualified Kernel.Beam.Functions as B
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import Kernel.Storage.Esqueleto as Esq
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.BehaviorEngine.Types as Fields
import qualified Lib.BehaviorTracker.BlockTracker as BT
import qualified Lib.BehaviorTracker.Types as BTT
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.DriverScore.Types as DST
import Lib.Scheduler.Environment
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.BehaviourManagement.CancellationRate as SCR
import qualified SharedLogic.BehaviourManagement.ConsequenceDispatcher as BehaviorDispatch
import qualified SharedLogic.BehaviourManagement.EventsWindow as EventsWindow
import SharedLogic.BehaviourManagement.IssueBreach (IssueBreachType (..))
import qualified SharedLogic.BehaviourManagement.IssueBreach as Fields
import qualified SharedLogic.BehaviourManagement.IssueBreachMitigation as IBM
import qualified SharedLogic.BehaviourManagement.Judge as Judge
import qualified SharedLogic.BehaviourManagement.RunRules as RunRules
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Flow as SFlags
import qualified SharedLogic.DriverPool as DP
import SharedLogic.External.LocationTrackingService.Types
import SharedLogic.Settlement (netTotalTaxInclusive)
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as BQ
import qualified Storage.Queries.BookingCancellationReason as BCRQ
import qualified Storage.Queries.DailyStats as SQDS
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverStats as DSQ
import qualified Storage.Queries.FareParameters as FPQ
import qualified Storage.Queries.FareParameters.FareParametersProgressiveDetails as FPPDQ
import qualified Storage.Queries.Person as SQP
import qualified Storage.Queries.Ride as RQ
import Tools.Error
import qualified Tools.EventTracking as ET
import qualified Tools.Fields as Fields
import Tools.MarketingEvents as TM
import Tools.Metrics (CoreMetrics)

driverScoreEventHandler :: (EsqDBFlow m r, EsqDBReplicaFlow m r, CacheFlow m r, HasLocationService m r, EncFlow m r, JobCreator r m, HasFlowEnv m r '["maxNotificationShards" ::: Int], Redis.HedisLTSFlowEnv r, HasShortDurationRetryCfg r c, HasKafkaProducer r, ClickhouseFlow m r) => Id DMOC.MerchantOperatingCity -> DST.DriverRideRequest -> m ()
driverScoreEventHandler merchantOpCityId payload = fork "DRIVER_SCORE_EVENT_HANDLER" do
  eventPayloadHandler merchantOpCityId payload

eventPayloadHandler :: (EsqDBFlow m r, EsqDBReplicaFlow m r, CacheFlow m r, EncFlow m r, CoreMetrics m, Redis.HedisLTSFlowEnv r, HasLocationService m r, MonadFlow m, JobCreator r m, HasFlowEnv m r '["maxNotificationShards" ::: Int], HasShortDurationRetryCfg r c, HasKafkaProducer r, ClickhouseFlow m r) => Id DMOC.MerchantOperatingCity -> DST.DriverRideRequest -> m ()
eventPayloadHandler _merchantOpCityId DST.OnDriverAcceptingSearchRequest {..} = do
  DP.removeSearchReqIdFromMap merchantId driverId searchReqId
  -- Quote-response counting (accept + reject) lives at the respond site
  -- (Domain.Action.UI.Driver); this handler only keeps pool bookkeeping.
  case response of
    SRD.Accept -> do
      -- withdraw the accepted request from every other batch driver's open-requests map
      -- (capacity bookkeeping; the old decrementTotalQuotesCount was an alias of this same call)
      forM_ restDriverIds $ \restDriverId ->
        DP.removeSearchReqIdFromMap merchantId restDriverId searchReqId
    -- Reject never reaches this handler (only the accept flow fires it); rejects are
    -- counted at the respond site (Domain.Action.UI.Driver).
    SRD.Reject -> pure ()
    SRD.Pulled -> pure ()
eventPayloadHandler merchantOpCityId DST.OnNewRideAssigned {..} = do
  windowSize <- SCR.getWindowSize merchantOpCityId
  void $ SCR.incrementAssignedCount driverId windowSize
  mbDriverStats <- B.runInReplica $ DSQ.findById (cast driverId)
  -- mbDriverStats <- DSQ.findById (cast driverId)
  void $ case mbDriverStats of
    Just driverStats -> incrementOrSetTotalRides driverId driverStats
    Nothing -> createDriverStat currency distanceUnit driverId
  -- ELIGIBLE_COUNT +1, and '0' (eligible) in the driver's cancellation events window next to it.
  DP.incrementTotalRidesCount merchantOpCityId driverId
  EventsWindow.recordEventsWindow LYT.CANCELLATION_RATE_BEHAVIOR merchantOpCityId driverId.getId BTT.ELIGIBLE_COUNT
eventPayloadHandler _merchantOpCityId DST.OnNewSearchRequestForDrivers {..} =
  -- Shared quote-response eligibility is NOT counted here: DP.incrementSrdSentCount (called
  -- when the request is actually sent to each driver) writes the bt: QUOTE_RESPONSE
  -- ELIGIBLE_COUNT series, and cancellation flows retro-decrement it via DP.decrementSrdSentCount.
  forM_ driverPool $ \dPoolRes -> DP.addSearchRequestInfoToCache searchReq.id searchReq.providerId (cast dPoolRes.driverPoolResult.driverId) validTill batchProcessTime
eventPayloadHandler merchantOpCityId DST.OnDriverCancellation {..} = do
  let driverId = driver.id
  merchantConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  when countsTowardCancellationRate $ do
    let windowSize = toInteger $ fromMaybe 7 merchantConfig.cancellationRateWindow
    void $ SCR.incrementCancelledCount driverId windowSize
  -- Count this cancellation BEFORE the ladder reads the counters. ELIGIBLE_COUNT already
  -- includes this ride (incremented at assignment), so incrementing ACTION_COUNT after the
  -- evaluation made every rung fire one offence late and understated the rate.
  -- The events window gets its '1' (offence) next to the counter, before the rules read it.
  when countsTowardCancellationCount $ do
    DP.incrementCancellationCount merchantOpCityId driverId
    EventsWindow.recordEventsWindow LYT.CANCELLATION_RATE_BEHAVIOR merchantOpCityId driverId.getId BTT.ACTION_COUNT
  driverInfo <- QDI.findById driverId >>= fromMaybeM DriverInfoNotFound
  -- DEPRECATED: the old extra-fare system. issueBreachMitigation is switched off (issueBreachMitigationEnabled),
  -- so this never blocks, even where transporter_config.issue_breach_config is set. Extra fare is now judged by
  -- the judge. To be removed in the clean-up PR.
  IBM.issueBreachMitigation EXTRA_FARE_MITIGATION merchantConfig driverInfo
  when (doCancellationRateBasedBlocking == Just True && not (driverInfo.onRide)) $ do
    -- Use behavior management framework for cancellation rate evaluation
    let windowSize = toInteger $ fromMaybe 7 merchantConfig.cancellationRateWindow
        counterConfig =
          BTT.CounterConfig
            { windowSizeDays = windowSize,
              counters = [BTT.ACTION_COUNT, BTT.ELIGIBLE_COUNT],
              periods =
                [ BTT.mkPeriodConfig "daily" 1,
                  BTT.mkPeriodConfig "weekly" 7
                ],
              hashTagEntityId = DP.rideCancellationCounterConfig.hashTagEntityId
            }
    eventTime <- getCurrentTime
    let actionEvent =
          BTT.ActionEvent
            { entityType = BTT.DRIVER,
              entityId = driverId.getId,
              actionType = "RIDE_CANCELLATION",
              merchantOperatingCityId = merchantOpCityId.getId,
              flowContext = A.object [],
              eventData =
                A.object
                  [ "validDriverCancellation" A..= countsTowardCancellationRate,
                    "onRide" A..= driverInfo.onRide
                  ],
              timestamp = eventTime
            }
        entityState = A.object []
        cooldownTags = ["CancellationRateDaily", "CancellationRateWeekly", "CancellationRateEvents"]
    localTime <- getLocalCurrentTime merchantConfig.timeDiffFromUtc
    -- TIME or EVENTS: the shared runner picks the version once and, for EVENTS, adds the
    -- driver's newest X events as counters.events.
    output <- RunRules.runBehaviourRules LYT.CANCELLATION_RATE_BEHAVIOR merchantOpCityId localTime counterConfig actionEvent entityState cooldownTags
    logInfo $ "CancellationRate behavior evaluation: consequences=" <> show (length output.consequences) <> ", communications=" <> show (length output.communications)
    let dispatchCtx =
          BehaviorDispatch.DispatchContext
            { merchantId = merchantId,
              merchantOperatingCityId = merchantOpCityId,
              counterConfig = Just counterConfig,
              actionEvent = Just actionEvent
            }
    dispatchOutcome <- BehaviorDispatch.handleConsequences dispatchCtx driverId output.consequences
    BehaviorDispatch.handleCommunications dispatchCtx driverId dispatchOutcome output.communications
  -- Legacy lifetime-rate block and driver-stats upkeep: driver-cancel behaviours only, so a
  -- rider-pressed at-fault cancel reaching this handler changes nothing outside the ladder.
  when cancelledByDriver $ do
    mbDriverStats <- B.runInReplica $ DSQ.findById (cast driverId)
    driverStats <- getDriverStats currency distanceUnit mbDriverStats driverId rideFare
    cancellationRateExceeded <- overallCancellationRate driverStats merchantConfig
    -- Guard overall block with cooldown check to prevent re-blocking during cooldown period
    dailyCooldownActive <- BT.isEntityInCooldown BTT.DRIVER driverId.getId "CancellationRateDaily"
    weeklyCooldownActive <- BT.isEntityInCooldown BTT.DRIVER driverId.getId "CancellationRateWeekly"
    -- A driver blocked by an Events ("last X events") rulebook isn't blocked again by this one.
    eventsCooldownActive <- BT.isEntityInCooldown BTT.DRIVER driverId.getId "CancellationRateEvents"
    let inCooldown = dailyCooldownActive || weeklyCooldownActive || eventsCooldownActive
    when (not inCooldown && driverStats.totalRidesAssigned > merchantConfig.minRidesToUnlist && cancellationRateExceeded) $ do
      logDebug $ "Blocking Driver: " <> driverId.getId
      void $
        SFlags.markBlockFlags (cast driverId) $
          SFlags.SimpleBlock
            SFlags.SimplePayload
              { SFlags.spModifier = Just "AUTOMATICALLY_BLOCKED_DUE_TO_CANCELLATIONS",
                SFlags.spMerchantId = merchantId,
                SFlags.spMerchantOperatingCityId = merchantOpCityId,
                SFlags.spBlockedBy = DTDBT.Application
              }
  where
    overallCancellationRate driverStats merchantConfig = do
      let rate = div ((fromMaybe 0 driverStats.ridesCancelled) * 100 :: Int) (nonZero driverStats.totalRidesAssigned :: Int)
          threshold = fromMaybe 65 $ merchantConfig.thresholdCancellationPercentageToUnlist
      logDebug $ "cancellationRate" <> show rate
      pure $ rate > threshold
    nonZero Nothing = 1
    nonZero (Just a)
      | a <= 0 = 1
      | otherwise = a
eventPayloadHandler merchantOpCityId DST.OnRideCompletion {..} = do
  -- Judge first, in its own fork: a ride end with offences pending schedules the judge
  -- (one Redis read, never throws), even if the stats work below throws or finds no stats.
  fork "JUDGE_RIDE_END_CHECK" $ Judge.scheduleJudgeIfPending driverId merchantOpCityId
  mbDriverStats <- B.runInReplica $ DSQ.findById (cast driverId) -- always be just because stats will be created at OnNewRideAssigned
  -- mbDriverStats <- DSQ.findById (cast driverId) -- always be just because stats will be created at OnNewRideAssigned
  updateDailyStats driverId merchantOpCityId ride fareParameter
  fork "track driver ride completed event" $
    ET.trackEvent merchantOpCityId $ ET.DriverRideCompleted driverId.getId ride.id.getId (show . DVV.castVehicleVariantToVehicleCategory <$> ride.vehicleVariant)
  whenJust mbDriverStats $ \driverStats -> do
    logDebug $ "total rides is :" <> show driverStats.totalRides
    when (driverStats.totalRides == 1) $ do
      driver <- SQP.findById driverId
      whenJust driver $ \driver' -> do
        let vehicleVariants = ride.vehicleVariant
        whenJust vehicleVariants $ \vehicleVariant' -> do
          let vehicleCategory = DVV.castVehicleVariantToVehicleCategory vehicleVariant'
          TM.notifyMarketingEvents driverId driver'.deviceToken (TM.FIRST_RIDE_COMPLETED) (Just vehicleCategory) (MerchantOperatingCityId merchantOpCityId) [TM.FIREBASE]
          fork "track driver first ride event" $
            ET.trackEvent merchantOpCityId $ ET.DriverFirstRideCompleted driverId.getId (Just (show vehicleCategory))
    (incrementTotalEarningsBy, incrementGrossEarningsBy, incrementBonusEarningsBy, incrementLateNightTripsCountBy, overallPickupCharges) <- do
      if isNotBackFilled driverStats
        then do
          allRides <- B.runInReplica $ RQ.findAllRidesByDriverId driverId
          -- allRides <- RQ.findAllRidesByDriverId driverId
          let completedRides = filter ((== DR.COMPLETED) . (.status)) allRides
              farePramIds = mapMaybe (.fareParametersId) completedRides
          totalEarnings <- sum <$> forM completedRides (\r -> (`rideNetEarnings` r) . join <$> forM r.fareParametersId (B.runInReplica . FPQ.findById))
          let totalGrossEarnings = sum (map (fromMaybe 0 . (.fare)) completedRides)
          driverSelectedFareEarnings <- B.runInReplica $ FPQ.findDriverSelectedFareEarnings farePramIds
          -- driverSelectedFareEarnings <- FPQ.findDriverSelectedFareEarnings farePramIds
          customerExtraFeeEarnings <- B.runInReplica $ FPQ.findCustomerExtraFees farePramIds
          -- customerExtraFeeEarnings <- FPQ.findCustomerExtraFees farePramIds
          let incrementBonusEarningsBy = driverSelectedFareEarnings + customerExtraFeeEarnings
          incrementLateNightTripsCountBy <- B.runInReplica $ FPQ.findAllLateNightRides farePramIds
          -- incrementLateNightTripsCountBy <- FPQ.findAllLateNightRides farePramIds
          deadKmFare <- B.runInReplica $ FPPDQ.findDeadKmFareEarnings farePramIds
          pure (totalEarnings, totalGrossEarnings, incrementBonusEarningsBy, incrementLateNightTripsCountBy, deadKmFare)
        else do
          mbBooking <- B.runInReplica $ BQ.findById ride.bookingId
          -- mbBooking <- BQ.findById ride.bookingId
          let incrementBonusEarningsBy = fromMaybe 0.0 $ (\booking' -> Just $ fromMaybe 0.0 booking'.fareParams.driverSelectedFare + fromMaybe 0.0 booking'.fareParams.customerExtraFee) =<< mbBooking
          incrementLateNightTripsCountBy <- isLateNightRide fareParameter
          pure (rideNetEarnings fareParameter ride, fromMaybe 0 ride.fare, incrementBonusEarningsBy, incrementLateNightTripsCountBy, 10)
    -- Esq.runNoTransaction $ do
    DSQ.incrementTotalEarningsAndBonusEarnedAndLateNightTrip (cast driverId) incrementTotalEarningsBy incrementGrossEarningsBy (incrementBonusEarningsBy + overallPickupCharges) incrementLateNightTripsCountBy

    -- for extra fare mitigation --
    -- DEPRECATED: the old extra-fare system. Its counter still runs, but issueBreachMitigation is switched off
    -- (issueBreachMitigationEnabled), so it never blocks, even where transporter_config.issue_breach_config is set.
    -- Extra fare is now counted in its events window and judged by the judge. To be removed in the clean-up PR.
    mbMerchantConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
    whenJust mbMerchantConfig $ \merchantConfig -> do
      let ibConfig = IBM.getIssueBreachConfig EXTRA_FARE_MITIGATION merchantConfig
      let allowedSTiers = ibConfig <&> (.ibAllowedServiceTiers)
      let isRideAllowedForCounting = maybe False (\allowedServiceTiers -> null allowedServiceTiers || booking.vehicleServiceTier `elem` allowedServiceTiers) allowedSTiers
      when isRideAllowedForCounting $
        whenJust ibConfig $ \config -> do
          IBM.incrementCompletedBookingCounterForIssueBreach EXTRA_FARE_MITIGATION ride.driverId (toInteger config.ibCountWindowSizeInDays)
      IBM.issueBreachMitigation EXTRA_FARE_MITIGATION merchantConfig driverInfo
  where
    isNotBackFilled :: DS.DriverStats -> Bool
    isNotBackFilled driverStats = driverStats.totalEarnings == 0.0 && driverStats.bonusEarned == 0.0 && driverStats.lateNightTrips == 0

    isLateNightRide :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Maybe FareParameters -> m Int
    isLateNightRide mbFareParam = pure . maybe 0 (const 1) $ (.nightShiftCharge) =<< mbFareParam

updateDailyStats :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Id DP.Person -> Id DMOC.MerchantOperatingCity -> DR.Ride -> Maybe FareParameters -> m ()
updateDailyStats driverId merchantOpCityId ride fareParameter = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let deadKmFares =
        ( \x -> case fareParametersDetails x of
            ProgressiveDetails det -> Just det.deadKmFare
            SlabDetails _ -> Nothing
            RentalDetails det -> Just det.deadKmFare
            InterCityDetails det -> Just (pickupCharge det)
            AmbulanceDetails _ -> Nothing
            SharedRouteDetails _ -> Nothing
        )
          =<< fareParameter
      rideDuration = maybe 0 (round . uncurry diffUTCTime) $ liftA2 (,) ride.tripEndTime ride.tripStartTime
  let localTime = addUTCTime (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc) (fromMaybe ride.createdAt ride.tripStartTime)
  ds <- SQDS.findByDriverIdAndDate driverId (utctDay localTime)
  case ds of
    Nothing -> do
      id <- generateGUIDText
      now <- getCurrentTime
      let dailyStatsOfDriver' =
            DDS.DailyStats
              { id = id,
                driverId = driverId,
                totalEarnings = rideNetEarnings fareParameter ride,
                totalGrossEarnings = fromMaybe 0 ride.fare,
                numRides = 1,
                totalDistance = fromMaybe 0 ride.chargeableDistance,
                merchantLocalDate = utctDay localTime,
                currency = ride.currency,
                distanceUnit = ride.distanceUnit,
                activatedValidRides = 0,
                referralEarnings = 0.0,
                referralCounts = 0,
                d2dReferralEarnings = 0.0,
                d2dReferralCounts = 0,
                d2dActivatedValidRides = 0,
                payoutStatus = DDS.Initialized,
                payoutOrderId = Nothing,
                payoutOrderStatus = Nothing,
                tollCharges = fromMaybe 0.0 ride.tollCharges,
                bonusEarnings = fromMaybe 0.0 (fareParameter >>= (.driverSelectedFare)) + fromMaybe 0.0 (fareParameter >>= (.customerExtraFee)) + fromMaybe 0.0 deadKmFares,
                createdAt = now,
                updatedAt = now,
                cancellationCharges = 0.0,
                tipAmount = 0.0,
                totalRideTime = rideDuration,
                numDriversOnboarded = 0,
                numFleetsOnboarded = 0,
                merchantId = DR.merchantId ride,
                merchantOperatingCityId = Just merchantOpCityId,
                onlineDuration = Nothing
              }
      SQDS.create dailyStatsOfDriver'
    Just dailyStats -> do
      let totalEarnings = dailyStats.totalEarnings + rideNetEarnings fareParameter ride
          totalGrossEarnings = dailyStats.totalGrossEarnings + fromMaybe 0 ride.fare
          numRides = dailyStats.numRides + 1
          totalDistance = dailyStats.totalDistance + fromMaybe 0 ride.chargeableDistance
          merchantLocalDate = utctDay localTime
          tollCharges = dailyStats.tollCharges + fromMaybe 0.0 ride.tollCharges
          bonusEarnings = dailyStats.bonusEarnings + fromMaybe 0.0 (fareParameter >>= (.driverSelectedFare)) + fromMaybe 0.0 (fareParameter >>= (.customerExtraFee)) + fromMaybe 0.0 deadKmFares
          totalRideDuration = dailyStats.totalRideTime + rideDuration
      SQDS.updateByDriverId totalEarnings totalGrossEarnings numRides totalDistance tollCharges bonusEarnings totalRideDuration driverId merchantLocalDate

rideNetEarnings :: Maybe FareParameters -> DR.Ride -> HighPrecMoney
rideNetEarnings mbFareParams ride =
  netTotalTaxInclusive taxRegime (Just (fromMaybe 0 ride.commission + fromMaybe 0 ride.cancellationDuesCommission)) ride.paymentCharge (ride.paymentChargeBearer >>= (readMaybe . T.unpack)) (maybe 0 componentTax mbFareParams) (fromMaybe 0 ride.fare - customerCharge)
  where
    taxRegime = if maybe False (fromMaybe False . (.isVatTaxType)) mbFareParams then Tax.VAT else Tax.GST
    componentTax fp = sum (map (fromMaybe 0) ([fp.govtCharges, fp.tollFareTax, fp.cancellationDuesTax] <> if SL.edcCollectsParking fp.fareSettlementType then [] else [fp.parkingChargeTax, fp.airportEntryFeeTax]))
    customerCharge = if (ride.paymentChargeBearer >>= (readMaybe . T.unpack)) == Just PAYMENT_CUSTOMER then fromMaybe 0 ride.paymentCharge else 0

createDriverStat :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Currency -> DistanceUnit -> Id DP.Person -> m DS.DriverStats
createDriverStat currency distanceUnit driverId = do
  now <- getCurrentTime
  allRides <- B.runInReplica $ RQ.findAllRidesByDriverId driverId
  -- allRides <- RQ.findAllRidesByDriverId driverId
  let completedRides = filter ((== DR.COMPLETED) . (.status)) allRides
      farePramIds = mapMaybe (.fareParametersId) completedRides
  cancelledRidesCount <- B.runInReplica $ BCRQ.findAllCancelledByDriverId driverId
  lateNightTripsCount <- B.runInReplica $ FPQ.findAllLateNightRides farePramIds
  cancelledBookingIdsByDriver <- B.runInReplica $ BCRQ.findAllBookingIdsCancelledByDriverId driverId
  missedEarnings <- B.runInReplica $ BQ.findFareForCancelledBookings cancelledBookingIdsByDriver
  driverSelectedFare <- B.runInReplica $ FPQ.findDriverSelectedFareEarnings farePramIds
  deadKmFare <- B.runInReplica $ FPPDQ.findDeadKmFareEarnings farePramIds
  customerExtraFee <- B.runInReplica $ FPQ.findCustomerExtraFees farePramIds
  totalEarnings <- sum <$> forM completedRides (\r -> (`rideNetEarnings` r) . join <$> forM r.fareParametersId (B.runInReplica . FPQ.findById))
  let driverStat =
        DS.DriverStats
          { driverId = cast driverId,
            idleSince = now,
            totalRides = length completedRides,
            totalEarnings = totalEarnings,
            totalGrossEarnings = sum (map (fromMaybe 0 . (.fare)) completedRides),
            bonusEarned = driverSelectedFare + customerExtraFee + deadKmFare,
            lateNightTrips = lateNightTripsCount,
            earningsMissed = missedEarnings,
            totalDistance = highPrecMetersToMeters . sum $ map (.traveledDistance) allRides,
            ridesCancelled = Just cancelledRidesCount,
            totalRidesAssigned = Just $ length allRides,
            coinCovertedToCashLeft = 0.0,
            totalCoinsConvertedCash = 0.0,
            currency,
            distanceUnit,
            favRiderCount = 0,
            rating = Nothing,
            totalRatings = Just 0,
            totalRatingScore = Just 0,
            isValidRating = Just False,
            totalPayoutEarnings = 0.0,
            totalIncentiveJourneyEarnings = 0.0,
            totalTipAmount = sum (map (fromMaybe 0 . (.tipAmount)) completedRides),
            totalPayoutAmountPaid = Nothing,
            totalValidActivatedRides = 0,
            totalReferralCounts = 0,
            d2cReferralCount = 0,
            d2dReferralCount = 0,
            validDriverCancellationTagCount = 0,
            validCustomerCancellationTagCount = 0,
            validCancellationTagsStatsStartDate = Just now,
            updatedAt = now,
            numDriversOnboarded = 0,
            numFleetsOnboarded = 0,
            safetyPlusEarnings = 0.0,
            safetyPlusRideCount = 0,
            onlineDuration = Seconds 0,
            blacklistCoinEvents = Nothing,
            coinsConvertedToDirectPayoutCash = 0.0
          }
  _ <- DSQ.create driverStat
  pure driverStat

incrementOrSetTotalRides :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Id DP.Person -> DS.DriverStats -> m DS.DriverStats
incrementOrSetTotalRides driverId driverStats = do
  incrementTotaRidesBy <-
    maybe
      ( do
          allRides <- B.runInReplica $ RQ.findAllRidesByDriverId driverId
          -- allRides <- RQ.findAllRidesByDriverId driverId
          pure $ length allRides
      )
      (\_ -> pure 1)
      driverStats.totalRidesAssigned
  _ <- DSQ.incrementTotalRidesAssigned (cast driverId) incrementTotaRidesBy
  pure $ driverStats {DS.totalRidesAssigned = Just $ fromMaybe 0 driverStats.totalRidesAssigned + incrementTotaRidesBy}

getDriverStats :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Currency -> DistanceUnit -> Maybe DS.DriverStats -> Id DP.Person -> Maybe HighPrecMoney -> m DS.DriverStats
getDriverStats currency distanceUnit Nothing driverId _ = createDriverStat currency distanceUnit driverId
getDriverStats _currency _distanceUnit (Just driverStats) driverId rideFare = do
  updatedTotalRideCount <- getTotalRideCount
  cancelledCount <-
    case driverStats.ridesCancelled of
      Nothing -> B.runInReplica $ BCRQ.findAllCancelledByDriverId driverId
      Just cancelledCount -> pure $ cancelledCount + 1
  earningMissed <-
    case driverStats.earningsMissed of
      0.0 -> do
        cancelledBookingIdsByDriver <- B.runInReplica $ BCRQ.findAllBookingIdsCancelledByDriverId driverId
        -- cancelledBookingIdsByDriver <- BCRQ.findAllBookingIdsCancelledByDriverId driverId
        B.runInReplica $ BQ.findFareForCancelledBookings cancelledBookingIdsByDriver
      -- BQ.findFareForCancelledBookings cancelledBookingIdsByDriver
      _ -> pure $ driverStats.earningsMissed + fromMaybe 0.0 rideFare
  -- Esq.runNoTransaction $ DSQ.setDriverStats (cast driverId) updatedTotalRideCount cancelledCount earningMissed
  DSQ.setDriverStats (cast driverId) updatedTotalRideCount cancelledCount earningMissed
  pure $ driverStats {DS.ridesCancelled = Just cancelledCount, DS.earningsMissed = earningMissed}
  where
    getTotalRideCount = do
      maybe
        ( do
            allRides <- B.runInReplica $ RQ.findAllRidesByDriverId driverId
            -- allRides <- RQ.findAllRidesByDriverId driverId
            pure $ length allRides
        )
        (\_ -> pure 0)
        driverStats.totalRidesAssigned
