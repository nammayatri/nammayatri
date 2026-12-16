{-# OPTIONS_GHC -Wwarn=x-partial #-}

module Lib.JourneyModule.Base where

import qualified API.Types.UI.FRFSTicketService as APITypes
import qualified API.Types.UI.MultimodalConfirm as APITypes
import qualified BecknV2.FRFS.Enums as Spec
import qualified BecknV2.OnDemand.Enums as BecknSpec
import qualified BecknV2.OnDemand.Enums as Enums
import Control.Monad.Extra (mapMaybeM)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Domain.Action.UI.EditLocation as DEditLocation
import qualified Domain.Action.UI.Location as DLoc
import Domain.Action.UI.Ride as DRide
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingStatus as DTaxiBooking
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.CancellationReason as SCR
import qualified Domain.Types.Estimate as DEstimate
import qualified Domain.Types.EstimateStatus as DTaxiEstimate
import Domain.Types.Extra.Ride as DRide
import qualified Domain.Types.FRFSQuote as DFRFSQuote
import qualified Domain.Types.FRFSQuoteCategory as Fields
import Domain.Types.FRFSQuoteCategoryType
import Domain.Types.FRFSRouteDetails
import qualified Domain.Types.FRFSSearch as Fields
import qualified Domain.Types.FRFSTicket as DFRFSTicket
import qualified Domain.Types.FRFSTicketBooking as DFRFSBooking
import qualified Domain.Types.FRFSTicketBookingPayment as DFRFSTicketBookingPayment
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSBooking
import qualified Domain.Types.FRFSTicketStatus as DFRFSTicket
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Journey as DJourney
import qualified Domain.Types.JourneyLeg as DJourneyLeg
import qualified Domain.Types.JourneyLegMapping as DJLM
import qualified Domain.Types.Location as DLocation
import qualified Domain.Types.LocationAddress as LA
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.MultimodalPreferences as DMP
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.PurchasedPassPayment as Fields
import qualified Domain.Types.Ride as Fields
import qualified Domain.Types.RideStatus as DTaxiRide
import qualified Domain.Types.RiderConfig
import qualified Domain.Types.RouteDetails as DRouteDetails
import qualified Domain.Types.SearchRequest as Fields
import qualified Domain.Types.Trip as DTrip
import Domain.Utils (mapConcurrentlyInChunks, runConcurrentlyInChunks)
import Environment
import EulerHS.Prelude hiding (id, state)
import Kernel.External.Maps.Google.MapsClient.Types as Maps
import Kernel.External.Maps.Types
import qualified Kernel.External.MultiModal.Interface as KMultiModal
import Kernel.External.MultiModal.Interface.Types as MultiModalTypes
import qualified Kernel.External.MultiModal.Interface.Types as MultiModalLeg (MultiModalLeg (..))
import qualified Kernel.External.MultiModal.Interface.Types as MultiModalRoute (MultiModalRoute (..))
import Kernel.External.Types (ServiceFlow)
import qualified Kernel.Prelude as KP
import Kernel.Storage.Clickhouse.Config
import qualified Kernel.Storage.ClickhouseV2 as CHV2
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import qualified Kernel.Types.Common as Common
import Kernel.Types.Distance
import Kernel.Types.Error
import Kernel.Types.Flow
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.JourneyLeg.Bus ()
import qualified Lib.JourneyLeg.Common.FRFS as CFRFS
import qualified Lib.JourneyLeg.Interface as JLI
import Lib.JourneyLeg.Metro ()
import Lib.JourneyLeg.Subway ()
import Lib.JourneyLeg.Taxi ()
import qualified Lib.JourneyLeg.Types as JL
import Lib.JourneyLeg.Types.Bus
import Lib.JourneyLeg.Types.Metro
import Lib.JourneyLeg.Types.Subway
import Lib.JourneyLeg.Types.Taxi
import Lib.JourneyLeg.Types.Walk
import Lib.JourneyLeg.Walk ()
import Lib.JourneyModule.Location
import qualified Lib.JourneyModule.State.Types as JMState
import qualified Lib.JourneyModule.State.Utils as JMStateUtils
import qualified Lib.JourneyModule.Types as JL
import Lib.JourneyModule.Utils
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import Lib.Queries.SpecialLocation as QSpecialLocation
import qualified Lib.Types.GateInfoExtra as GD
import qualified SharedLogic.FRFSPassConfirm as FRFSPassConfirm
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import SharedLogic.Offer as SOffer
import qualified SharedLogic.OnePass as OnePass
import SharedLogic.Search
import Storage.Beam.SpecialZone ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as QMerchOpCity
import qualified Storage.CachedQueries.Merchant.MultiModalBus as CQMMB
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.FRFSQuote as QFRFSQuote
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory
import qualified Storage.Queries.FRFSSearch as QFRFSSearch
import qualified Storage.Queries.FRFSTicket as QFRFSTicket
import qualified Storage.Queries.FRFSTicketBooking as QTBooking
import qualified Storage.Queries.FRFSTicketBookingPayment as QFRFSTicketBookingPayment
import qualified Storage.Queries.Journey as QJourney
import qualified Storage.Queries.JourneyExtra as QJourneyExtra
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Storage.Queries.JourneyLegMapping as QJourneyLegMapping
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RouteDetails as QRouteDetails
import qualified Storage.Queries.SearchRequest as QSearchRequest
import Tools.Error
import Tools.Maps as Maps
import qualified Tools.MultiModal as TMultiModal

filterTransitRoutes :: (CoreMetrics m, MonadFlow m, MonadReader r m, CacheFlow m r, EsqDBFlow m r, Hedis.HedisLTSFlowEnv r, HasShortDurationRetryCfg r c) => Domain.Types.RiderConfig.RiderConfig -> [MultiModalRoute] -> m [MultiModalRoute]
filterTransitRoutes riderConfig = filterM keepRoute
  where
    keepRoute route
      | riderConfig.enableBusFiltering == Just True = filterBusRoutes (filter (\leg -> leg.mode == MultiModalTypes.Bus) route.legs)
      | otherwise = return True

    filterBusRoutes :: (CoreMetrics m, MonadFlow m, MonadReader r m, CacheFlow m r, EsqDBFlow m r, Hedis.HedisLTSFlowEnv r, HasShortDurationRetryCfg r c) => [MultiModalLeg] -> m Bool
    filterBusRoutes busLegs = do
      if null busLegs
        then return True
        else do
          busLegsValid <- forM busLegs $ \leg -> do
            case (leg.fromDepartureTime, leg.fromStopDetails >>= (.stopCode), leg.fromStopDetails >>= (.gtfsId)) of
              (Just departureTime, Just stopCode, Just routeId) -> do
                let buffer = 300 -- TODO: MOVE TO CONFIG.
                let departureTimeWithBuffer = buffer `addUTCTime` departureTime
                integratedBppConfig <- SIBC.findBusIntegratedBPPConfig riderConfig.merchantOperatingCityId Enums.BUS DIBC.MULTIMODAL
                routeWithBuses <- CQMMB.getRoutesBuses routeId integratedBppConfig
                -- Resolved once per leg, not per bus: bus ETAs are keyed by the platform a bus
                -- calls at, so a station code only matches through the platforms under it.
                equivalentStopCodes <- OTPRest.getEquivalentStopCodes stopCode integratedBppConfig

                -- Check if the bus has an ETA for this stop
                return $
                  any
                    ( \bus -> do
                        -- vehicleRouteMapping <- QVehicleRouteMapping.findByVehicleNumber bus.vehicleNo
                        let busStopETA = find (\eta -> eta.stopCode `elem` equivalentStopCodes) (fromMaybe [] bus.busData.eta_data)
                        case busStopETA of
                          Just eta -> eta.arrivalTime > departureTimeWithBuffer
                          Nothing -> False
                    )
                    routeWithBuses.buses
              _ -> return False

          return (all (\x -> x) busLegsValid)

init ::
  JL.GetFareFlow m r =>
  Fields.SearchRequest ->
  Domain.Types.RiderConfig.RiderConfig ->
  JL.JourneyInitData ->
  APITypes.MultimodalUserPreferences ->
  [Spec.ServiceTierType] ->
  [DFRFSQuote.FRFSQuoteType] ->
  Bool ->
  m (Maybe (DJourney.Journey, [DJourneyLeg.JourneyLeg]))
init searchReq riderConfig journeyReq userPreferences blacklistedServiceTiers blacklistedFareQuoteTypes deferFares = do
  journeyId <- Common.generateGUID
  let fromLocation = searchReq.fromLocation
  let toLocation = searchReq.toLocation
  let legsWithContext = zip3 (Nothing : map Just journeyReq.legs) journeyReq.legs (map Just (KP.tail journeyReq.legs) ++ [Nothing])
  legsAndFares <-
    mapConcurrentlyInChunks
      (length legsWithContext)
      "JM.init:getFare"
      ( \(idx, (mbPrev, leg, mbNext)) -> do
          let travelMode = legTripMode (straightLineDistance leg) journeyReq.maximumWalkDistance leg
          legFare@(_, mbTotalLegFare) <-
            if deferFares
              then pure (False, Nothing)
              else measureLatency (JLI.getFare leg.fromArrivalTime journeyReq.personId journeyReq.merchantId journeyReq.merchantOperatingCityId journeyReq.routeLiveInfo leg travelMode (Just journeyReq.parentSearchId.getId) blacklistedServiceTiers blacklistedFareQuoteTypes journeyReq.isSingleMode journeyReq.userPreferredServiceTier) ("multimodal getFare " <> show travelMode)
          let onboardedSingleModeVehicle =
                if DTrip.isFrfsTransitMode travelMode
                  then
                    journeyReq.routeLiveInfo <&> \liveInfo ->
                      JL.FinalBoardedBusData
                        { busNumber = Just liveInfo.vehicleNumber,
                          depotNo = liveInfo.depot,
                          waybillId = liveInfo.waybillId,
                          scheduleNo = liveInfo.scheduleNo,
                          updateSource = Just DJourneyLeg.UserSpotBooked,
                          serviceTierType = Just liveInfo.serviceType,
                          busConductorId = liveInfo.busConductorId,
                          busDriverId = liveInfo.busDriverId,
                          busTagNumber = liveInfo.busTagNumber,
                          busVehicleVariant = liveInfo.busVehicleVariant
                        }
                  else Nothing
          journeyLeg <- measureLatency (JL.mkJourneyLeg idx (mbPrev, leg, mbNext) fromLocation toLocation journeyReq.merchantId journeyReq.merchantOperatingCityId journeyId journeyReq.parentSearchId journeyReq.maximumWalkDistance mbTotalLegFare Nothing onboardedSingleModeVehicle ((.serviceType) <$> journeyReq.routeLiveInfo) journeyReq.busLocationData (if busEquivalent travelMode == DTrip.Bus then journeyReq.userPreferredServiceTier else Nothing)) "JM.init mkJourneyLeg"
          return (legFare, journeyLeg)
      )
      (zip [0 :: Int ..] legsWithContext)

  let journeyFareLegs@(mbTotalFares, journeyLeg) = unzip legsAndFares
  logDebug $ "[Multimodal - Legs] : Is Multimodal Testing => " <> show riderConfig.multimodalTesting <> ", " <> show journeyFareLegs
  if not riderConfig.multimodalTesting && any (\(isFareMandatory, mbLegFare) -> isFareMandatory && isNothing mbLegFare) mbTotalFares
    then do return Nothing
    else do
      let legRowWrites = concatMap QJourneyLeg.createSteps journeyLeg
      measureLatency (runConcurrentlyInChunks (length legRowWrites) "JM.init:createLegRows" legRowWrites) "QJourneyLeg.create all legs"
      hasUserPreferredTransitTypesFlag <- hasUserPreferredTransitTypes journeyLeg userPreferences
      hasUserPreferredTransitModesFlag <- hasUserPreferredTransitModes journeyLeg userPreferences
      builtJourney <- JL.mkJourney journeyReq.isSingleMode searchReq.riderId journeyReq.startTime journeyReq.endTime journeyReq.estimatedDistance journeyReq.estimatedDuration journeyId journeyReq.parentSearchId journeyReq.merchantId journeyReq.merchantOperatingCityId journeyReq.legs journeyReq.maximumWalkDistance (searchReq.recentLocationId) journeyReq.relevanceScore hasUserPreferredTransitTypesFlag hasUserPreferredTransitModesFlag fromLocation toLocation
      let journey = if deferFares then builtJourney {DJourney.hasPreferredServiceTier = Nothing} else builtJourney
      when deferFares $ do
        Redis.setExp
          (journeysFirstPricingInputKey journeyId)
          JL.JourneyPricingInput
            { journeyInitData = journeyReq,
              journeyLegIds = map (.id) journeyLeg,
              busTransitTypes = userPreferences.busTransitTypes,
              subwayTransitTypes = userPreferences.subwayTransitTypes,
              blacklistedServiceTiers = blacklistedServiceTiers,
              blacklistedFareQuoteTypes = blacklistedFareQuoteTypes
            }
          journeysFirstStateExpiry
        setJourneysFirstFareState journeyReq.parentSearchId journeyId (JL.JourneyFareState JL.FARE_PENDING False [])
      measureLatency (withTryCatch "JM.init QJourney.create" (QJourney.create journey)) "JM.init QJourney.create" >>= \case
        Right () -> pure ()
        Left err -> do
          when deferFares $ do
            Redis.hDel (journeysFirstFareStateKey journeyReq.parentSearchId) [journeyId.getId]
            Redis.del (journeysFirstPricingInputKey journeyId)
          throwM err
      logDebug $ "journey for multi-modal: " <> show journey
      return $ Just (journey, journeyLeg)
  where
    straightLineDistance leg = highPrecMetersToMeters $ distanceBetweenInMeters (LatLong leg.startLocation.latLng.latitude leg.startLocation.latLng.longitude) (LatLong leg.endLocation.latLng.latitude leg.endLocation.latLng.longitude)
    hasUserPreferredTransitTypes legs userPrefs = return (legsMatchPreferredTransitTypes userPrefs.busTransitTypes userPrefs.subwayTransitTypes legs)
    hasUserPreferredTransitModes legs userPrefs = do
      return (all (\leg -> any (`elem` userPrefs.allowedTransitModes) [leg.mode, busEquivalent leg.mode]) legs)

getJourney :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DJourney.Journey -> m DJourney.Journey
getJourney id = QJourney.findByPrimaryKey id >>= fromMaybeM (JourneyNotFound id.getId)

legsMatchPreferredTransitTypes :: Maybe [Spec.ServiceTierType] -> Maybe [Spec.ServiceTierType] -> [DJourneyLeg.JourneyLeg] -> Bool
legsMatchPreferredTransitTypes busTransitTypes subwayTransitTypes legs =
  all checkLeg (filter (\leg -> busEquivalent leg.mode `elem` [DTrip.Bus, DTrip.Subway]) legs)
  where
    checkLeg :: DJourneyLeg.JourneyLeg -> Bool
    checkLeg leg =
      case busEquivalent leg.mode of
        DTrip.Bus -> checkTransitType busTransitTypes leg.liveVehicleAvailableServiceTypes
        DTrip.Subway -> checkTransitType subwayTransitTypes leg.liveVehicleAvailableServiceTypes
        _ -> True
    checkTransitType :: Maybe [Spec.ServiceTierType] -> Maybe [Spec.ServiceTierType] -> Bool
    checkTransitType userPreferredServiceTiers availableServiceTiers =
      case userPreferredServiceTiers of
        Nothing -> True
        Just preferred ->
          case availableServiceTiers of
            Nothing -> False
            Just types -> any (`elem` preferred) types

journeysFirstStateExpiry :: Redis.ExpirationTime
journeysFirstStateExpiry = 21600

journeysFirstPricingLockExpiry :: Redis.ExpirationTime
journeysFirstPricingLockExpiry = 30

journeysFirstRoutesPendingExpiry :: Redis.ExpirationTime
journeysFirstRoutesPendingExpiry = 120

journeysFirstPricingWait :: KP.NominalDiffTime
journeysFirstPricingWait = 20

journeysFirstStuckAfter :: KP.NominalDiffTime
journeysFirstStuckAfter = 15

journeysFirstFareStateKey :: Id Fields.SearchRequest -> Text
journeysFirstFareStateKey searchId = "multimodal:journeysFirst:fareState:" <> searchId.getId

journeysFirstPricingInputKey :: Id DJourney.Journey -> Text
journeysFirstPricingInputKey journeyId = "multimodal:journeysFirst:pricingInput:" <> journeyId.getId

journeysFirstPricingLockKey :: Id DJourney.Journey -> Text
journeysFirstPricingLockKey journeyId = "multimodal:journeysFirst:pricingLock:" <> journeyId.getId

journeysFirstRoutesPendingKey :: Id Fields.SearchRequest -> Text
journeysFirstRoutesPendingKey searchId = "multimodal:journeysFirst:routesPending:" <> searchId.getId

setJourneysFirstRoutesPending :: JL.GetFareFlow m r => Id Fields.SearchRequest -> m ()
setJourneysFirstRoutesPending searchId = Redis.setExp (journeysFirstRoutesPendingKey searchId) True journeysFirstRoutesPendingExpiry

completeJourneysFirstRoutes :: JL.GetFareFlow m r => Id Fields.SearchRequest -> m ()
completeJourneysFirstRoutes searchId = do
  Redis.del (journeysFirstRoutesPendingKey searchId)
  markJourneysFirstAllLoadedIfPriced searchId

setJourneysFirstFareState :: JL.GetFareFlow m r => Id Fields.SearchRequest -> Id DJourney.Journey -> JL.JourneyFareState -> m ()
setJourneysFirstFareState searchId journeyId fareState = Redis.hSetExp (journeysFirstFareStateKey searchId) journeyId.getId fareState journeysFirstStateExpiry

getJourneysFirstFareStates :: JL.GetFareFlow m r => Id Fields.SearchRequest -> m [(Text, JL.JourneyFareState)]
getJourneysFirstFareStates searchId = Redis.hGetAll (journeysFirstFareStateKey searchId)

getJourneysFirstFareState :: JL.GetFareFlow m r => Id Fields.SearchRequest -> Id DJourney.Journey -> m (Maybe JL.JourneyFareState)
getJourneysFirstFareState searchId journeyId = Redis.hGet (journeysFirstFareStateKey searchId) journeyId.getId

priceJourneysFirstJourney :: JL.GetFareFlow m r => Id Fields.SearchRequest -> Id DJourney.Journey -> m ()
priceJourneysFirstJourney searchId journeyId = do
  gotLock <- Redis.tryLockRedis (journeysFirstPricingLockKey journeyId) journeysFirstPricingLockExpiry
  when gotLock $ do
    result <- withTryCatch "journeysFirst:priceJourney" (priceJourneysFirstJourneyUnderLock searchId journeyId)
    Redis.unlockRedis (journeysFirstPricingLockKey journeyId)
    case result of
      Left err -> logError $ "journeysFirst pricing failed for journey " <> journeyId.getId <> ": " <> show err
      Right () -> pure ()

priceJourneysFirstJourneyUnderLock :: JL.GetFareFlow m r => Id Fields.SearchRequest -> Id DJourney.Journey -> m ()
priceJourneysFirstJourneyUnderLock searchId journeyId = do
  mbFareState <- getJourneysFirstFareState searchId journeyId
  whenJust mbFareState $ \fareState ->
    when (fareState.fareStatus == JL.FARE_PENDING) $ do
      (newStatus, notAvailableLegIds) <-
        computeFares >>= \case
          Right fareResult -> pure fareResult
          Left err -> do
            logError $ "journeysFirst fares failed for journey " <> journeyId.getId <> ", retrying: " <> show err
            computeFares >>= \case
              Right fareResult -> pure fareResult
              Left retryErr -> do
                logError $ "journeysFirst fares failed again for journey " <> journeyId.getId <> ": " <> show retryErr
                legs <- QJourneyLeg.getJourneyLegs journeyId
                pure (JL.FARE_UNAVAILABLE, map (.id) (filter (\leg -> leg.mode /= DTrip.Walk) legs))
      setJourneysFirstFareState searchId journeyId (JL.JourneyFareState newStatus fareState.keepVisible notAvailableLegIds)
      Redis.del (journeysFirstPricingInputKey journeyId)
      markJourneysFirstAllLoadedIfPriced searchId
  where
    computeFares =
      withTryCatch "journeysFirst:computeFares" $ do
        input <- Redis.get (journeysFirstPricingInputKey journeyId) >>= fromMaybeM (InternalError ("journeysFirst pricing input missing for journey " <> journeyId.getId))
        measureLatency (computeJourneysFirstFares journeyId input) "journeysFirst computeFares"

computeJourneysFirstFares :: JL.GetFareFlow m r => Id DJourney.Journey -> JL.JourneyPricingInput -> m (JL.JourneyFareStatus, [Id DJourneyLeg.JourneyLeg])
computeJourneysFirstFares journeyId input = do
  let journeyReq = input.journeyInitData
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = journeyReq.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist journeyReq.merchantOperatingCityId.getId)
  legFares <-
    mapConcurrentlyInChunks
      (length journeyReq.legs)
      "JM.journeysFirst:getFare"
      ( \(leg, legId) -> do
          let travelMode = legTripMode (journeysFirstStraightLineDistance leg) journeyReq.maximumWalkDistance leg
              fetchLegFare = measureLatency (JLI.getFare leg.fromArrivalTime journeyReq.personId journeyReq.merchantId journeyReq.merchantOperatingCityId journeyReq.routeLiveInfo leg travelMode (Just journeyReq.parentSearchId.getId) input.blacklistedServiceTiers input.blacklistedFareQuoteTypes journeyReq.isSingleMode journeyReq.userPreferredServiceTier) ("multimodal getFare " <> show travelMode)
          legFare <-
            withTryCatch "journeysFirst:getFare" fetchLegFare >>= \case
              Right fare -> pure fare
              Left err -> do
                logError $ "journeysFirst getFare failed for leg " <> legId.getId <> ", retrying: " <> show err
                withTryCatch "journeysFirst:getFareRetry" fetchLegFare >>= \case
                  Right fare -> pure fare
                  Left retryErr -> do
                    logError $ "journeysFirst getFare failed again for leg " <> legId.getId <> ": " <> show retryErr
                    pure (True, Nothing)
          return (legId, legFare)
      )
      (zip journeyReq.legs input.journeyLegIds)
  forM_ legFares $ \(legId, (_, mbLegFare)) ->
    whenJust mbLegFare $ \legFare -> do
      QJourneyLeg.updateEstimatedFaresAndServiceTypes (Just legFare.estimatedMinFare) (Just legFare.estimatedMaxFare) legFare.liveVehicleAvailableServiceTypes legId
      let tierRoutes = maybe [] (concatMap (.availableRoutesInfo)) legFare.possibleRoutes
      unless (null tierRoutes) $
        QRouteDetails.updateAlternateShortNamesAndRouteIds (List.nub (map (.shortName) tierRoutes)) (Just (List.nub (map (.routeCode) tierRoutes))) legId.getId
  pricedLegs <- QJourneyLeg.getJourneyLegs journeyId
  QJourney.updateHasPreferredServiceTier (Just (legsMatchPreferredTransitTypes input.busTransitTypes input.subwayTransitTypes pricedLegs)) journeyId
  let missingFareLegIds = [legId | (legId, (isFareMandatory, Nothing)) <- legFares, isFareMandatory]
  return $
    if not riderConfig.multimodalTesting && not (null missingFareLegIds)
      then (JL.FARE_UNAVAILABLE, missingFareLegIds)
      else (JL.FARE_READY, [])

journeysFirstStraightLineDistance :: MultiModalLeg -> Meters
journeysFirstStraightLineDistance leg = highPrecMetersToMeters $ distanceBetweenInMeters (LatLong leg.startLocation.latLng.latitude leg.startLocation.latLng.longitude) (LatLong leg.endLocation.latLng.latitude leg.endLocation.latLng.longitude)

markJourneysFirstAllLoadedIfPriced :: JL.GetFareFlow m r => Id Fields.SearchRequest -> m ()
markJourneysFirstAllLoadedIfPriced searchId = do
  routesPending :: Maybe Bool <- Redis.get (journeysFirstRoutesPendingKey searchId)
  when (isNothing routesPending) $ do
    fareStates <- getJourneysFirstFareStates searchId
    unless (any (\(_, fareState) -> fareState.fareStatus == JL.FARE_PENDING) fareStates) $
      QSearchRequest.updateAllJourneysLoaded (Just True) searchId

ensureJourneysFirstJourneyPriced :: JL.GetFareFlow m r => DJourney.Journey -> m (Maybe JL.JourneyFareState)
ensureJourneysFirstJourneyPriced journey = do
  let searchId = Id journey.searchRequestId
  mbFareState <- getJourneysFirstFareState searchId journey.id
  mbSettledFareState <- case mbFareState of
    Just fareState
      | fareState.fareStatus == JL.FARE_PENDING -> do
        priceJourneysFirstJourney searchId journey.id
        now <- getCurrentTime
        waitForJourneysFirstPricing searchId journey.id (addUTCTime journeysFirstPricingWait now)
    _ -> return mbFareState
  forM mbSettledFareState $ \fareState ->
    if fareState.keepVisible
      then pure fareState
      else do
        let visibleFareState = fareState {JL.keepVisible = True}
        setJourneysFirstFareState searchId journey.id visibleFareState
        pure visibleFareState

waitForJourneysFirstPricing :: JL.GetFareFlow m r => Id Fields.SearchRequest -> Id DJourney.Journey -> UTCTime -> m (Maybe JL.JourneyFareState)
waitForJourneysFirstPricing searchId journeyId deadline = do
  mbFareState <- getJourneysFirstFareState searchId journeyId
  case mbFareState of
    Just fareState
      | fareState.fareStatus == JL.FARE_PENDING -> do
        now <- getCurrentTime
        if now >= deadline
          then throwError (JourneyFarePending journeyId.getId)
          else do
            threadDelayMilliSec 200
            waitForJourneysFirstPricing searchId journeyId deadline
    _ -> return mbFareState

journeysFirstMarkFareNotAvailableLegs :: Maybe JL.JourneyFareState -> [JL.LegInfo] -> [JL.LegInfo]
journeysFirstMarkFareNotAvailableLegs Nothing legs = legs
journeysFirstMarkFareNotAvailableLegs (Just fareState) legs =
  map (\leg -> leg {JL.fareNotAvailable = Just (leg.journeyLegId `elem` fareState.fareNotAvailableLegIds)}) legs

journeysFirstStuckJourneyIds :: UTCTime -> [(Text, JL.JourneyFareState)] -> [DJourney.Journey] -> [Id DJourney.Journey]
journeysFirstStuckJourneyIds now fareStates journeys =
  [ journey.id
    | journey <- journeys,
      Just fareState <- [KP.lookup journey.id.getId fareStates],
      fareState.fareStatus == JL.FARE_PENDING,
      diffUTCTime now journey.createdAt > journeysFirstStuckAfter
  ]

getJourneyLegsRouteInfo ::
  (JL.GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  [DJourneyLeg.JourneyLeg] ->
  m (Map.Map (Id DJourneyLeg.JourneyLeg) [JL.LegRouteInfo])
getJourneyLegsRouteInfo journeyLegs =
  Map.fromList . catMaybes <$> mapConcurrentlyInChunks (length journeyLegs) "getJourneyLegsRouteInfo" legRouteInfo journeyLegs
  where
    legRouteInfo journeyLeg =
      case multiModalTravelModeToBecknVehicleCategory journeyLeg.mode of
        Nothing -> pure Nothing
        Just vehicleCategory ->
          withTryCatch "getJourneyLegsRouteInfo" (fetchLegRouteInfo vehicleCategory journeyLeg) >>= \case
            Left err -> do
              logError $ "Route info unavailable for journey leg " <> journeyLeg.id.getId <> ": " <> show err
              pure Nothing
            Right routeInfo -> pure (Just (journeyLeg.id, routeInfo))
    fetchLegRouteInfo vehicleCategory journeyLeg = do
      integratedBPPConfig <- SIBC.findIntegratedBPPConfigFromAgency ((.name) <$> journeyLeg.agency) journeyLeg.merchantOperatingCityId vehicleCategory DIBC.MULTIMODAL
      (_, _, trackingStatuses) <- JMStateUtils.getFRFSAllStatuses journeyLeg Nothing
      JL.getLegRouteInfo Nothing (zip journeyLeg.routeDetails trackingStatuses) integratedBPPConfig

multiModalTravelModeToBecknVehicleCategory :: DTrip.MultimodalTravelMode -> Maybe BecknSpec.VehicleCategory
multiModalTravelModeToBecknVehicleCategory = categoryOf . busEquivalent
  where
    categoryOf = \case
      DTrip.Metro -> Just BecknSpec.METRO
      DTrip.Bus -> Just BecknSpec.BUS
      DTrip.Subway -> Just BecknSpec.SUBWAY
      _ -> Nothing

-- | A shared cab runs as an OTP bus route and a bus FRFS booking.
busEquivalent :: DTrip.MultimodalTravelMode -> DTrip.MultimodalTravelMode
busEquivalent = \case
  DTrip.SharedCab -> DTrip.Bus
  mode -> mode

getJourneyLegsAndInfoWithoutSearch ::
  (JL.GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  Id DPerson.Person ->
  Id DJourney.Journey ->
  m ([DJourneyLeg.JourneyLeg], [JL.LegInfo])
getJourneyLegsAndInfoWithoutSearch personId journeyId =
  whenJourneyUpdateInProgress journeyId $ do
    allLegs <- QJourneyLeg.getJourneyLegs journeyId
    if any (isJust . (.legSearchId)) allLegs
      then do
        mbPassCandidates <- loadJourneyPassCandidates personId journeyId allLegs
        legsInfo <- mapConcurrentlyInChunks (length allLegs) "getJourneyLegsAndInfoWithoutSearch" (\leg -> measureLatency (getLegInfo personId False allLegs mbPassCandidates leg) ("getLegInfo leg: " <> show leg.sequenceNumber <> " mode: " <> show leg.mode)) allLegs
        pure (allLegs, catMaybes legsInfo)
      else pure (allLegs, [])

getAllLegsInfo ::
  (JL.GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  Id DPerson.Person ->
  Id DJourney.Journey ->
  m [JL.LegInfo]
getAllLegsInfo personId journeyId = getAllLegsInfo' personId journeyId True

getAllLegsInfo' ::
  (JL.GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  Id DPerson.Person ->
  Id DJourney.Journey ->
  Bool ->
  m [JL.LegInfo]
getAllLegsInfo' personId journeyId checkSearch = do
  whenJourneyUpdateInProgress journeyId $ do
    allLegs <- QJourneyLeg.getJourneyLegs journeyId
    mbPassCandidates <- loadJourneyPassCandidates personId journeyId allLegs
    mapMaybeM (\leg -> measureLatency (getLegInfo personId checkSearch allLegs mbPassCandidates leg) ("getLegInfo leg: " <> show leg.sequenceNumber <> " mode: " <> show leg.mode)) allLegs

getAllLegsInfoFromLegs ::
  (JL.GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  Id DPerson.Person ->
  Id DJourney.Journey ->
  [DJourneyLeg.JourneyLeg] ->
  m [JL.LegInfo]
getAllLegsInfoFromLegs personId journeyId allLegs = do
  whenJourneyUpdateInProgress journeyId $ do
    mbPassCandidates <- loadJourneyPassCandidates personId journeyId allLegs
    mapMaybeM (\leg -> measureLatency (getLegInfo personId True allLegs mbPassCandidates leg) ("getLegInfo leg: " <> show leg.sequenceNumber <> " mode: " <> show leg.mode)) allLegs

loadJourneyPassCandidates :: JL.GetStateFlow m r c => Id DPerson.Person -> Id DJourney.Journey -> [DJourneyLeg.JourneyLeg] -> m (Maybe [FRFSPassOverride.PassCandidate])
loadJourneyPassCandidates personId journeyId legs
  | not (any (\leg -> DTrip.isFrfsTransitMode leg.mode) legs) = pure (Just [])
  | otherwise = do
    journey <- getJourney journeyId
    let alreadyPurchased =
          journey.status > DJourney.CONFIRMED
            || (journey.status == DJourney.CONFIRMED && journey.isPaymentSuccess == Just True)
    if alreadyPurchased
      then pure (Just [])
      else do
        enabled <- anyPassOverrideEnabled journey
        if enabled then loadFor else pure (Just [])
  where
    anyPassOverrideEnabled journey = do
      let categories =
            foldr
              (\vc acc -> if vc `elem` acc then acc else vc : acc)
              []
              (mapMaybe (multiModalTravelModeToBecknVehicleCategory . (.mode)) legs)
      configs <- concat <$> mapM (\vc -> SIBC.findAllIntegratedBPPConfig journey.merchantOperatingCityId vc DIBC.MULTIMODAL) categories
      pure $ any (\config -> config.passOverrideApplicable == Just True) configs

    loadFor = do
      -- personId comes from the authenticated request, so a missing person is a broken invariant,
      -- not a case to absorb. Returning Nothing here would also be read downstream as "not
      -- precomputed, look it up per leg" rather than "no passes" (see mkLegInfoFromFrfsSearchRequest).
      person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
      now <- getCurrentTime
      -- Clamped to now, like the per-leg derivation in Lib/JourneyModule/Types.hs: fromDepartureTime
      -- is a timetable value and is the epoch where a stop has no timing, and sort puts that first.
      -- The window filtering happens per leg later, so an epoch here does not hide passes -- it does
      -- the opposite, satisfying checkHasPass's `till >= today` for a rider whose pass expired long
      -- ago and loading candidates for nothing.
      let journeyStart = maybe now (\departure -> if departure > now then departure else now) (KP.listToMaybe (sort (mapMaybe (.fromDepartureTime) legs)))
      tripDay <- FRFSPassOverride.localTripDay person journeyStart
      candidates <- FRFSPassOverride.loadPassCandidates person Nothing tripDay
      -- Purses read once per journey, not once per leg: every leg filters this same list.
      balances <- OnePass.purseBalancesFor person (FRFSPassOverride.pointsPassIds candidates)
      pure . Just $ FRFSPassOverride.withPointsBalances balances candidates

getLegInfo ::
  JL.GetStateFlow m r c =>
  Id DPerson.Person ->
  Bool ->
  [DJourneyLeg.JourneyLeg] ->
  Maybe [FRFSPassOverride.PassCandidate] ->
  DJourneyLeg.JourneyLeg ->
  m (Maybe JL.LegInfo)
getLegInfo personId checkSearch journeyLegs mbPassCandidates journeyLeg = do
  case journeyLeg.legSearchId of
    Just legSearchIdText -> do
      let legSearchId = Id legSearchIdText
      case journeyLeg.mode of
        DTrip.Taxi -> do
          legInfo <- JL.getInfo $ TaxiLegRequestGetInfo $ TaxiLegRequestGetInfoData {searchId = cast legSearchId, journeyLeg}
          when (isNothing legInfo && checkSearch) $ do
            let journeyId = journeyLeg.journeyId
            journey <- QJourney.findByPrimaryKey journeyId >>= fromMaybeM (JourneyNotFound journeyId.getId)
            legs <- QJourneyLeg.getJourneyLegs journeyId
            void $ markJourneyComplete journey legs
          return legInfo
        DTrip.Walk -> JL.getInfo $ WalkLegRequestGetInfo $ WalkLegRequestGetInfoData {journeyLeg = journeyLeg, personId}
        DTrip.Metro -> JL.getInfo $ MetroLegRequestGetInfo $ MetroLegRequestGetInfoData {searchId = cast legSearchId, journeyLeg = journeyLeg, journeyLegs = journeyLegs, passCandidates = mbPassCandidates}
        DTrip.Subway -> JL.getInfo $ SubwayLegRequestGetInfo $ SubwayLegRequestGetInfoData {searchId = cast legSearchId, journeyLeg = journeyLeg, journeyLegs = journeyLegs, passCandidates = mbPassCandidates}
        DTrip.Bus -> JL.getInfo $ BusLegRequestGetInfo $ BusLegRequestGetInfoData {searchId = cast legSearchId, journeyLeg = journeyLeg, journeyLegs = journeyLegs, passCandidates = mbPassCandidates}
        DTrip.SharedCab -> JL.getInfo $ BusLegRequestGetInfo $ BusLegRequestGetInfoData {searchId = cast legSearchId, journeyLeg = journeyLeg, journeyLegs = journeyLegs, passCandidates = mbPassCandidates}
    Nothing -> return Nothing

hasSignificantMovement :: [LatLong] -> Domain.Types.RiderConfig.BusTrackingConfig -> Bool
hasSignificantMovement (p1 : p2 : _) busTrackingConfig =
  let d1 = highPrecMetersToMeters $ distanceBetweenInMeters p1 p2
   in d1 > (round busTrackingConfig.movementThresholdInMeters)
hasSignificantMovement _ _ = False

getRiderConfig :: (JL.GetStateFlow m r c, JL.SearchRequestFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) => DJourney.Journey -> m Domain.Types.RiderConfig.RiderConfig
getRiderConfig journey = getConfig (RiderConfigDimensions {merchantOperatingCityId = journey.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist journey.merchantOperatingCityId.getId)

defaultBusTrackingConfig :: Domain.Types.RiderConfig.BusTrackingConfig
defaultBusTrackingConfig =
  Domain.Types.RiderConfig.BusTrackingConfig
    { fairScore = 4.0,
      fairScoreDistanceInMeters = 45.0,
      goodScore = 7.0,
      goodScoreDistanceInMeters = 30.0,
      maxScore = 10.0,
      maxScoreDistanceInMeters = 15.0,
      thresholdFactor = 0.5,
      thresholdSeconds = 30.0,
      movementThresholdInMeters = 25.0
    }

checkAndMarkTerminalJourneyStatus ::
  (JL.GetStateFlow m r c, JL.SearchRequestFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  DJourney.Journey ->
  [JL.JourneyLegState] ->
  m ()
checkAndMarkTerminalJourneyStatus journey allLegStates = do
  let flattenedLegStates = concatLegStates allLegStates
      isSingleTaxiJourneyLeg = length flattenedLegStates == 1 && (KP.listToMaybe flattenedLegStates <&> (.mode)) == Just DTrip.Taxi -- This Would Be A Single Leg Journey With Only A Taxi Leg.
  go flattenedLegStates isSingleTaxiJourneyLeg
  where
    concatLegStates =
      foldl'
        ( \acc st -> case st of
            JL.Single legState -> [legState] <> acc
            JL.Transit legStates -> legStates <> acc
        )
        []

    isCancelled :: Bool -> JL.JourneyLegStateData -> Bool
    isCancelled isSingleTaxiJourneyLeg legState =
      let cancelledStatuses =
            [JMState.FRFSBooking DFRFSBooking.CANCELLED, JMState.FRFSBooking DFRFSBooking.CANCEL_INITIATED, JMState.FRFSTicket DFRFSTicket.CANCELLED] -- If status is completed, a booking should exist. If it appears here without a booking, it means the booking was cancelled.
              <> if isSingleTaxiJourneyLeg then [JMState.TaxiRide DTaxiRide.CANCELLED, JMState.TaxiBooking DTaxiBooking.CANCELLED, JMState.TaxiEstimate DTaxiEstimate.CANCELLED, JMState.TaxiEstimate DTaxiEstimate.COMPLETED] else [] -- For Single Taxi JourneyLeg, TaxiEstimate/TaxiBooking/TaxiRide Cancelled Should Also be treated as a Cancelled Journey Status.
       in legState.bookingStatus `elem` cancelledStatuses

    isCompleted :: JL.JourneyLegStateData -> Bool
    isCompleted legState = legState.bookingStatus `elem` [JMState.TaxiRide DTaxiRide.COMPLETED, JMState.Feedback JMState.FEEDBACK_PENDING]

    allTrackingFinished :: [JL.JourneyLegStateData] -> Bool
    allTrackingFinished = all (\legState -> legState.trackingStatus == JMState.Finished)

    go flattenedLegStates isSingleTaxiJourneyLeg
      | isSingleTaxiJourneyLeg && all isCompleted flattenedLegStates = updateJourneyStatus journey DJourney.FEEDBACK_PENDING
      | isSingleTaxiJourneyLeg && all (isCancelled isSingleTaxiJourneyLeg) flattenedLegStates = updateJourneyStatus journey DJourney.CANCELLED
      | not isSingleTaxiJourneyLeg && allTrackingFinished flattenedLegStates =
        if any (isCancelled isSingleTaxiJourneyLeg) flattenedLegStates
          then updateJourneyStatus journey DJourney.CANCELLED
          else updateJourneyStatus journey DJourney.FEEDBACK_PENDING
      | otherwise = pure ()

getAllLegsStatus ::
  (JL.GetStateFlow m r c, JL.SearchRequestFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  DJourney.Journey ->
  Maybe Text ->
  m [JL.JourneyLegState]
getAllLegsStatus journey mbFleetNo = do
  allLegsRawData <- QJourneyLeg.getJourneyLegs journey.id
  riderLastPoints <- getLastThreePoints journey.id
  riderConfig <- getRiderConfig journey
  let busTrackingConfig = fromMaybe defaultBusTrackingConfig riderConfig.busTrackingConfig
  let movementDetected = hasSignificantMovement (map (.latLong) riderLastPoints) busTrackingConfig
  let legsWithNext = zip allLegsRawData $ map Just (KP.tail allLegsRawData) ++ [Nothing]
  logDebug $ "getAllLegsStatus: legsWithNext: " <> show legsWithNext
  (_, legPairs) <- foldlM (processLeg riderLastPoints movementDetected) (Nothing, []) legsWithNext
  let allLegsState = map snd legPairs
  checkAndMarkTerminalJourneyStatus journey allLegsState
  return allLegsState
  where
    getRouteCodeToTrack :: DJourneyLeg.JourneyLeg -> Maybe Text
    getRouteCodeToTrack leg = safeHead leg.routeDetails >>= ((.routeGtfsId) >=> (pure . gtfsIdtoDomainCode))

    processLeg ::
      (JL.GetStateFlow m r c, JL.SearchRequestFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
      [APITypes.RiderLocationReq] ->
      Bool ->
      (Maybe DJourneyLeg.JourneyLeg, [(DJourneyLeg.JourneyLeg, JL.JourneyLegState)]) ->
      (DJourneyLeg.JourneyLeg, Maybe DJourneyLeg.JourneyLeg) ->
      m (Maybe DJourneyLeg.JourneyLeg, [(DJourneyLeg.JourneyLeg, JL.JourneyLegState)])
    processLeg riderLastPoints movementDetected (_lastLeg, legsState) (leg, _mbNextLeg) = do
      case leg.legSearchId of
        Just legSearchIdText -> do
          let legSearchId = Id legSearchIdText
              busState = do
                logDebug $ "BusLegRequestGetStateData: " <> show legSearchId <> ", " <> show leg
                JL.getState $ BusLegRequestGetState $ BusLegRequestGetStateData {searchId = cast legSearchId, riderLastPoints, movementDetected, routeCodeForDetailedTracking = getRouteCodeToTrack leg, journeyLeg = leg, mbFleetNo}
          legState <-
            case leg.mode of
              DTrip.Taxi -> JL.getState $ TaxiLegRequestGetState $ TaxiLegRequestGetStateData {searchId = cast legSearchId, riderLastPoints, journeyLeg = leg}
              DTrip.Walk -> JL.getState $ WalkLegRequestGetState $ WalkLegRequestGetStateData {riderLastPoints, journeyLeg = leg}
              DTrip.Metro -> JL.getState $ MetroLegRequestGetState $ MetroLegRequestGetStateData {searchId = cast legSearchId, riderLastPoints, journeyLeg = leg}
              DTrip.Subway -> JL.getState $ SubwayLegRequestGetState $ SubwayLegRequestGetStateData {searchId = cast legSearchId, riderLastPoints, journeyLeg = leg}
              DTrip.Bus -> busState
              DTrip.SharedCab -> busState
          return
            ( Just leg,
              legsState <> [(leg, legState)]
            )
        Nothing -> throwError $ JourneyLegSearchIdNotFound leg.journeyId.getId leg.sequenceNumber

getMultiModalTransitOptions ::
  (JL.GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  APITypes.MultimodalUserPreferences ->
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  APITypes.MultimodalTransitOptionsReq ->
  m APITypes.MultimodalTransitOptionsResp
getMultiModalTransitOptions userPreferences merchantId merchantOperatingCityId req = do
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound merchantOperatingCityId.getId)
  -- let permissibleModesToUse = fromMaybe [] riderConfig.permissibleModes
  let permissibleModesToUse =
        if null userPreferences.allowedTransitModes
          then fromMaybe [] riderConfig.permissibleModes
          else userPreferencesToGeneralVehicleTypes userPreferences.allowedTransitModes
  now <- getCurrentTime
  let transitRoutesReq =
        GetTransitRoutesReq
          { origin = WayPointV2 {location = LocationV2 {latLng = LatLngV2 {latitude = req.sourceLatLong.lat, longitude = req.sourceLatLong.lon}}},
            destination = WayPointV2 {location = LocationV2 {latLng = LatLngV2 {latitude = req.destLatLong.lat, longitude = req.destLatLong.lon}}},
            arrivalTime = Nothing,
            departureTime = Just now,
            mode = Nothing,
            transitPreferences = Nothing,
            transportModes = Nothing,
            minimumWalkDistance = riderConfig.minimumWalkDistance,
            permissibleModes = permissibleModesToUse,
            maxAllowedPublicTransportLegs = riderConfig.maxAllowedPublicTransportLegs,
            sortingType = convertSortingType $ fromMaybe DMP.FASTEST userPreferences.journeyOptionsSortingType,
            walkSpeed = Nothing
          }
  transitServiceReq <- TMultiModal.getTransitServiceReq merchantId merchantOperatingCityId
  otpResponse <- KMultiModal.getTransitRoutes Nothing (Just merchantOperatingCityId.getId) transitServiceReq transitRoutesReq >>= fromMaybeM (InternalError "routes dont exist")
  logDebug $ "[getMultiModalTransitOptions - OTP Response]" <> show otpResponse

  let processedRoutes = map (processRoute riderConfig.maximumWalkDistance) otpResponse.routes
  let transitOptions = map extractOptionFromRoute processedRoutes

  return $
    APITypes.MultimodalTransitOptionsResp
      { options = transitOptions
      }
  where
    -- Process a route to convert walk legs that exceed maximum distance to taxi
    processRoute :: Meters -> MultiModalRoute -> MultiModalRoute
    processRoute maxWalkDistance route =
      route {MultiModalRoute.legs = map (processLeg maxWalkDistance) route.legs}

    -- Process a leg to check if walk mode needs to be converted to taxi
    processLeg :: Meters -> MultiModalLeg -> MultiModalLeg
    processLeg maxWalkDistance leg =
      if leg.mode == MultiModalTypes.Walk && distanceToMeters leg.distance > maxWalkDistance
        then leg {MultiModalLeg.mode = MultiModalTypes.Unspecified} -- Use Unspecified to represent Taxi (similar to init function)
        else leg

    extractOptionFromRoute :: MultiModalRoute -> APITypes.MultimodalTransitOptionData
    extractOptionFromRoute route =
      APITypes.MultimodalTransitOptionData
        { duration = Just route.duration,
          travelModes = concatMap legToAllowedTransitModes route.legs
        }

    legToAllowedTransitModes :: MultiModalLeg -> [DTrip.MultimodalTravelMode]
    legToAllowedTransitModes leg =
      case generalVehicleTypeToAllowedTransitMode leg.mode of
        Just mode -> [mode]
        Nothing -> []

    generalVehicleTypeToAllowedTransitMode :: GeneralVehicleType -> Maybe DTrip.MultimodalTravelMode
    generalVehicleTypeToAllowedTransitMode vehicleType = case vehicleType of
      MultiModalTypes.Bus -> Just DTrip.Bus
      MultiModalTypes.MetroRail -> Just DTrip.Metro
      MultiModalTypes.Subway -> Just DTrip.Subway
      MultiModalTypes.Walk -> Just DTrip.Walk
      _ -> Nothing

    userPreferencesToGeneralVehicleTypes :: [DTrip.MultimodalTravelMode] -> [GeneralVehicleType]
    userPreferencesToGeneralVehicleTypes = mapMaybe allowedTransitModeToGeneralVehicleType

    allowedTransitModeToGeneralVehicleType :: DTrip.MultimodalTravelMode -> Maybe GeneralVehicleType
    allowedTransitModeToGeneralVehicleType mode = case busEquivalent mode of
      DTrip.Bus -> Just MultiModalTypes.Bus
      DTrip.Metro -> Just MultiModalTypes.MetroRail
      DTrip.Subway -> Just MultiModalTypes.Subway
      DTrip.Walk -> Just MultiModalTypes.Walk
      _ -> Nothing

data LegConfirmPlan = LegConfirmPlan
  { legInfo :: JL.LegInfo,
    mbElement :: Maybe APITypes.JourneyConfirmReqElement,
    categorySelection :: [APITypes.FRFSCategorySelectionReq],
    ticketQuantityTotal :: Int,
    isForcedBooking :: Bool,
    shouldBookLater :: Bool,
    mbCrisSdkResponse :: Maybe APITypes.CrisSdkResponse
  }

startJourney ::
  (JL.ConfirmFlow m r c, JL.GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  Id DPerson.Person ->
  [APITypes.JourneyConfirmReqElement] ->
  Maybe Int ->
  DJourney.Journey ->
  Maybe Bool ->
  Maybe Bool ->
  m ()
startJourney riderId confirmElements forcedBookedLegOrder journey mbEnableOffer mbIsMockPayment = do
  allLegs <- getAllLegsInfo riderId journey.id
  mapM_ (\leg -> QTBooking.updateOnInitDoneBySearchId (Just False) (Id leg.searchId)) allLegs -- TODO :: Handle the case where isMultiAllowed is False
  plans <- mapM mkLegConfirmPlan allLegs
  validatePassSelections plans
  mapM_ confirmLeg plans
  let bookablePlans = filter (\plan -> not plan.shouldBookLater && plan.legInfo.bookingAllowed) plans
  void $
    withTryCatch "startJourney:confirmPassCoveredLegs" $ do
      legBookings <- mapMaybeM (QTBooking.findBySearchId . Id . (.searchId) . (.legInfo)) bookablePlans
      -- Whether a leg is payable has to come from the resulting overriddenAmount, not from whether
      -- a pass id was supplied: a pass giving only a partial discount still leaves a balance.
      --
      -- A deferred leg counts as payable even though it has no booking to inspect yet:
      -- validatePassSelections rejects a pass on a shouldBookLater leg, so a deferred leg is
      -- always one the rider still has to pay for. Without this the pass legs would be ticketed --
      -- and trips spent -- before the rider has committed to the rest of the journey. They are not
      -- stranded by waiting: FRFSStatus calls confirmPassCoveredLegsOfJourney once that payment
      -- succeeds.
      --
      -- bookingAllowed is part of the test, not decoration: skipBooking is what the client sends
      -- for a leg it is not booking in this call, and that includes every Walk leg. Keying on
      -- shouldBookLater alone therefore treats a plain walk-bus-walk journey as having a payable
      -- leg and never confirms it at all.
      --
      -- A non-FRFS payable leg (Taxi) is deliberately NOT counted here, even though its fare is
      -- invisible to legBookings. Blocking on it would strand the pass leg instead of deferring it:
      -- confirmPassCoveredLegs has only two triggers, this one and FRFSStatus on FRFS payment
      -- success, and a taxi leg produces no FRFS payment order -- OnInit skips createPayments when
      -- payableBookings is empty -- so nothing would ever come back for it. The leg would sit in NEW
      -- until validTill swept it to FAILED and the rider would get no ticket and no error. Issuing
      -- the pass ticket early is the lesser fault until there is a trigger that can fire for a
      -- taxi-funded journey. See the known-limitations note in the PR description.
      legsFree <- mapM FRFSUtils.noPaymentDue legBookings
      let journeyHasPayableLeg =
            not (and legsFree)
              || any (\plan -> plan.shouldBookLater && plan.legInfo.bookingAllowed) plans
      unless journeyHasPayableLeg $ FRFSPassConfirm.confirmPassCoveredLegs legBookings
  where
    mkLegConfirmPlan leg = do
      let mElement = find (\element -> element.journeyLegOrder == leg.order) confirmElements
          ticketQuantity = mElement >>= (.ticketQuantity)
          childTicketQuantity = mElement >>= (.childTicketQuantity)
          bookLater = fromMaybe False (mElement <&> (.skipBooking))
          forcedBooking = Just leg.order == forcedBookedLegOrder
          crisSdkResponse = mElement >>= (.crisSdkResponse)
      categorySelectionReq <- do
        let categorySelectionReq' = fromMaybe [] $ mElement >>= (.categorySelectionReq)
        if null categorySelectionReq' && DTrip.isFrfsTransitMode leg.travelMode
          then
            maybe
              (pure categorySelectionReq')
              ( \pricingId -> do
                  quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId (Id pricingId)
                  let selectedQuoteCategories =
                        map
                          ( \quoteCategory ->
                              let quantity =
                                    fromMaybe quoteCategory.selectedQuantity $
                                      case quoteCategory.category of
                                        ADULT -> ticketQuantity
                                        CHILD -> childTicketQuantity
                                        _ -> Just quoteCategory.selectedQuantity
                               in APITypes.FRFSCategorySelectionReq {quoteCategoryId = quoteCategory.id, quantity, seatIds = quoteCategory.seatIds}
                          )
                          quoteCategories
                  return $ categorySelectionReq' <> selectedQuoteCategories
              )
              leg.pricingId
          else return categorySelectionReq'
      let totalTicketQuantity = sum $ map (.quantity) categorySelectionReq
          bookingAllowed' = leg.bookingAllowed || ((fromMaybe False leg.hasApplicablePasses) && totalTicketQuantity /= 1)
      pure
        LegConfirmPlan
          { legInfo = leg {JL.bookingAllowed = bookingAllowed'},
            mbElement = mElement,
            categorySelection = categorySelectionReq,
            ticketQuantityTotal = totalTicketQuantity,
            isForcedBooking = forcedBooking,
            shouldBookLater = bookLater,
            mbCrisSdkResponse = crisSdkResponse
          }

    validatePassSelections plans = do
      forM_ plans $ \plan ->
        when (plan.shouldBookLater && isJust (plan.mbElement >>= (.purchasedPassPaymentId))) $
          throwError . InvalidRequest $
            "A pass cannot be applied to a leg booked later, journey leg " <> show plan.legInfo.order
      -- Every non-deferred leg, not just the bookingAllowed ones: confirmLeg forwards
      -- purchasedPassPaymentId for all plans, so a pass on a non-bookable leg would otherwise skip
      -- both this check and the trip-count check below and surface later as a vaguer error out of
      -- FRFSConfirm.
      --
      -- Legs that already have a booking are excluded, and that exclusion is load-bearing: their
      -- LegInfo comes from mkLegInfoFromFrfsBooking, which hardcodes applicablePasses = [], so
      -- validateOneLeg would reject a pass that was already accepted and stamped. That turns a
      -- client retrying confirm after a timeout into a hard 400 that aborts before the remaining
      -- legs are booked. They must also stay out of tripsRequired, which would otherwise
      -- double-count trips the pass has already been debited for.
      -- Only legs that actually carry a selection, so a journey with no pass anywhere -- the common
      -- case -- costs no lookups at all rather than one per leg.
      let candidates = filter (\plan -> not plan.shouldBookLater && isJust (plan.mbElement >>= (.purchasedPassPaymentId))) plans
      unbookedCandidates <-
        mapMaybeM
          (\plan -> QTBooking.findBySearchId (Id plan.legInfo.searchId) <&> maybe (Just plan) (const Nothing))
          candidates
      let selections = [(paymentId, plan) | plan <- unbookedCandidates, Just paymentId <- [plan.mbElement >>= (.purchasedPassPaymentId)]]
      mapM_ (uncurry validateOneLeg) selections
      let distinctPaymentIds = foldr (\pid acc -> if pid `elem` acc then acc else pid : acc) [] (map fst selections)
      forM_ distinctPaymentIds $ \paymentId -> do
        let legsUsingPass = [plan | (pid, plan) <- selections, pid == paymentId]
            -- A trip per ticket, not per leg: a two-ticket leg costs the pass two.
            tripsRequired = sum (map (.ticketQuantityTotal) legsUsingPass)
            mbOption = KP.listToMaybe [option | plan <- legsUsingPass, option <- plan.legInfo.applicablePasses, option.purchasedPassPaymentId == paymentId]
        whenJust mbOption $ \option -> do
          unless option.unlimitedTripCount $
            when (maybe False (< tripsRequired) option.availableTripCount) $
              throwError . InvalidRequest $
                "Pass has "
                  <> show (fromMaybe 0 option.availableTripCount)
                  <> " trip(s) left but the journey needs "
                  <> show tripsRequired
                  <> ", purchasedPassPaymentId="
                  <> paymentId.getId
          -- One Pass: a purse is unlimited in trips but finite in value, so the trip check above
          -- never fires for it and this is what stops a journey the purse cannot pay for. Each leg
          -- was offered only because it fits on its own; only the sum can be short.
          --
          -- All of it or none of it: a selection the purse cannot cover is refused whole rather than
          -- trimmed to the legs that fit, because a rider holding tickets for legs 1 and 3 of a
          -- three-leg journey is worse off than one told to pick fewer legs. A pre-flight check
          -- only -- the reservation taken per leg at confirm is the real gate.
          -- Read off LegInfo rather than the pass option: a purse always covers the whole fare, so
          -- the API entity carries no cost of its own and only this check needs one.
          let pointsRequired = sum [legCost.pointsCost | plan <- legsUsingPass, legCost <- plan.legInfo.onePassLegCosts, legCost.purchasedPassPaymentId == paymentId]
          mbAvailablePoints <- OnePass.availablePointsForTermId paymentId
          whenJust mbAvailablePoints $ \availablePoints ->
            when (pointsRequired > availablePoints) $
              throwError . InvalidRequest $
                "This pass has "
                  <> show availablePoints
                  <> " left but the selected legs cost "
                  <> show pointsRequired
                  <> ", purchasedPassPaymentId="
                  <> paymentId.getId

    validateOneLeg paymentId plan =
      case find (\option -> option.purchasedPassPaymentId == paymentId) plan.legInfo.applicablePasses of
        Nothing ->
          throwError . InvalidRequest $
            "Selected pass is not applicable to journey leg " <> show plan.legInfo.order <> ", purchasedPassPaymentId=" <> paymentId.getId
        Just option ->
          unless (FRFSPassOverride.withinQuantityCap plan.ticketQuantityTotal option.maxTicketQuantityPerOverride) $
            throwError . InvalidRequest $
              "Selected pass covers at most "
                <> show (fromMaybe 1 option.maxTicketQuantityPerOverride)
                <> " ticket(s) on journey leg "
                <> show plan.legInfo.order
                <> ", requested "
                <> show plan.ticketQuantityTotal

    confirmLeg plan =
      JLI.confirm plan.isForcedBooking plan.shouldBookLater plan.legInfo plan.mbCrisSdkResponse plan.categorySelection journey.isSingleMode mbEnableOffer mbIsMockPayment (plan.mbElement >>= (.tripId)) (plan.mbElement >>= (.vehicleNumber)) (plan.mbElement >>= (.purchasedPassPaymentId))

startJourneyLeg ::
  (JL.ConfirmFlow m r c, JL.GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) => JL.LegInfo -> Maybe Bool -> m ()
startJourneyLeg legInfo isSingleMode = do
  (categories, crisSdkResponse) <-
    case legInfo.legExtraInfo of
      JL.Metro legExtraInfo -> return (legExtraInfo.categories, Nothing)
      JL.Subway legExtraInfo -> do
        mbBooking <- QTBooking.findBySearchId (Id legInfo.searchId)
        let crisSdkResponse =
              case (mbBooking >>= (.bookingAuthCode), mbBooking >>= (.osType), mbBooking >>= (.osBuildVersion)) of
                (Just bookingAuthCode, Just osType, Just osBuildVersion) -> Just APITypes.CrisSdkResponse {bookAuthCode = bookingAuthCode, osType = osType, osBuildVersion = osBuildVersion, latency = Nothing}
                _ -> Nothing
        return (legExtraInfo.categories, crisSdkResponse)
      JL.Bus legExtraInfo -> return (legExtraInfo.categories, Nothing)
      _ -> return ([], Nothing)
  when (DTrip.isFrfsTransitMode legInfo.travelMode) $ do
    QTBooking.updateOnInitDoneBySearchId (Just False) (Id legInfo.searchId)
  let categorySelectionReq =
        map
          ( \category -> APITypes.FRFSCategorySelectionReq {quoteCategoryId = category.categoryId, quantity = category.categorySelectedQuantity, seatIds = category.seatIds}
          )
          categories
  JLI.confirm True False legInfo crisSdkResponse categorySelectionReq isSingleMode Nothing Nothing Nothing Nothing Nothing

addAllLegs ::
  ( JL.SearchRequestFlow m r c,
    JL.GetStateFlow m r c,
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  DJourney.Journey ->
  Maybe [DJourneyLeg.JourneyLeg] ->
  [DJourneyLeg.JourneyLeg] ->
  [Spec.ServiceTierType] ->
  [DFRFSQuote.FRFSQuoteType] ->
  Maybe Bool ->
  Maybe Bool ->
  Bool ->
  m ()
addAllLegs journey mbOldJourneyLegs newJourneyLegs blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass addLegsConcurrently = do
  oldLegs <- maybe (QJourneyLeg.getJourneyLegs journey.id) pure mbOldJourneyLegs
  let filteredOldLegs = filter (\leg1 -> all (\leg2 -> leg1.sequenceNumber /= leg2.sequenceNumber) newJourneyLegs) oldLegs
  let allLegs = sortBy (comparing (.sequenceNumber)) (filteredOldLegs ++ newJourneyLegs)
  toLocation <- journey.toLocation & fromMaybeM (InvalidRequest "To location nothing for Journey / Parent Search Request")
  let addLeg (mbPrevJourneyLeg, journeyLeg, mbNextJourneyLeg) =
        when (isNothing journeyLeg.legSearchId) $ do
          -- In case of retry of this function, if search has already triggered then it will not do it again
          case journeyLeg.mode of
            DTrip.Taxi -> do
              snappedLeg <- snapJourneyLegToNearestGate journeyLeg
              let originAddress = mkAddress (mbPrevJourneyLeg >>= (.toStopDetails)) journeyLeg.mode journey.fromLocation.address
              let destinationAddress = mkAddress (mbNextJourneyLeg >>= (.fromStopDetails)) journeyLeg.mode toLocation.address
              void $ measureLatency (addTaxiLeg journey snappedLeg originAddress destinationAddress (upsertJourneyLegAction journeyLeg)) ("addLeg taxi " <> show journeyLeg.sequenceNumber)
            DTrip.Metro -> do
              void $ measureLatency (addMetroLeg journey journeyLeg (upsertJourneyLegAction journeyLeg) blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass) ("addLeg metro " <> show journeyLeg.sequenceNumber)
            DTrip.Subway -> do
              void $ measureLatency (addSubwayLeg journey journeyLeg (upsertJourneyLegAction journeyLeg) blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass) ("addSubwayLeg leg: " <> show journeyLeg.sequenceNumber)
            DTrip.Walk ->
              measureLatency (upsertJourneyLegAction journeyLeg journeyLeg.id.getId) ("addLeg walk upsert " <> show journeyLeg.sequenceNumber)
            DTrip.Bus -> measureLatency (addBus journeyLeg) ("addLeg bus " <> show journeyLeg.sequenceNumber)
            DTrip.SharedCab -> measureLatency (addBus journeyLeg) ("addLeg sharedCab " <> show journeyLeg.sequenceNumber)
      legTriplets = traverseWithTriplets allLegs
  if addLegsConcurrently
    then runConcurrentlyInChunks (length legTriplets) "addAllLegs" (map addLeg legTriplets)
    else mapM_ addLeg legTriplets
  where
    addBus journeyLeg = void $ addBusLeg journey journeyLeg journeyLeg.userBookedBusServiceTierType (upsertJourneyLegAction journeyLeg) blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass
    upsertJourneyLegAction :: JL.SearchRequestFlow m r c => DJourneyLeg.JourneyLeg -> Text -> m ()
    upsertJourneyLegAction journeyLeg searchId = upsertJourneyLeg (journeyLeg {DJourneyLeg.legSearchId = Just searchId})

    traverseWithTriplets :: [a] -> [(Maybe a, a, Maybe a)]
    traverseWithTriplets [] = []
    traverseWithTriplets [x] = [(Nothing, x, Nothing)] -- Single element case
    traverseWithTriplets xs = go Nothing xs
      where
        go _ [] = []
        go prev [x] = [(prev, x, Nothing)] -- Last element case
        go prev (x : y : rest) = (prev, x, Just y) : go (Just x) (y : rest)

    mkAddress :: Maybe MultiModalStopDetails -> DTrip.MultimodalTravelMode -> LA.LocationAddress -> LA.LocationAddress
    mkAddress Nothing _ parentAddress = parentAddress
    mkAddress (Just stopDetails) mode _ =
      let modeText = case busEquivalent mode of
            DTrip.Metro -> Just "Metro Station"
            DTrip.Bus -> Just "Bus Stop"
            _ -> Nothing
       in LA.LocationAddress
            { street = Nothing,
              door = Nothing,
              city = Nothing,
              state = Nothing,
              country = Nothing,
              building = Nothing,
              areaCode = Nothing,
              area = stopDetails.name,
              ward = Nothing,
              placeId = Nothing,
              instructions = Nothing,
              title = stopDetails.name,
              extras = modeText
            }

upsertJourneyLeg :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => DJourneyLeg.JourneyLeg -> m ()
upsertJourneyLeg journeyLeg = do
  (QJourneyLeg.findById journeyLeg.id) >>= \case
    Just _ -> do
      QJourneyLeg.updateByPrimaryKey journeyLeg
      mbJourneyLegMapping <- getJourneyLegMapping
      whenJust mbJourneyLegMapping QJourneyLegMapping.updateByPrimaryKey
    Nothing -> do
      QJourneyLeg.create journeyLeg
  where
    getJourneyLegMapping = do
      mbExistingMapping <- QJourneyLegMapping.findByJourneyLegId journeyLeg.id
      now <- getCurrentTime
      mapM
        ( \jlm -> do
            return $
              DJLM.JourneyLegMapping
                { id = jlm.id,
                  journeyLegId = journeyLeg.id,
                  journeyId = journeyLeg.journeyId,
                  sequenceNumber = journeyLeg.sequenceNumber,
                  isDeleted = fromMaybe jlm.isDeleted journeyLeg.isDeleted,
                  merchantId = journeyLeg.merchantId,
                  merchantOperatingCityId = journeyLeg.merchantOperatingCityId,
                  createdAt = jlm.createdAt,
                  updatedAt = now
                }
        )
        mbExistingMapping

snapJourneyLegToNearestGate ::
  ( JL.SearchRequestFlow m r c
  ) =>
  DJourneyLeg.JourneyLeg ->
  m DJourneyLeg.JourneyLeg
snapJourneyLegToNearestGate journeyLeg = do
  mbSpecialLocationStart <- QSpecialLocation.findSpecialLocationByLatLongFull (LatLong (journeyLeg.startLocation.latitude) (journeyLeg.startLocation.longitude))
  snappedStart <- case mbSpecialLocationStart of
    Just specialLoc -> do
      let mbFilteredSpecialLoc = QSpecialLocation.filterGates (Just specialLoc) True
      case mbFilteredSpecialLoc of
        Just filteredSpecialLoc ->
          if null (gatesInfo filteredSpecialLoc)
            then return journeyLeg.startLocation
            else findNearestGate journeyLeg.startLocation journeyLeg.endLocation (gatesInfo filteredSpecialLoc)
        Nothing -> return journeyLeg.startLocation
    Nothing -> return journeyLeg.startLocation
  return journeyLeg {DJourneyLeg.startLocation = snappedStart}
  where
    findNearestGate ::
      ( JL.SearchRequestFlow m r c
      ) =>
      LatLngV2 ->
      LatLngV2 ->
      [GD.GateInfoFull] ->
      m LatLngV2
    findNearestGate startLocation destLocation gates = do
      case nonEmpty gates of
        Nothing -> return startLocation
        Just nonEmptyGates -> do
          let destinations = LatLong (destLocation.latitude) (destLocation.longitude) :| []
          let originLocs = fmap (.point) nonEmptyGates
          distanceResponses <-
            Maps.getMultimodalJourneyDistances journeyLeg.merchantId journeyLeg.merchantOperatingCityId (Just journeyLeg.id.getId) $
              Maps.GetDistancesReq
                { origins = originLocs,
                  destinations = destinations,
                  travelMode = Just Maps.CAR,
                  sourceDestinationMapping = Nothing,
                  distanceUnit = Meter
                }
          let nearestResp = minimumBy (compare `on` (.distance)) distanceResponses
          let nearestGateLocation =
                fromMaybe destLocation $
                  fmap (\g -> LatLngV2 (g.point.lat) (g.point.lon)) $
                    find (\g -> g.point == nearestResp.origin) (toList nonEmptyGates)
          return nearestGateLocation

mkLocationWithGate ::
  Maybe MultiModalLegGate ->
  LA.LocationAddress ->
  LatLngV2 ->
  SearchReqLocation
mkLocationWithGate mGate baseAddr fallbackLoc =
  case mGate of
    Just gate ->
      let lat = fromMaybe fallbackLoc.latitude gate.lat
          lon = fromMaybe fallbackLoc.longitude gate.lon
       in JL.mkSearchReqLocation
            (if isJust (gate.streetName) then baseAddr {LA.street = gate.streetName} else baseAddr)
            (LatLngV2 lat lon)
    Nothing -> JL.mkSearchReqLocation baseAddr fallbackLoc

addTaxiLeg ::
  JL.SearchRequestFlow m r c =>
  DJourney.Journey ->
  DJourneyLeg.JourneyLeg ->
  LA.LocationAddress ->
  LA.LocationAddress ->
  (forall m1 r1 c1. JL.SearchRequestFlow m1 r1 c1 => Text -> m1 ()) ->
  m JL.SearchResponse
addTaxiLeg journey journeyLeg originAddress destinationAddress upsertJourneyLegAction = do
  let startLocation = mkLocationWithGate journeyLeg.osmExit originAddress journeyLeg.startLocation
  let endLocation = mkLocationWithGate journeyLeg.osmEntrance destinationAddress journeyLeg.endLocation
  let taxiSearchReq = mkTaxiSearchReq startLocation [endLocation]
  JL.search taxiSearchReq
  where
    mkTaxiSearchReq :: SearchReqLocation -> [SearchReqLocation] -> TaxiLegRequest
    mkTaxiSearchReq origin stops =
      TaxiLegRequestSearch $
        TaxiLegRequestSearchData
          { journeyLegData = journeyLeg,
            multimodalSearchRequestId = Just journey.searchRequestId,
            ..
          }

addMetroLeg ::
  (JL.SearchRequestFlow m r c, JL.GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  DJourney.Journey ->
  DJourneyLeg.JourneyLeg ->
  (forall m1 r1 c1. JL.SearchRequestFlow m1 r1 c1 => Text -> m1 ()) ->
  [Spec.ServiceTierType] ->
  [DFRFSQuote.FRFSQuoteType] ->
  Maybe Bool ->
  Maybe Bool ->
  m JL.SearchResponse
addMetroLeg journey journeyLeg upsertJourneyLegAction blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass = do
  merchantOperatingCity <- QMerchOpCity.findById journey.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound journey.merchantOperatingCityId.getId)
  let metroSearchReq = mkMetroLegReq merchantOperatingCity.city
  JL.search metroSearchReq
  where
    mkMetroLegReq city = do
      MetroLegRequestSearch $
        MetroLegRequestSearchData
          { quantity = 1,
            personId = journey.riderId,
            merchantId = journey.merchantId,
            recentLocationId = journey.recentLocationId,
            multimodalSearchRequestId = Just journey.searchRequestId,
            city,
            journeyLeg,
            isSingleMode = fromMaybe False journey.isSingleMode,
            upsertJourneyLegAction,
            blacklistedServiceTiers = blacklistedServiceTiers,
            blacklistedFareQuoteTypes = blacklistedFareQuoteTypes,
            mbHasPasses,
            mbEnforceFRFSPass
          }

addSubwayLeg ::
  JL.SearchRequestFlow m r c =>
  DJourney.Journey ->
  DJourneyLeg.JourneyLeg ->
  (forall m1 r1 c1. JL.SearchRequestFlow m1 r1 c1 => Text -> m1 ()) ->
  [Spec.ServiceTierType] ->
  [DFRFSQuote.FRFSQuoteType] ->
  Maybe Bool ->
  Maybe Bool ->
  m JL.SearchResponse
addSubwayLeg journey journeyLeg upsertJourneyLegAction blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass = do
  merchantOperatingCity <- QMerchOpCity.findById journey.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound journey.merchantOperatingCityId.getId)
  let subwaySearchReq = mkSubwayLegReq merchantOperatingCity.city
  JL.search subwaySearchReq
  where
    mkSubwayLegReq city = do
      SubwayLegRequestSearch $
        SubwayLegRequestSearchData
          { quantity = 1,
            personId = journey.riderId,
            merchantId = journey.merchantId,
            recentLocationId = journey.recentLocationId,
            multimodalSearchRequestId = Just journey.searchRequestId,
            city,
            journeyLeg,
            isSingleMode = fromMaybe False journey.isSingleMode,
            upsertJourneyLegAction,
            blacklistedServiceTiers = blacklistedServiceTiers,
            blacklistedFareQuoteTypes = blacklistedFareQuoteTypes,
            mbHasPasses,
            mbEnforceFRFSPass
          }

addBusLeg ::
  JL.SearchRequestFlow m r c =>
  DJourney.Journey ->
  DJourneyLeg.JourneyLeg ->
  Maybe Spec.ServiceTierType ->
  (forall m1 r1 c1. JL.SearchRequestFlow m1 r1 c1 => Text -> m1 ()) ->
  [Spec.ServiceTierType] ->
  [DFRFSQuote.FRFSQuoteType] ->
  Maybe Bool ->
  Maybe Bool ->
  m JL.SearchResponse
addBusLeg journey journeyLeg mbServiceTier upsertJourneyLegAction blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass = do
  merchantOperatingCity <- QMerchOpCity.findById journey.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound journey.merchantOperatingCityId.getId)
  let busSearchReq = mkBusLegReq merchantOperatingCity.city
  JL.search busSearchReq
  where
    mkBusLegReq city = do
      BusLegRequestSearch $
        BusLegRequestSearchData
          { quantity = 1,
            personId = journey.riderId,
            merchantId = journey.merchantId,
            recentLocationId = journey.recentLocationId,
            multimodalSearchRequestId = Just journey.searchRequestId,
            city,
            journeyLeg,
            isSingleMode = fromMaybe False journey.isSingleMode,
            upsertJourneyLegAction,
            serviceTier = mbServiceTier,
            blacklistedServiceTiers = blacklistedServiceTiers,
            blacklistedFareQuoteTypes = blacklistedFareQuoteTypes,
            mbHasPasses,
            mbEnforceFRFSPass
          }

getUnifiedQR :: DJourney.Journey -> [JL.LegInfo] -> Maybe JL.UnifiedTicketQR
getUnifiedQR journey legs = do
  let bookingsFor mode = mapMaybe getTickets (filter (\leg -> busEquivalent leg.travelMode == mode) legs)
  let metroBookings = bookingsFor DTrip.Metro
  let busBookings = bookingsFor DTrip.Bus
  let subwayBookings = bookingsFor DTrip.Subway
  if null metroBookings && null busBookings && null subwayBookings
    then Nothing
    else
      Just $
        JL.UnifiedTicketQR
          { version = "1.0",
            _type = "INTEGRATED_QR",
            txnId = journey.id.getId,
            createdAt = journey.createdAt,
            cmrl = metroBookings,
            mtc = busBookings,
            cris = subwayBookings
          }

getTickets :: JL.LegInfo -> Maybe JL.BookingData
getTickets leg =
  leg.pricingId >>= \_ -> do
    case leg.legExtraInfo of
      JL.Metro info -> processTickets info.bookingId info.tickets
      JL.Bus info -> processTickets info.bookingId info.tickets
      JL.Subway info -> processTickets info.bookingId info.tickets
      _ -> Nothing
  where
    processTickets :: Maybe (Id DFRFSBooking.FRFSTicketBooking) -> Maybe [Text] -> Maybe JL.BookingData
    processTickets mbBookingId mbTickets = do
      tickets <- mbTickets
      bookingId <- mbBookingId
      if not (null tickets)
        then
          Just
            JL.BookingData
              { bookingId = bookingId.getId,
                isRoundTrip = False, -- TODO: add round trip support
                ticketData = tickets
              }
        else Nothing

deleteLeg ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m,
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  DJourneyLeg.JourneyLeg ->
  SCR.CancellationReasonCode ->
  Bool ->
  Maybe (Id DEstimate.Estimate) ->
  m ()
deleteLeg journeyLeg cancellationReasonCode shouldUpdateJourneyStatus cancelEstimateId = do
  cancelLeg journeyLeg cancellationReasonCode shouldUpdateJourneyStatus cancelEstimateId
  QJourneyLegMapping.updateIsDeleted True journeyLeg.id

softCancelLeg' ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m,
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  DJourneyLeg.JourneyLeg ->
  SCR.CancellationReasonCode ->
  Bool ->
  Maybe (Id DEstimate.Estimate) ->
  Bool ->
  m ()
softCancelLeg' journeyLeg cancellationReasonCode shouldUpdateJourneyStatus cancelEstimateId isDashboard = do
  cancelLegUtil' journeyLeg cancellationReasonCode shouldUpdateJourneyStatus cancelEstimateId Spec.SOFT_CANCEL isDashboard

cancelLeg ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m,
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  DJourneyLeg.JourneyLeg ->
  SCR.CancellationReasonCode ->
  Bool ->
  Maybe (Id DEstimate.Estimate) ->
  m ()
cancelLeg journeyLeg cancellationReasonCode shouldUpdateJourneyStatus cancelEstimateId =
  cancelLeg' journeyLeg cancellationReasonCode shouldUpdateJourneyStatus cancelEstimateId False

cancelLeg' ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m,
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  DJourneyLeg.JourneyLeg ->
  SCR.CancellationReasonCode ->
  Bool ->
  Maybe (Id DEstimate.Estimate) ->
  Bool ->
  m ()
cancelLeg' journeyLeg cancellationReasonCode shouldUpdateJourneyStatus cancelEstimateId isDashboard = do
  cancelLegUtil' journeyLeg cancellationReasonCode shouldUpdateJourneyStatus cancelEstimateId Spec.CONFIRM_CANCEL isDashboard

cancelLegUtil' ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m,
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  DJourneyLeg.JourneyLeg ->
  SCR.CancellationReasonCode ->
  Bool ->
  Maybe (Id DEstimate.Estimate) ->
  Spec.CancellationType ->
  Bool ->
  m ()
cancelLegUtil' journeyLeg cancellationReasonCode shouldUpdateJourneyStatus cancelEstimateId cancellationType isDashboard = do
  whenJust journeyLeg.legSearchId $ \searchId -> do
    case journeyLeg.mode of
      DTrip.Taxi ->
        JL.cancel $
          TaxiLegRequestCancel
            TaxiLegRequestCancelData
              { searchRequestId = Id searchId,
                reasonCode = cancellationReasonCode,
                additionalInfo = Nothing,
                reallocate = Nothing,
                blockOnCancellationRate = Nothing,
                cancellationSource = SBCR.ByUser,
                cancelEstimateId,
                journeyLeg
              }
      DTrip.Walk ->
        JL.cancel $
          WalkLegRequestCancel
            WalkLegRequestCancelData
              { journeyLegId = journeyLeg.id
              }
      DTrip.Metro ->
        JL.cancel $
          MetroLegRequestCancel
            MetroLegRequestCancelData
              { searchId = Id searchId,
                cancellationType,
                isDashboard
              }
      DTrip.Subway ->
        JL.cancel $
          SubwayLegRequestCancel
            SubwayLegRequestCancelData
              { searchId = Id searchId,
                cancellationType,
                isDashboard
              }
      DTrip.Bus -> cancelBus searchId
      DTrip.SharedCab -> CFRFS.cancel (Id searchId) cancellationType isDashboard
  when shouldUpdateJourneyStatus $ do
    journey <- getJourney journeyLeg.journeyId
    updatedLegStatus <- getAllLegsStatus journey Nothing
    when (length updatedLegStatus == 1) $ do
      checkAndMarkTerminalJourneyStatus journey updatedLegStatus
  return ()
  where
    cancelBus searchId =
      JL.cancel $
        BusLegRequestCancel
          BusLegRequestCancelData
            { searchId = Id searchId,
              cancellationType,
              isDashboard
            }

multimodalLegSearchIdAccessLockKey :: Text -> Text
multimodalLegSearchIdAccessLockKey legSearchId = "Multimodal:Leg:SearchIdAccess:" <> legSearchId

canBeSwitched ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    MonadFlow m
  ) =>
  DJourneyLeg.JourneyLeg ->
  DTrip.MultimodalTravelMode ->
  m Bool
canBeSwitched journeyLeg newMode = do
  let currentMode = journeyLeg.mode
  case (currentMode, newMode) of
    (DTrip.Walk, DTrip.Taxi) -> return True
    (DTrip.Taxi, DTrip.Walk) -> return True
    _ -> return False

updateJourneyStatus ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m
  ) =>
  DJourney.Journey ->
  DJourney.JourneyStatus ->
  m ()
updateJourneyStatus journey newStatus = do
  when (newStatus > journey.status) $
    QJourneyExtra.updateStatusAndEndTime newStatus journey.id

extendLeg ::
  (JL.GetStateFlow m r c, m ~ Kernel.Types.Flow.FlowR AppEnv, r ~ AppEnv) =>
  Id DJourney.Journey ->
  JL.ExtendLegStartPoint ->
  Maybe DLocation.LocationAPIEntity ->
  Maybe Int ->
  JL.GetFareResponse ->
  Distance ->
  Seconds ->
  Maybe (Id DBUR.BookingUpdateRequest) ->
  [Spec.ServiceTierType] ->
  [DFRFSQuote.FRFSQuoteType] ->
  m ()
extendLeg journeyId startPoint mbEndLocation mbEndLegOrder fare newDistance newDuration bookingUpdateReqId blacklistedServiceTiers blacklistedFareQuoteTypes = do
  journey <- getJourney journeyId
  endLocation <- maybe (fromMaybeM (InvalidRequest $ "toLocation not found for journeyId: " <> show journey.id.getId) journey.toLocation >>= return . DLoc.makeLocationAPIEntity) return mbEndLocation
  allLegs <- QJourneyLeg.getJourneyLegs journeyId
  now <- getCurrentTime
  case startPoint of
    JL.StartLegOrder startLegOrder -> do
      currentLeg <- find (\leg -> leg.sequenceNumber == startLegOrder) allLegs & fromMaybeM (InvalidRequest $ "Cannot find leg with order: " <> show startLegOrder)
      legsToCancel <-
        case mbEndLegOrder of
          Just endLegOrder -> return $ filter (\leg -> leg.sequenceNumber >= startLegOrder && leg.sequenceNumber < endLegOrder) allLegs
          Nothing -> return $ filter (\leg -> leg.sequenceNumber >= startLegOrder) allLegs
      leg <- mkMultiModalTaxiLeg newDistance newDuration MultiModalTypes.Unspecified currentLeg.startLocation.latitude currentLeg.startLocation.longitude endLocation.lat endLocation.lon (fromMaybe now currentLeg.fromArrivalTime)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = currentLeg.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist currentLeg.merchantOperatingCityId.getId)
      journeyLeg <- JL.mkJourneyLeg startLegOrder (Nothing, leg, Nothing) journey.fromLocation journey.toLocation currentLeg.merchantId currentLeg.merchantOperatingCityId journeyId (Id journey.searchRequestId) riderConfig.maximumWalkDistance (Just fare) Nothing Nothing Nothing [] Nothing
      withJourneyUpdateInProgress journeyId $ do
        forM_ legsToCancel $ \currLeg -> deleteLeg currLeg (SCR.CancellationReasonCode "") False Nothing
        QJourneyLeg.create journeyLeg
        updateJourneyChangeLogCounter journeyId
        addAllLegs journey Nothing [journeyLeg] blacklistedServiceTiers blacklistedFareQuoteTypes Nothing Nothing False
    -- check this code
    JL.StartLocation startlocation -> do
      currentLeg <- find (\leg -> leg.sequenceNumber == startlocation.legOrder) allLegs & fromMaybeM (InvalidRequest $ "Cannot find leg with order: " <> show startlocation.legOrder)
      case currentLeg.mode of
        DTrip.Taxi -> do
          bookingUpdateRequestId <- bookingUpdateReqId & fromMaybeM (InvalidRequest "bookingUpdateReqId not found")
          void $ DEditLocation.postEditResultConfirm (Just journey.riderId, journey.merchantId) bookingUpdateRequestId
          Redis.setExp mkExtendLegKey currentLeg.id 300 --5 mins
        DTrip.Walk -> extendWalkLeg journey startlocation endLocation currentLeg
        _ -> do
          throwError $ InvalidRequest ("Cannot extend leg for mode: " <> show currentLeg.mode)
  where
    extendWalkLeg journey startlocation endLocation currentLeg = do
      now <- getCurrentTime
      leg <- mkMultiModalTaxiLeg newDistance newDuration MultiModalTypes.Unspecified startlocation.location.lat startlocation.location.lon endLocation.lat endLocation.lon now
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = currentLeg.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist currentLeg.merchantOperatingCityId.getId)
      journeyLeg <- JL.mkJourneyLeg currentLeg.sequenceNumber (Nothing, leg, Nothing) journey.fromLocation journey.toLocation currentLeg.merchantId currentLeg.merchantOperatingCityId journeyId (Id journey.searchRequestId) riderConfig.maximumWalkDistance (Just fare) Nothing Nothing Nothing [] Nothing
      withJourneyUpdateInProgress journeyId $ do
        -- fix it properly later
        -- cancelRequiredLegs journey.riderId
        QJourneyLeg.create journeyLeg
        void $ addTaxiLeg journey journeyLeg (mkLocationAddress startlocation.location) (mkLocationAddress endLocation) (\searchId -> QJourneyLeg.updateLegSearchId (Just searchId) journeyLeg.id)
        startJourney journey.riderId [] (Just currentLeg.sequenceNumber) journey Nothing Nothing

    -- cancelRequiredLegs riderId = do
    --   case mbEndLegOrder of
    --     Nothing -> cancelRemainingLegs journeyId False riderId
    --     Just endLegOrder -> do
    --       remainingLegs <- getRemainingLegs journeyId riderId
    --       let legsToCancel = filter (\leg -> leg.order < endLegOrder) remainingLegs
    --       mapM_
    --         ( \leg -> deleteLeg leg (SCR.CancellationReasonCode "") False Nothing
    --         )
    --         legsToCancel

    mkMultiModalTaxiLeg distance duration mode originLat originLon destLat destLon startTime = do
      now <- getCurrentTime
      let newStartTime = max now startTime
      return $
        MultiModalTypes.MultiModalLeg
          { distance,
            duration,
            polyline = Polyline {encodedPolyline = ""},
            mode,
            startLocation = LocationV2 {latLng = LatLngV2 {latitude = originLat, longitude = originLon}},
            endLocation = LocationV2 {latLng = LatLngV2 {latitude = destLat, longitude = destLon}},
            fromStopDetails = Nothing,
            toStopDetails = Nothing,
            routeDetails =
              [ MultiModalTypes.MultiModalRouteDetails
                  { gtfsId = Nothing,
                    longName = Nothing,
                    shortName = Nothing,
                    alternateShortNames = [],
                    color = Nothing,
                    fromStopDetails = Nothing,
                    toStopDetails = Nothing,
                    startLocation = LocationV2 {latLng = LatLngV2 {latitude = originLat, longitude = originLon}},
                    endLocation = LocationV2 {latLng = LatLngV2 {latitude = destLat, longitude = destLon}},
                    subLegOrder = 1,
                    fromArrivalTime = Just newStartTime,
                    fromDepartureTime = Just newStartTime,
                    toArrivalTime = Nothing,
                    toDepartureTime = Nothing
                  }
              ],
            serviceTypes = [],
            agency = Nothing,
            fromArrivalTime = Just newStartTime,
            fromDepartureTime = Just newStartTime,
            toArrivalTime = Nothing,
            toDepartureTime = Nothing,
            entrance = Nothing,
            exit = Nothing,
            providerRouteId = Nothing
          }

    mkExtendLegKey = "Extend:Leg:For:JourneyId-" <> journeyId.getId

    mkLocationAddress DLocation.LocationAPIEntity {..} = LA.LocationAddress {..}

extendLegEstimatedFare ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m,
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  Id DJourney.Journey ->
  JL.ExtendLegStartPoint ->
  Maybe DLocation.LocationAPIEntity ->
  Maybe Int ->
  m APITypes.ExtendLegGetFareResp
extendLegEstimatedFare journeyId startPoint mbEndLocation _ = do
  journey <- getJourney journeyId
  allLegs <- QJourneyLeg.getJourneyLegs journeyId
  (currentLeg, startLocation) <- case startPoint of
    JL.StartLegOrder startLegOrder -> do
      leg <- find (\l -> l.sequenceNumber == startLegOrder) allLegs & fromMaybeM (InvalidRequest $ "Cannot find leg with order: " <> show startLegOrder)
      return (leg, LatLong {lat = leg.startLocation.latitude, lon = leg.startLocation.longitude})
    JL.StartLocation startLocation -> do
      leg <- find (\l -> l.sequenceNumber == startLocation.legOrder) allLegs & fromMaybeM (InvalidRequest $ "Cannot find leg with order: " <> show startLocation.legOrder)
      return (leg, LatLong {lat = startLocation.location.lat, lon = startLocation.location.lon})
  endLocation <- maybe (fromMaybeM (InvalidRequest $ "toLocation not found for journeyId: " <> show journey.id.getId) journey.toLocation >>= return . DLoc.makeLocationAPIEntity) return mbEndLocation
  case currentLeg.mode of
    DTrip.Taxi -> do
      mbBooking <- maybe (pure Nothing) QBooking.findByTransactionId currentLeg.legSearchId
      mbRide <- maybe (pure Nothing) (QRide.findActiveByRBId . (.id)) mbBooking
      case mbRide of
        Just ride -> do
          let editLocReq =
                DRide.EditLocationReq
                  { origin = Nothing,
                    destination = Just $ DRide.EditLocation {gps = LatLong {lat = endLocation.lat, lon = endLocation.lon}, address = getAddress endLocation}
                  }
          editLocResp <- DRide.editLocation ride.id (journey.riderId, currentLeg.merchantId) editLocReq -- handle case if driver declines
          case editLocResp.bookingUpdateRequestId of
            Just bookingUpdateReqId -> do
              searchForUpdateRequest bookingUpdateReqId (5 :: Int) -- can set in config
            Nothing -> throwError (InvalidRequest "bookingUpdateRequestId not found")
        Nothing -> getUpdatedFare journey currentLeg startLocation endLocation
    _ -> getUpdatedFare journey currentLeg startLocation endLocation
  where
    getUpdatedFare ::
      ( CacheFlow m r,
        EsqDBFlow m r,
        EsqDBReplicaFlow m r,
        EncFlow m r,
        Monad m,
        m ~ Kernel.Types.Flow.FlowR AppEnv,
        r ~ AppEnv
      ) =>
      DJourney.Journey ->
      DJourneyLeg.JourneyLeg ->
      LatLong ->
      DLocation.LocationAPIEntity ->
      m APITypes.ExtendLegGetFareResp
    getUpdatedFare journey currentLeg startLocation endLocation = do
      distResp <-
        Maps.getDistance currentLeg.merchantId currentLeg.merchantOperatingCityId (Just journeyId.getId) $
          Maps.GetDistanceReq
            { origin = startLocation,
              destination = LatLong {lat = endLocation.lat, lon = endLocation.lon},
              travelMode = Just Maps.CAR,
              sourceDestinationMapping = Nothing,
              distanceUnit = Meter
            }
      let distance = convertMetersToDistance Meter distResp.distance
      now <- getCurrentTime
      let multiModalLeg = mkMultiModalTaxiLeg distance distResp.duration MultiModalTypes.Unspecified startLocation.lat startLocation.lon endLocation.lat endLocation.lon
      (isFareMandatory, estimatedFare) <- JLI.getFare (Just now) journey.riderId currentLeg.merchantId currentLeg.merchantOperatingCityId Nothing multiModalLeg DTrip.Taxi Nothing [] [] (fromMaybe False journey.isSingleMode) Nothing
      when (isFareMandatory && isNothing estimatedFare) $ throwError (InvalidRequest "Fare is mandatory for this leg, but unavailable")
      return $
        APITypes.ExtendLegGetFareResp
          { totalFare = estimatedFare,
            distance = distance,
            duration = Just distResp.duration,
            bookingUpdateRequestId = Nothing
          }

    searchForUpdateRequest bookingUpdateReqId 0 = throwError (InvalidRequest $ "Maximum number of tries reached for editLocation results for bookingUpdateReqId: " <> show bookingUpdateReqId)
    searchForUpdateRequest bookingUpdateReqId count = do
      bookingUpdateReq <- QBUR.findById bookingUpdateReqId >>= fromMaybeM (InvalidRequest $ "bookingUpdateRequest not found for id: " <> show bookingUpdateReqId)
      case bookingUpdateReq.estimatedFare of
        Nothing -> do
          liftIO $ threadDelaySec $ Seconds {getSeconds = 2} -- can set in config
          searchForUpdateRequest bookingUpdateReqId (count -1)
        Just estimatedFare -> do
          estimatedDistance <- bookingUpdateReq.estimatedDistance & fromMaybeM (InvalidRequest $ "EditLocation distance not Found for bookingUpdateReqId: " <> show bookingUpdateReq.id)
          return $
            APITypes.ExtendLegGetFareResp
              { totalFare = Just JL.GetFareResponse {estimatedMinFare = estimatedFare, estimatedMaxFare = estimatedFare, liveVehicleAvailableServiceTypes = Nothing, possibleRoutes = Nothing},
                distance = convertHighPrecMetersToDistance bookingUpdateReq.distanceUnit estimatedDistance,
                duration = Nothing,
                bookingUpdateRequestId = Just bookingUpdateReq.id
              }

    mkMultiModalTaxiLeg distance duration mode originLat originLon destLat destLon =
      MultiModalTypes.MultiModalLeg
        { distance,
          duration,
          polyline = Polyline {encodedPolyline = ""},
          mode,
          startLocation = LocationV2 {latLng = LatLngV2 {latitude = originLat, longitude = originLon}},
          endLocation = LocationV2 {latLng = LatLngV2 {latitude = destLat, longitude = destLon}},
          fromStopDetails = Nothing,
          toStopDetails = Nothing,
          routeDetails =
            [ MultiModalTypes.MultiModalRouteDetails
                { gtfsId = Nothing,
                  longName = Nothing,
                  shortName = Nothing,
                  alternateShortNames = [],
                  color = Nothing,
                  fromStopDetails = Nothing,
                  toStopDetails = Nothing,
                  startLocation = LocationV2 {latLng = LatLngV2 {latitude = originLat, longitude = originLon}},
                  endLocation = LocationV2 {latLng = LatLngV2 {latitude = destLat, longitude = destLon}},
                  subLegOrder = 1,
                  fromArrivalTime = Nothing,
                  fromDepartureTime = Nothing,
                  toArrivalTime = Nothing,
                  toDepartureTime = Nothing
                }
            ],
          serviceTypes = [],
          agency = Nothing,
          fromArrivalTime = Nothing,
          fromDepartureTime = Nothing,
          toArrivalTime = Nothing,
          toDepartureTime = Nothing,
          entrance = Nothing,
          exit = Nothing,
          providerRouteId = Nothing
        }

    getAddress DLocation.LocationAPIEntity {..} = LA.LocationAddress {..}

switchLeg ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m,
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  Id DJourney.Journey ->
  Id DPerson.Person ->
  APITypes.SwitchLegReq ->
  Maybe Bool ->
  Maybe [Spec.ServiceTierType] ->
  m ()
switchLeg journeyId _ req filterServiceAndJrnyType mbNewServiceTiers = do
  journeyLeg <- QJourneyLeg.getJourneyLeg journeyId req.legOrder
  canSwitch <- canBeSwitched journeyLeg req.newMode
  unless canSwitch $ do throwError (JourneyLegCannotBeSwitched journeyLeg.id.getId)
  let (blacklistedServiceTiers, blacklistedFareQuoteTypes) = getBlacklistedFilters filterServiceAndJrnyType mbNewServiceTiers
  startLocation <- return $ fromMaybe journeyLeg.startLocation req.startLocation
  (newDistance, newDuration) <-
    case req.newMode of
      DTrip.Walk -> do
        newDistanceAndDuration <-
          Maps.getMultimodalWalkDistance journeyLeg.merchantId journeyLeg.merchantOperatingCityId (Just journeyLeg.id.getId) $
            Maps.GetDistanceReq
              { origin = LatLong {lat = startLocation.latitude, lon = startLocation.longitude},
                destination = LatLong {lat = journeyLeg.endLocation.latitude, lon = journeyLeg.endLocation.longitude},
                travelMode = Just Maps.FOOT,
                sourceDestinationMapping = Nothing,
                distanceUnit = Meter
              }
        -- Use OSRM distance but calculate duration using our correct formula
        let calculatedDuration = calculateWalkDuration newDistanceAndDuration.distanceWithUnit
        return (Just newDistanceAndDuration.distanceWithUnit, Just calculatedDuration)
      _ -> return (journeyLeg.distance, journeyLeg.duration)
  journeyLegs <- QJourneyLeg.getJourneyLegs journeyId
  frfsSearches <- mapMaybeM (\leg -> maybe (pure Nothing) (QFRFSSearch.findById . Id) leg.legSearchId) journeyLegs
  let mbEnforceFRFSPass = if any ((== Just True) . (.enforceFRFSPass)) frfsSearches then Just True else Nothing
  let lockKey = multimodalLegSearchIdAccessLockKey journeyId.getId
  Redis.whenWithLockRedis lockKey 5 $ do
    deleteLeg journeyLeg (SCR.CancellationReasonCode "") False Nothing
    newJourneyLeg <- updateJourneyLeg journeyLeg req.newMode startLocation newDistance newDuration
    journey <- getJourney journeyId
    addAllLegs journey Nothing [newJourneyLeg] blacklistedServiceTiers blacklistedFareQuoteTypes Nothing mbEnforceFRFSPass False
  where
    updateJourneyLeg ::
      ( CacheFlow m r,
        EsqDBFlow m r,
        EsqDBReplicaFlow m r,
        EncFlow m r,
        Monad m
      ) =>
      DJourneyLeg.JourneyLeg ->
      DTrip.MultimodalTravelMode ->
      Maps.LatLngV2 ->
      Maybe Distance ->
      Maybe Seconds ->
      m DJourneyLeg.JourneyLeg
    updateJourneyLeg journeyLeg newMode startLocation newDistance newDuration = do
      now <- getCurrentTime
      journeyLegId <- generateGUID
      return $
        journeyLeg
          { DJourneyLeg.distance = newDistance,
            DJourneyLeg.duration = newDuration,
            DJourneyLeg.fromStopDetails =
              case req.originAddress of
                Just originAddress ->
                  case originAddress.area <|> originAddress.title of
                    Just name ->
                      Just
                        MultiModalTypes.MultiModalStopDetails
                          { stopCode = Nothing,
                            platformCode = Nothing,
                            name = Just name,
                            gtfsId = Nothing
                          }
                    Nothing -> journeyLeg.fromStopDetails
                Nothing -> journeyLeg.fromStopDetails,
            DJourneyLeg.id = journeyLegId,
            DJourneyLeg.routeDetails = (\routeDetail -> routeDetail {DRouteDetails.journeyLegId = journeyLegId.getId, DRouteDetails.trackingStatus = Nothing}) <$> journeyLeg.routeDetails,
            DJourneyLeg.mode = newMode,
            DJourneyLeg.liveVehicleAvailableServiceTypes = Nothing,
            DJourneyLeg.startLocation = startLocation,
            DJourneyLeg.toArrivalTime = Nothing,
            DJourneyLeg.estimatedMinFare = Nothing, -- will be updated by on_search
            DJourneyLeg.estimatedMaxFare = Nothing, -- will be updated by on_search
            DJourneyLeg.legPricingId = Nothing, -- will be updated by on_search
            DJourneyLeg.createdAt = now,
            DJourneyLeg.updatedAt = now,
            DJourneyLeg.legSearchId = Nothing, -- will be updated by add Leg
            DJourneyLeg.isDeleted = Just False
          }

mkJourneyChangeLogKey :: Text -> Text
mkJourneyChangeLogKey journeyId = "JCCounter:JId-" <> journeyId

updateJourneyChangeLogCounter :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DJourney.Journey -> m ()
updateJourneyChangeLogCounter journeyId = do
  mbJourneyChangeLogCounter :: Maybe Int <- Redis.safeGet (mkJourneyChangeLogKey journeyId.getId)
  Redis.setExp (mkJourneyChangeLogKey journeyId.getId) (maybe 1 (+ 1) mbJourneyChangeLogCounter) 14400 -- 4 hours

getJourneyChangeLogCounter :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DJourney.Journey -> m Int
getJourneyChangeLogCounter journeyId = do
  mbJourneyChangeLogCounter <- Redis.safeGet (mkJourneyChangeLogKey journeyId.getId)
  return $ fromMaybe 0 mbJourneyChangeLogCounter

generateJourneyInfoResponse :: (CacheFlow m r, EsqDBFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m, ClickhouseFlow m r) => DJourney.Journey -> [JL.LegInfo] -> m APITypes.JourneyInfoResp
generateJourneyInfoResponse journey legs = do
  let estimatedMinFareAmount = sum $ mapMaybe (\leg -> leg.estimatedMinFare <&> (.amount)) legs
  let estimatedMaxFareAmount = sum $ mapMaybe (\leg -> leg.estimatedMaxFare <&> (.amount)) legs
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = journey.merchantOperatingCityId.getId}) Nothing
  let unifiedQrEnabled = fromMaybe False (mbRiderConfig >>= (.unifiedQREnabled))
  let unifiedQR = if unifiedQrEnabled then getUnifiedQR journey legs else Nothing
  let mbCurrency = KP.listToMaybe legs >>= (\leg -> leg.estimatedMinFare <&> (.currency))
  merchantOperatingCity <- QMerchOpCity.findById journey.merchantOperatingCityId
  let merchantOperatingCityName = show . (.city) <$> merchantOperatingCity
  let unifiedQRV2 = getUnifiedQRV2 unifiedQR
  offer <-
    withTryCatch
      "generateJourneyInfoResponse:cumulativeOfferForDisplay"
      ( do
          -- A single booking is priced from its quote: the quote's offer segment,
          -- and its order total unless a pass can apply or was applied (no offered
          -- price then).
          mbSingleBookingQuote <- case (fromMaybe False journey.isSingleMode, legs) of
            (True, [leg]) -> maybe (pure Nothing) (QFRFSQuote.findById . Id) leg.pricingId
            _ -> pure Nothing
          let mbOfferSegment = mbSingleBookingQuote >>= (.offerSegment)
          mbOrderAmount <- case mbSingleBookingQuote of
            Just quote | all (\leg -> null leg.applicablePasses && isNothing leg.appliedPass) legs -> do
              quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId quote.id
              pure $ Just (FRFSUtils.mkFareParameters (FRFSUtils.mkCategoryPriceItemFromQuoteCategories quoteCategories)).totalPrice.amount
            _ -> pure Nothing
          logics <- measureLatency (SOffer.getCumulativeOfferLogics journey.merchantOperatingCityId) "generateJourneyInfo offerLogics"
          measureLatency (SOffer.cumulativeOfferForDisplay logics journey.merchantId journey.riderId journey.merchantOperatingCityId DOrder.FRFSMultiModalBooking (mkPrice mbCurrency estimatedMinFareAmount) mbOrderAmount mbOfferSegment Nothing legs Nothing) "generateJourneyInfo offerDisplay"
      )
      >>= \case
        Left _ -> return Nothing
        Right mbOffer -> return mbOffer
  pure $
    APITypes.JourneyInfoResp
      { estimatedDuration = journey.estimatedDuration,
        estimatedMinFare = mkPriceAPIEntity $ mkPrice mbCurrency estimatedMinFareAmount,
        estimatedMaxFare = mkPriceAPIEntity $ mkPrice mbCurrency estimatedMaxFareAmount,
        estimatedDistance = journey.estimatedDistance,
        journeyStatus = journey.status,
        legs,
        unifiedQR,
        journeyId = journey.id,
        startTime = journey.startTime,
        createdAt = journey.createdAt,
        endTime = journey.endTime,
        merchantOperatingCityName,
        paymentOrderShortId = journey.paymentOrderShortId,
        unifiedQRV2,
        result = Just "Success",
        isSingleMode = journey.isSingleMode,
        offer,
        boardingConfirmationRequired = Nothing,
        boardingDistanceFromBusMeters = Nothing,
        boardingConfirmationReason = Nothing
      }
  where
    getUnifiedQRV2 :: Maybe JL.UnifiedTicketQR -> Maybe JL.UnifiedTicketQRV2
    getUnifiedQRV2 mbUnifiedQR = do
      unifiedQR <- convertUnifiedQRToV2 <$> mbUnifiedQR
      let totalTickets =
            foldr
              ( \leg acc ->
                  case leg.legExtraInfo of
                    JL.Metro info -> acc + length (fromMaybe [] info.tickets)
                    JL.Bus info -> acc + length (fromMaybe [] info.tickets)
                    JL.Subway info -> acc + length (fromMaybe [] info.tickets)
                    _ -> acc
              )
              0
              legs
      -- When direct booking with single ticket, we don't need to return unifiedQRV2 as it is Bloated and makes QR dense
      -- UI simply fallsback to leg.legExtraInfo.tickets to get just the ticket data
      if totalTickets == 1
        then Nothing
        else Just unifiedQR

    convertUnifiedQRToV2 :: JL.UnifiedTicketQR -> JL.UnifiedTicketQRV2
    convertUnifiedQRToV2 unifiedQR =
      JL.UnifiedTicketQRV2
        { version = unifiedQR.version,
          _type = unifiedQR._type,
          txnId = unifiedQR.txnId,
          createdAt = unifiedQR.createdAt,
          cmrl = map convertBookingDataToV2 unifiedQR.cmrl,
          mtc = map convertBookingDataToV2 unifiedQR.mtc
        }

    convertBookingDataToV2 :: JL.BookingData -> JL.BookingDataV2
    convertBookingDataToV2 booking =
      JL.BookingDataV2
        { bookingId = booking.bookingId,
          isRoundTrip = booking.isRoundTrip,
          ticketData = booking.ticketData
        }

generateJourneyStatusResponse ::
  DJourney.Journey ->
  [JL.JourneyLegState] ->
  Flow APITypes.JourneyStatusResp
generateJourneyStatusResponse journey legs = do
  journeyChangeLogCounter <- getJourneyChangeLogCounter journey.id
  return $ APITypes.JourneyStatusResp {legs = concatMap transformLeg legs, journeyStatus = journey.status, journeyPaymentStatus = Nothing, journeyChangeLogCounter}
  where
    transformLeg :: JL.JourneyLegState -> [APITypes.LegStatus]
    transformLeg legState =
      case legState of
        JL.Single legData -> [convert legData]
        JL.Transit legDataList -> map convert legDataList
      where
        convert legData =
          APITypes.LegStatus
            { legOrder = legData.legOrder,
              subLegOrder = legData.subLegOrder,
              status = legData.status,
              bookingStatus = legData.bookingStatus,
              trackingStatus = legData.trackingStatus,
              trackingStatusLastUpdatedAt = legData.trackingStatusLastUpdatedAt,
              userPosition = legData.userPosition,
              vehiclePositions = legData.vehiclePositions,
              mode = legData.mode,
              fleetNo = legData.fleetNo
            }

markLegStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe JL.JourneyLegStatus -> Maybe JMState.TrackingStatus -> DJourneyLeg.JourneyLeg -> Maybe Int -> UTCTime -> m ()
markLegStatus mbStatus trackingStatus journeyLeg mbSubLegOrder trackingStatusUpdateTime = do
  let finalStatus = trackingStatus <|> castJourneyLegStatusToTrackingStatus mbStatus
  whenJust finalStatus $ \status -> do
    JMStateUtils.setJourneyLegTrackingStatus journeyLeg mbSubLegOrder status trackingStatusUpdateTime

    -- TODO :: UI is sending subLegOrder as 0 for Taxi and Walk leg but on Backend subLegOrder starts from 1 always in All modes for consistency, but to handle current UI even if subLegOrder is coming as 0 we are updating with 1
    whenJust mbSubLegOrder $ \subLegOrder -> do
      when (subLegOrder == 0) $ do
        JMStateUtils.setJourneyLegTrackingStatus journeyLeg (Just 1) status trackingStatusUpdateTime
  where
    castJourneyLegStatusToTrackingStatus :: Maybe JL.JourneyLegStatus -> Maybe JMState.TrackingStatus
    castJourneyLegStatusToTrackingStatus = \case
      Just JL.InPlan -> Just JMState.InPlan
      Just JL.Assigning -> Just JMState.InPlan
      Just JL.Booked -> Just JMState.InPlan
      Just JL.AtRiskOfMissing -> Just JMState.InPlan
      Just JL.Missed -> Just JMState.InPlan
      Just JL.Delayed -> Just JMState.InPlan
      Just JL.OnTheWay -> Just JMState.Arriving
      Just JL.Arriving -> Just JMState.AlmostArrived
      Just JL.Arrived -> Just JMState.Arrived
      Just JL.Ongoing -> Just JMState.Ongoing
      Just JL.Finishing -> Just JMState.Finishing
      Just JL.Skipped -> Just JMState.InPlan
      Just JL.Cancelled -> Just JMState.Finished
      Just JL.Completed -> Just JMState.Finished
      Just JL.Failed -> Just JMState.Finished
      Nothing -> Nothing

-- Constants for walk duration calculation
averageSpeedMPSForWalk :: Double
averageSpeedMPSForWalk = 1.39 -- WALK speed in m/s

-- for 2km it takes around 29 minutes
fudgeFactorForWalk :: Double
fudgeFactorForWalk = 1.2

calculateWalkDuration :: Distance -> Seconds
calculateWalkDuration distance =
  let distanceInMeters = distanceToMeters distance
      -- Formula: (distance * fudgeFactor) / averageSpeedMPS
      -- This gives us the correct walk duration in seconds
      walkDurationInSeconds = round $ (fromIntegral distanceInMeters * fudgeFactorForWalk) / averageSpeedMPSForWalk
   in Seconds walkDurationInSeconds

cancelOngoingTaxiLegs ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m,
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  [DJourneyLeg.JourneyLeg] ->
  m ()
cancelOngoingTaxiLegs =
  mapM_
    ( \leg -> do
        case leg.mode of
          DTrip.Taxi -> cancelLeg leg (SCR.CancellationReasonCode "") False Nothing
          _ -> return ()
    )

checkIfAnyTaxiLegOngoing :: (CacheFlow m r, EncFlow m r, EsqDBFlow m r, MonadFlow m) => [DJourneyLeg.JourneyLeg] -> m ()
checkIfAnyTaxiLegOngoing legs = do
  ongoings <- mapM isTaxiLegOngoing legs
  when (or ongoings) $
    throwError (InvalidRequest "You have an Ongoing Taxi Ride. Please complete it before proceeding.")

isTaxiLegOngoing :: (CacheFlow m r, EncFlow m r, EsqDBFlow m r, MonadFlow m) => DJourneyLeg.JourneyLeg -> m Bool
isTaxiLegOngoing journeyLeg = do
  case (journeyLeg.legSearchId, journeyLeg.mode) of
    (Just legSearchId, DTrip.Taxi) -> QBooking.existsByTransactionIdAndStatus legSearchId DBooking.activeBookingStatus
    _ -> return False

markJourneyComplete :: DJourney.Journey -> [DJourneyLeg.JourneyLeg] -> Flow [JL.JourneyLegState]
markJourneyComplete journey legs = do
  cancelOngoingTaxiLegs legs
  now <- getCurrentTime
  mapM_ (\leg -> markAllSubLegsCompleted leg now) legs
  updatedLegStatus <- getAllLegsStatus journey Nothing
  checkAndMarkTerminalJourneyStatus journey updatedLegStatus
  return updatedLegStatus
  where
    -- Helper function to mark all sub-legs as completed for FRFS legs
    markAllSubLegsCompleted :: (CacheFlow m r, EncFlow m r, EsqDBFlow m r, MonadFlow m) => DJourneyLeg.JourneyLeg -> UTCTime -> m ()
    markAllSubLegsCompleted journeyLeg trackingStatusUpdateTime = do
      let subLegOrders = map (\r -> fromMaybe 1 r.subLegOrder) journeyLeg.routeDetails
      case subLegOrders of
        [] -> markLegStatus (Just JL.Completed) (Just JMState.Finished) journeyLeg Nothing trackingStatusUpdateTime
        orders -> mapM_ (\subOrder -> markLegStatus (Just JL.Completed) (Just JMState.Finished) journeyLeg (Just subOrder) trackingStatusUpdateTime) orders

switchFRFSQuoteTier ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m,
    Hedis.HedisLTSFlowEnv r,
    HasKafkaProducer r,
    HasShortDurationRetryCfg r c
  ) =>
  DJourneyLeg.JourneyLeg ->
  Id DFRFSQuote.FRFSQuote ->
  m ()
switchFRFSQuoteTier journeyLeg quoteId = switchFRFSQuoteTierUtil journeyLeg quoteId

getLegTierOptions ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Monad m,
    Hedis.HedisLTSFlowEnv r,
    HasKafkaProducer r,
    HasShortDurationRetryCfg r c
  ) =>
  DJourneyLeg.JourneyLeg ->
  Bool ->
  m [DRouteDetails.AvailableRoutesByTier]
getLegTierOptions journeyLeg enableSuburbanRoundTrip = getLegTierOptionsUtil journeyLeg enableSuburbanRoundTrip

buildPastTicketSummary :: DJourney.Journey -> Flow (Maybe APITypes.PastTicketSummary)
buildPastTicketSummary journey = do
  journeyLegs <- sortOn (.sequenceNumber) <$> QJourneyLeg.getJourneyLegs journey.id
  legs <- forM journeyLegs $ \journeyLeg -> do
    mbBooking <-
      if DTrip.isFrfsTransitMode journeyLeg.mode
        then maybe (pure Nothing) (QTBooking.findBySearchId . Id) journeyLeg.legSearchId
        else pure Nothing
    validities <- maybe (pure []) (\booking -> map (.validTill) <$> QFRFSTicket.findAllByTicketBookingId booking.id) mbBooking
    pure (journeyLeg, mbBooking, validities)
  let bookings = [booking | (_, Just booking, _) <- legs]
      transitStops = mapMaybe (\(journeyLeg, mbBooking, _) -> legStops journeyLeg mbBooking) legs
      fares = map bookingFare bookings
  bookingPayments <- concat <$> mapM (QFRFSTicketBookingPayment.findAllTBPByBookingId . (.id)) bookings
  paymentOrders <- mapMaybeM QPaymentOrder.findById (ordNub $ map (.paymentOrderId) bookingPayments)
  refunds <- concat <$> mapM (HQRefunds.findAllByOrderId . (.shortId)) paymentOrders
  pure $
    if null legs
      then Nothing
      else
        Just
          APITypes.PastTicketSummary
            { journeyId = journey.id,
              journeyStatus = journey.status,
              startTime = (KP.listToMaybe bookings >>= (.startTime)) <|> journey.startTime,
              createdAt = journey.createdAt,
              isSingleMode = journey.isSingleMode,
              validUntil = KP.maximumMay (concat [validities | (_, _, validities) <- legs]),
              paymentOrderShortId = journey.paymentOrderShortId,
              fromStopName = KP.listToMaybe transitStops >>= fst,
              toStopName = KP.lastMay transitStops >>= snd,
              farePaid = case fares of
                [] -> Nothing
                (_, currency) : _ -> Just PriceAPIEntity {amount = sum (map fst fares), currency},
              passApplied = any (\booking -> booking.overrideType == Just DFRFSBooking.PassOverride) bookings,
              legs = map (\(journeyLeg, mbBooking, _) -> legSummary journeyLeg mbBooking) legs,
              refunds = map refundInfo refunds
            }
  where
    refundInfo refund = JL.LegRefundInfo {id = refund.id, amount = refund.refundAmount, status = refund.status, arn = refund.arn, completedAt = refund.completedAt, updatedAt = refund.updatedAt, createdAt = refund.createdAt}

    bookingFare booking = case (booking.overrideType, booking.overriddenAmount) of
      (Just DFRFSBooking.PassOverride, Just overridden) -> (overridden, booking.totalPrice.currency)
      _ -> (booking.totalPrice.amount, booking.totalPrice.currency)

    fromName route mbBooking = route.fromStopName <|> (mbBooking >>= (.fromStationName))
    toName route mbBooking = route.toStopName <|> (mbBooking >>= (.toStationName))

    legStops journeyLeg mbBooking
      | DTrip.isFrfsTransitMode journeyLeg.mode = (\firstRoute lastRoute -> (fromName firstRoute mbBooking, toName lastRoute mbBooking)) <$> KP.listToMaybe journeyLeg.routeDetails <*> KP.lastMay journeyLeg.routeDetails
      | otherwise = Nothing

    serviceTierType mbBooking = do
      booking <- mbBooking
      routeStations <- decodeFromText =<< booking.routeStationsJson :: Maybe [APITypes.FRFSRouteStationsAPI]
      (._type) <$> KP.listToMaybe (mapMaybe (.vehicleServiceTier) routeStations)

    legSummary journeyLeg mbBooking =
      let order = journeyLeg.sequenceNumber
          firstRoute = KP.listToMaybe journeyLeg.routeDetails
       in case journeyLeg.mode of
            DTrip.Metro ->
              APITypes.MetroLeg
                APITypes.MetroTicketLegSummary
                  { order,
                    routes = map (\route -> APITypes.MetroTicketRouteSummary {lineColor = route.routeColorName, lineColorCode = route.routeColorCode}) journeyLeg.routeDetails
                  }
            DTrip.Subway ->
              APITypes.SubwayLeg
                APITypes.SubwayTicketLegSummary
                  { order,
                    trainNumber = (firstRoute >>= (.routeShortName)) <|> (mbBooking >>= (.routeName)),
                    serviceTierType = serviceTierType mbBooking
                  }
            DTrip.Walk -> APITypes.WalkLeg APITypes.WalkTicketLegSummary {order}
            DTrip.Taxi -> APITypes.TaxiLeg APITypes.TaxiTicketLegSummary {order}
            _ ->
              APITypes.BusLeg
                APITypes.BusTicketLegSummary
                  { order,
                    routeName = (firstRoute >>= (.routeShortName)) <|> (mbBooking >>= (.routeName)),
                    serviceTierType = serviceTierType mbBooking
                  }
