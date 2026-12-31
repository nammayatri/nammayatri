module Domain.Action.UI.FRFSTicketService where

import qualified API.Types.UI.CRIS as Fields
import qualified API.Types.UI.FRFSInternal as FRFSInternal
import API.Types.UI.FRFSTicketService
import qualified API.Types.UI.FRFSTicketService as FRFSTicketService
import qualified API.Types.UI.FRFSTicketService as SeatWithStatus (SeatWithStatus (..))
import qualified API.Types.UI.MultimodalConfirm
import BecknV2.FRFS.Enums hiding (END, START)
import qualified BecknV2.FRFS.Enums as Spec
import BecknV2.FRFS.Utils
import qualified BecknV2.OnDemand.Enums as Enums
import Control.Monad.Extra hiding (fromMaybeM)
import qualified Data.HashMap.Strict as HashMap
import Data.List (groupBy, nub, nubBy, partition)
import qualified Data.List.NonEmpty as NonEmpty hiding (groupBy, map, nub, nubBy)
import Data.List.Split (chunksOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text
import qualified Data.Time as Time
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Action.UI.Feedback as DFeedback
import qualified Domain.Action.UI.Person as Fields
import Domain.Types.BecknConfig
import qualified Domain.Types.BookingCancellationReason as DBCR
import Domain.Types.FRFSConfig
import qualified Domain.Types.FRFSQuote as DFRFSQuote
import qualified Domain.Types.FRFSQuoteCategory as Fields
import Domain.Types.FRFSQuoteCategoryType
import Domain.Types.FRFSRouteDetails
import qualified Domain.Types.FRFSSearch
import qualified Domain.Types.FRFSSearch as DFRFSSearch
import qualified Domain.Types.FRFSTicket as Fields
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketBookingFeedback as DFRFSTicketBookingFeedback
import qualified Domain.Types.FRFSTicketBookingPayment as DFRFSTicketBookingPayment
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketStatus as DFRFSTicket
import qualified Domain.Types.FRFSVehicleServiceTier as Fields
import qualified Domain.Types.FeedbackForm as DFF
import qualified Domain.Types.FleetOperatorTripAction as FOTripAction
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Journey as DJourney
import qualified Domain.Types.JourneyLeg as DJL
import Domain.Types.Merchant
import qualified Domain.Types.Merchant as Merchant
import Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PartnerOrganization as DPO
import qualified Domain.Types.Pass as Fields
import qualified Domain.Types.PassOverrideConfig as DPassOverrideConfig
import qualified Domain.Types.Person
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonStats as Fields
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as Fields
import qualified Domain.Types.Route as Route
import qualified Domain.Types.RouteDetails as Fields
import Domain.Types.RouteDetailsAPI (mkRouteDetail)
import qualified Domain.Types.RouteStopMapping as RouteStopMapping
import Domain.Types.Station
import Domain.Types.StationType
import Domain.Types.TranslationKeys (RiderPushKey (..))
import qualified Domain.Types.VehicleSeatLayoutMapping as DVSLM
import Domain.Utils (mapConcurrently)
import qualified Environment
import EulerHS.Prelude hiding (all, and, any, concatMap, elem, find, foldr, forM_, fromList, groupBy, hoistMaybe, id, length, map, mapM_, maximum, minimumBy, notElem, null, readMaybe, sum, toList, whenJust)
import qualified ExternalBPP.CallAPI.Cancel as CallExternalBPP
import qualified ExternalBPP.CallAPI.Search as CallExternalBPP
import qualified ExternalBPP.CallAPI.Select as CallExternalBPP
import qualified ExternalBPP.CallAPI.Types as CallExternalBPP
import qualified ExternalBPP.CallAPI.Verify as CallExternalBPP
import ExternalBPP.ExternalAPI.CallAPI as CallAPI
import ExternalBPP.ExternalAPI.Subway.CRIS.RouteFareV3 as RouteFareV3
import ExternalBPP.ExternalAPI.Subway.CRIS.SDKData
import Kernel.Beam.Functions as B
import Kernel.External.Encryption
import qualified Kernel.External.Maps.Google.MapsClient.Types as Fields
import Kernel.External.Maps.Interface.Types
import qualified Kernel.External.Maps.Types
import Kernel.External.MasterCloudForward (HasMasterCloudForwarder)
import Kernel.External.MultiModal.Utils
import qualified Kernel.External.Payment.Interface.Types as KPayment
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude hiding (whenJust)
import Kernel.Sms.Config (SmsConfig)
import qualified Kernel.Storage.Esqueleto as DB
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import qualified Kernel.Types.TimeBound as DTB
import Kernel.Types.Version (CloudType)
import qualified Kernel.Utils.CalculateDistance as CD
import Kernel.Utils.Common hiding (mkPrice)
import Kernel.Utils.DatastoreLatencyCalculator (withTimeAPI)
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.JourneyModule.RouteServiceability as JMRouteServiceability
import qualified Lib.JourneyModule.State.Types as JMState
import qualified Lib.JourneyModule.Types as JMTypes
import qualified Lib.JourneyModule.Utils as JMU
import qualified Lib.JourneyModule.Utils as JourneyUtils
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DPaymentOrder
import qualified Lib.Payment.Domain.Types.PaymentTransaction as DPaymentTransaction
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as QPaymentTransaction
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as QRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.External.Nandi.Flow as NandiFlow
import SharedLogic.External.Nandi.Types (GimsCurrentTripDetailsReq (..), GimsOperationAnchor (..), GimsTripAction (..), GimsTripActionReq (..), GimsTripInfo (..), MetroHopLeg (..), StopInfo (..), StopSchedule (..))
import qualified SharedLogic.FRFSCancel as FRFSCancel
import qualified SharedLogic.FRFSCancelJourney as FRFSCancelJourney
import SharedLogic.FRFSConfirm
import qualified SharedLogic.FRFSLiveTrip as FRFSLiveTrip
import qualified SharedLogic.FRFSPassInstantBook as PassInstantBook
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import qualified SharedLogic.FRFSReschedule as FRFSReschedule
import qualified SharedLogic.FRFSSeatBooking as SeatBooking
import SharedLogic.FRFSStatus
import SharedLogic.FRFSUtils
import SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.Offer as SOffer
import qualified SharedLogic.OnePass as OnePass
import qualified SharedLogic.PTCircuitBreaker as PTCircuitBreaker
import SharedLogic.RoutePassPricing (stopNameForError)
import qualified SharedLogic.Scheduler.Jobs.FRFSSeatHoldReaper as SeatHold
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.BecknConfig as CQBC
import qualified Storage.CachedQueries.FRFSVehicleServiceTier as CQFRFSVehicleServiceTier
import qualified Storage.CachedQueries.FeedbackForm as CQFF
import qualified Storage.CachedQueries.IntegratedBPPConfig as CQIBC
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MultiModalBus as CQMMB
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.CachedQueries.Pass as CQPass
import qualified Storage.CachedQueries.Person as CQP
import qualified Storage.CachedQueries.Seat as CQSeat
import qualified Storage.CachedQueries.VehicleSeatLayoutMappingExtra as CQVehicleSeatLayoutMapping
import Storage.ConfigPilot.Config.BecknConfig (BecknConfigDimensions (..))
import Storage.ConfigPilot.Config.FRFSConfig (FRFSConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.FRFSQuote as QFRFSQuote
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory
import qualified Storage.Queries.FRFSSearch as QFRFSSearch
import qualified Storage.Queries.FRFSTicket as QFRFSTicket
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import qualified Storage.Queries.FRFSTicketBookingFeedback as QFRFSTicketBookingFeedback
import qualified Storage.Queries.FRFSTicketBookingPayment as QFRFSTicketBookingPayment
import qualified Storage.Queries.Journey as QJourney
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Storage.Queries.RouteDetails as QRouteDetails
import qualified Storage.Queries.SeatLayout as QSeatLayout
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Maps as Maps
import Tools.Metrics.BAPMetrics (HasBAPMetrics)
import qualified Tools.Metrics.BAPMetrics as Metrics
import qualified Tools.MultiModal as MM
import qualified Tools.Notifications as Notifications
import qualified Tools.Payment as Payment
import qualified UrlShortner.Common as UrlShortner

getFrfsRoutes ::
  (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Maybe Text ->
  Maybe DIBC.PlatformType ->
  Maybe Text ->
  Context.City ->
  Spec.VehicleCategory ->
  Environment.Flow [API.Types.UI.FRFSTicketService.FRFSRouteAPI]
getFrfsRoutes (_personId, _mId) mbEndStationCode mbPlatformType mbStartStationCode _city _vehicleType = do
  merchantOpCity <- CQMOC.findByMerchantIdAndCity _mId _city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> _mId.getId <> "-city-" <> show _city)
  let platformType = fromMaybe DIBC.APPLICATION mbPlatformType
  integratedBPPConfigs <- SIBC.findAllIntegratedBPPConfig merchantOpCity.id (frfsVehicleCategoryToBecknVehicleCategory _vehicleType) platformType
  SIBC.fetchAllIntegratedBPPConfigResult integratedBPPConfigs $ \integratedBPPConfig ->
    case (mbStartStationCode, mbEndStationCode) of
      (Just startStationCode, Just endStationCode) -> do
        routesInfo <- getPossibleRoutesBetweenTwoStops startStationCode endStationCode integratedBPPConfig
        return $
          map
            ( \routeInfo ->
                let stops =
                      ( mapWithIndex
                          ( \idx stop ->
                              FRFSStationAPI
                                { name = Just stop.stopName,
                                  code = stop.stopCode,
                                  routeCodes = Nothing,
                                  lat = Just stop.stopPoint.lat,
                                  lon = Just stop.stopPoint.lon,
                                  stationType = Just (if idx == 0 then START else if maybe False (\stops' -> idx < length stops') routeInfo.stops then INTERMEDIATE else END),
                                  sequenceNum = Just stop.sequenceNum,
                                  address = Nothing,
                                  timeTakenToTravelUpcomingStop = Nothing,
                                  distance = Nothing,
                                  color = Nothing,
                                  routeDetails = Nothing,
                                  towards = Nothing,
                                  integratedBppConfigId = integratedBPPConfig.id,
                                  parentStopCode = Nothing,
                                  unserviceable = stop.unserviceable,
                                  offRouteLine = stop.offRouteLine
                                }
                          )
                      )
                        <$> routeInfo.stops
                 in FRFSTicketService.FRFSRouteAPI
                      { code = routeInfo.route.code,
                        shortName = routeInfo.route.shortName,
                        longName = routeInfo.route.longName,
                        startPoint = routeInfo.route.startPoint,
                        endPoint = routeInfo.route.endPoint,
                        totalStops = routeInfo.totalStops,
                        stops = stops,
                        timeBounds = Just routeInfo.route.timeBounds,
                        waypoints = Nothing,
                        integratedBppConfigId = integratedBPPConfig.id,
                        availableServiceTiers = Nothing
                      }
            )
            routesInfo
      _ -> do
        routes <- OTPRest.getRoutesByVehicleType integratedBPPConfig _vehicleType
        return $
          map
            ( \Route.Route {..} -> FRFSTicketService.FRFSRouteAPI {totalStops = Nothing, stops = Nothing, waypoints = Nothing, timeBounds = Nothing, integratedBppConfigId = integratedBPPConfig.id, availableServiceTiers = Nothing, ..}
            )
            routes
  where
    mapWithIndex f xs = zipWith f [0 ..] xs

mapWithIndexForRoute :: (Int -> a -> b) -> [a] -> [b]
mapWithIndexForRoute f xs = zipWith f [0 ..] xs

toFRFSRouteAPI :: DIBC.IntegratedBPPConfig -> RouteStopInfo -> FRFSTicketService.FRFSRouteAPI
toFRFSRouteAPI integratedBPPConfig routeInfo =
  let stops =
        ( mapWithIndexForRoute
            ( \idx stop ->
                FRFSStationAPI
                  { name = Just stop.stopName,
                    code = stop.stopCode,
                    routeCodes = Nothing,
                    lat = Just stop.stopPoint.lat,
                    lon = Just stop.stopPoint.lon,
                    stationType = Just (if idx == 0 then START else if maybe False (\stops' -> idx < length stops' - 1) routeInfo.stops then INTERMEDIATE else END),
                    sequenceNum = Just stop.sequenceNum,
                    address = Nothing,
                    timeTakenToTravelUpcomingStop = Nothing,
                    distance = Nothing,
                    color = Nothing,
                    routeDetails = Nothing,
                    towards = Nothing,
                    integratedBppConfigId = integratedBPPConfig.id,
                    parentStopCode = Nothing,
                    unserviceable = stop.unserviceable,
                    offRouteLine = stop.offRouteLine
                  }
            )
        )
          <$> routeInfo.stops
   in FRFSTicketService.FRFSRouteAPI
        { code = routeInfo.route.code,
          shortName = routeInfo.route.shortName,
          longName = routeInfo.route.longName,
          startPoint = routeInfo.route.startPoint,
          endPoint = routeInfo.route.endPoint,
          totalStops = routeInfo.totalStops,
          stops = stops,
          timeBounds = Just routeInfo.route.timeBounds,
          waypoints = Nothing,
          integratedBppConfigId = integratedBPPConfig.id,
          availableServiceTiers = Nothing
        }

getFrfsRoutesV2 ::
  (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Maybe Text ->
  Maybe DIBC.PlatformType ->
  Maybe Spec.ServiceTierType ->
  Maybe Text ->
  Context.City ->
  Spec.VehicleCategory ->
  Environment.Flow [API.Types.UI.FRFSTicketService.FRFSJourneyRouteAPI]
getFrfsRoutesV2 (_personId, _mId) mbEndStationCode mbPlatformType mbServiceTier mbStartStationCode _city _vehicleType = do
  merchantOpCity <- CQMOC.findByMerchantIdAndCity _mId _city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> _mId.getId <> "-city-" <> show _city)
  let platformType = fromMaybe DIBC.APPLICATION mbPlatformType
      -- A route may run more than one tier (route.applicableServiceTypes); serviceTierType alone is Nothing then.
      tierMatches route = maybe True (\tier -> tier `elem` fromMaybe (maybeToList route.serviceTierType) route.applicableServiceTypes) mbServiceTier
  integratedBPPConfigs <- SIBC.findAllIntegratedBPPConfig merchantOpCity.id (frfsVehicleCategoryToBecknVehicleCategory _vehicleType) platformType
  SIBC.fetchAllIntegratedBPPConfigResult integratedBPPConfigs $ \integratedBPPConfig ->
    case (mbStartStationCode, mbEndStationCode) of
      (Just startStationCode, Just endStationCode) -> do
        directRoutesInfo <- filter (tierMatches . (.route)) <$> getPossibleRoutesBetweenEquivalentStops startStationCode endStationCode integratedBPPConfig
        let directJourneys = map (\routeInfo -> FRFSTicketService.FRFSJourneyRouteAPI {legs = [FRFSTicketService.FRFSRouteLegAPI {legRoute = toFRFSRouteAPI integratedBPPConfig routeInfo, interchangeStopCode = Nothing, serviceTierType = routeInfo.route.serviceTierType, applicableServiceTypes = routeInfo.route.applicableServiceTypes}]}) directRoutesInfo
        if not (null directJourneys) || _vehicleType /= Spec.METRO
          then return directJourneys
          else do
            eHopJourneys <- try @_ @SomeException $ OTPRest.getMetroHop integratedBPPConfig startStationCode endStationCode
            case fmap (filter (not . null)) <$> eHopJourneys of
              Right (Just hopJourneys@(_ : _)) -> do
                logInfo $ "Metro hop journeys for " <> startStationCode <> " -> " <> endStationCode <> ": " <> show (map (map (.routeCode)) hopJourneys)
                catMaybes
                  <$> mapConcurrently
                    ( \hopJourney ->
                        try @_ @SomeException (buildHopJourney integratedBPPConfig mbServiceTier hopJourney)
                          >>= either
                            ( \err -> do
                                logError $ "Dropping metro hop journey after resolution failure: " <> show err
                                return Nothing
                            )
                            return
                    )
                    hopJourneys
              Right _ -> return []
              Left err -> do
                logError $ "Metro hop lookup failed for " <> startStationCode <> " -> " <> endStationCode <> ", returning no routes for this provider: " <> show err
                return []
      _ -> do
        routes <- filter tierMatches <$> OTPRest.getRoutesByVehicleType integratedBPPConfig _vehicleType
        return $
          map
            ( \Route.Route {..} ->
                FRFSTicketService.FRFSJourneyRouteAPI
                  { legs =
                      [ FRFSTicketService.FRFSRouteLegAPI
                          { legRoute = FRFSTicketService.FRFSRouteAPI {totalStops = Nothing, stops = Nothing, waypoints = Nothing, timeBounds = Nothing, integratedBppConfigId = integratedBPPConfig.id, availableServiceTiers = Nothing, ..},
                            interchangeStopCode = Nothing,
                            serviceTierType,
                            applicableServiceTypes
                          }
                      ]
                  }
            )
            routes

getPossibleRoutesBetweenEquivalentStops :: Text -> Text -> DIBC.IntegratedBPPConfig -> Environment.Flow [RouteStopInfo]
getPossibleRoutesBetweenEquivalentStops startStationCode endStationCode integratedBPPConfig = do
  startStationCodes <- OTPRest.getEquivalentStopCodes startStationCode integratedBPPConfig
  nubBy ((==) `on` (.route.code)) . concat
    <$> mapConcurrently (\code -> getPossibleRoutesBetweenTwoStops code endStationCode integratedBPPConfig) startStationCodes

buildHopJourney :: DIBC.IntegratedBPPConfig -> Maybe Spec.ServiceTierType -> [MetroHopLeg] -> Environment.Flow (Maybe FRFSTicketService.FRFSJourneyRouteAPI)
buildHopJourney integratedBPPConfig mbServiceTier hopLegs = do
  let lastIdx = length hopLegs - 1
  legs <-
    mapConcurrently
      ( \(idx, hopLeg) ->
          try @_ @SomeException (buildHopLeg integratedBPPConfig mbServiceTier (idx == lastIdx) hopLeg)
            >>= either
              ( \err -> do
                  logError $ "Metro hop leg resolution failed: " <> hopLeg.routeCode <> " - " <> show err
                  return Nothing
              )
              return
      )
      (zip [0 ..] hopLegs)
  if any isNothing legs
    then do
      logError $ "Dropping metro hop journey with an unresolved leg: " <> show (map (.routeCode) hopLegs)
      return Nothing
    else return $ Just FRFSTicketService.FRFSJourneyRouteAPI {legs = catMaybes legs}

buildHopLeg :: DIBC.IntegratedBPPConfig -> Maybe Spec.ServiceTierType -> Bool -> MetroHopLeg -> Environment.Flow (Maybe FRFSTicketService.FRFSRouteLegAPI)
buildHopLeg integratedBPPConfig mbServiceTier isLastLeg hopLeg = do
  routesInfo <- getPossibleRoutesBetweenEquivalentStops hopLeg.srcStopCode hopLeg.destStopCode integratedBPPConfig
  -- A stop pair can be served by more than one line, so an unmatched hop leg must be dropped
  -- rather than resolved to whichever route happens to come first. A route that doesn't carry
  -- the requested service tier is unmatched the same way.
  let tierMatches ri = maybe True (\tier -> tier `elem` fromMaybe (maybeToList ri.route.serviceTierType) ri.route.applicableServiceTypes) mbServiceTier
      mbRouteInfo = find (\ri -> (ri.route.code == hopLeg.routeCode || ri.route.code `elem` hopLeg.alternateRouteCodes) && tierMatches ri) routesInfo
      interchangeStopCode = if isLastLeg then Nothing else Just hopLeg.destStopCode
  case mbRouteInfo of
    Just routeInfo -> return $ Just FRFSTicketService.FRFSRouteLegAPI {legRoute = toFRFSRouteAPI integratedBPPConfig routeInfo, interchangeStopCode, serviceTierType = routeInfo.route.serviceTierType, applicableServiceTypes = routeInfo.route.applicableServiceTypes}
    Nothing -> do
      -- Bare route metadata (no stops) isn't used here, since it would skip the stop-membership, direction and serviceability checks getPossibleRoutesBetweenTwoStops performs.
      logError $ "Metro hop leg not currently serviceable between " <> hopLeg.srcStopCode <> " and " <> hopLeg.destStopCode <> " for route " <> hopLeg.routeCode
      return Nothing

data StationResult = StationResult
  { code :: Kernel.Prelude.Text,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routeCodes :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    lat :: Double,
    lon :: Double,
    stationType :: Maybe StationType,
    sequenceNum :: Maybe Int,
    parentStopCode :: Maybe Kernel.Prelude.Text,
    -- carried through the distance lookup, so a stop keeps them with its distance
    unserviceable :: Maybe Bool,
    offRouteLine :: Maybe Bool
  }
  deriving (Generic, Show, ToJSON)

instance HasCoordinates StationResult where
  getCoordinates stop = LatLong (stop.lat) (stop.lon)

-- | The tiers GIMS has seen on the route lately, else its fixed one. Recent history, so a listed tier may have no bus now.
routeServiceTiers ::
  Id DMOC.MerchantOperatingCity ->
  DIBC.IntegratedBPPConfig ->
  Route.Route ->
  Environment.Flow (Maybe [API.Types.UI.FRFSTicketService.FRFSServiceTierAPI])
routeServiceTiers merchantOperatingCityId integratedBPPConfig route = do
  let tiers = case nub (fromMaybe [] route.applicableServiceTypes) of
        [] -> maybeToList route.serviceTierType
        applicable -> applicable
  if null tiers
    then pure Nothing
    else do
      names <- map (\t -> (t._type, t.shortName)) <$> CQFRFSVehicleServiceTier.findAllByMerchantOperatingCityIdAndIntegratedBPPConfigId merchantOperatingCityId integratedBPPConfig.id
      pure . Just $ map (\tier -> FRFSTicketService.FRFSServiceTierAPI {serviceTierType = tier, name = lookup tier names}) tiers

getFrfsRoute ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Text ->
  Maybe (Kernel.Types.Id.Id DIBC.IntegratedBPPConfig) ->
  Maybe DIBC.PlatformType ->
  Context.City ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.Flow API.Types.UI.FRFSTicketService.FRFSRouteAPI
getFrfsRoute (_personId, _mId) routeCode mbIntegratedBPPConfigId _platformType _mbCity vehicleType = do
  merchantOpCity <- CQMOC.findByMerchantIdAndCity _mId _mbCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> _mId.getId <> "-city-" <> show _mbCity)
  let platformType = fromMaybe DIBC.APPLICATION _platformType
  integratedBPPConfig <- SIBC.findIntegratedBPPConfig mbIntegratedBPPConfigId merchantOpCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicleType) platformType
  route <- OTPRest.getRouteByRouteId integratedBPPConfig routeCode >>= fromMaybeM (RouteNotFound routeCode)
  routeStops <- OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig
  currentTime <- getCurrentTime
  let serviceableStops = DTB.findBoundedDomain routeStops currentTime ++ filter (\stop -> stop.timeBounds == DTB.Unbounded) routeStops
      stopsSortedBySequenceNumber = sortBy (compare `on` RouteStopMapping.sequenceNum) serviceableStops
      firstStop = listToMaybe stopsSortedBySequenceNumber
  stops <-
    if isJust firstStop
      then do
        -- Use the new getExampleTrip API to get trip details directly
        tripDetails <- OTPRest.getExampleTrip integratedBPPConfig route.code
        case tripDetails of
          Just tripInfo -> do
            -- Convert TripStopDetail to the format expected by the existing logic
            let tripStops = tripInfo.stops
                -- Create schedule-like data from TripStopDetail
                stopSchedules = map (\stop -> StopSchedule stop.stopCode stop.scheduledArrival stop.scheduledDeparture stop.stopPosition) tripStops
                -- Create stop info-like data from TripStopDetail using the new fields
                stopInfos = map (\stop -> StopInfo stop.stopId stop.stopCode (fromMaybe stop.stopCode stop.stopName) stop.stopPosition stop.lat stop.lon) tripStops
                hashmapSchedule = HashMap.fromList $ map (\stop -> (stop.stopCode, stop)) stopSchedules
                hashmapStop = HashMap.fromList $ map (\stop -> (stop.stopCode, stop)) stopInfos
            foldM
              ( \processedStops stop -> do
                  let stopSchedule = HashMap.lookup stop.stopCode hashmapSchedule
                      stopInfo = HashMap.lookup stop.stopCode hashmapStop
                  let (_, timeTakenToTravelUpcomingStop) =
                        case processedStops of
                          (nextStopSchedule, _) : _ ->
                            -- Calculate time from current stop to next stop
                            case (stopSchedule, nextStopSchedule) of
                              (Just currentSchedule, Just nextSchedule) ->
                                let currentDepartureTime = secondsToTimeOfDay' currentSchedule.arrivalTime
                                    nextArrivalTime = secondsToTimeOfDay' nextSchedule.arrivalTime
                                 in (stopSchedule, Just $ diffTimeOfDay currentDepartureTime nextArrivalTime)
                              _ -> (stopSchedule, Nothing)
                          [] -> (stopSchedule, Just 0) -- Last stop (processed in reverse)
                  case stopInfo of
                    Just info ->
                      return $
                        ( stopSchedule,
                          FRFSStationAPI
                            { name = Just info.stopName,
                              code = info.stopCode,
                              routeCodes = Just [route.code],
                              lat = Just info.lat,
                              lon = Just info.lon,
                              timeTakenToTravelUpcomingStop = Seconds <$> timeTakenToTravelUpcomingStop,
                              stationType = Nothing,
                              sequenceNum = Just info.sequenceNum,
                              address = Nothing,
                              distance = Nothing,
                              color = route.color,
                              routeDetails = Just route.longName,
                              towards = Nothing,
                              integratedBppConfigId = integratedBPPConfig.id,
                              parentStopCode = Nothing,
                              unserviceable = stop.unserviceable,
                              offRouteLine = stop.offRouteLine
                            }
                        ) :
                        processedStops
                    Nothing -> return processedStops
              )
              []
              (reverse stopsSortedBySequenceNumber)
          Nothing -> return []
      else return []

  let polylineWaypoints = route.polyline <&> decode <&> fmap (\point -> LatLong {lat = point.latitude, lon = point.longitude})
      (stations, waypoints') = (map snd stops, polylineWaypoints)
  availableServiceTiers <- routeServiceTiers merchantOpCity.id integratedBPPConfig route
  return $
    FRFSTicketService.FRFSRouteAPI
      { code = route.code,
        shortName = route.shortName,
        longName = route.longName,
        startPoint = route.startPoint,
        endPoint = route.endPoint,
        totalStops = Just $ length stations,
        stops = Just stations,
        timeBounds = Just route.timeBounds,
        waypoints = waypoints',
        integratedBppConfigId = integratedBPPConfig.id,
        availableServiceTiers
      }
  where
    secondsToTimeOfDay' :: Int -> TimeOfDay
    secondsToTimeOfDay' seconds =
      let totalSeconds = seconds `mod` 86400
          hours :: Int = totalSeconds `div` 3600
          minutes :: Int = (totalSeconds `mod` 3600) `div` 60
          secs = fromIntegral $ totalSeconds `mod` 60
       in Time.TimeOfDay hours minutes secs

    diffTimeOfDay :: TimeOfDay -> TimeOfDay -> Int
    diffTimeOfDay t1 t2 = round $ toRational (Time.timeOfDayToTime t2 - Time.timeOfDayToTime t1)

getFrfsStations ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Context.City ->
  Kernel.Prelude.Maybe Text ->
  Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe DIBC.PlatformType ->
  Kernel.Prelude.Maybe Text ->
  Kernel.Prelude.Maybe Text ->
  Spec.VehicleCategory ->
  Environment.Flow [API.Types.UI.FRFSTicketService.FRFSStationAPI]
getFrfsStations (_personId, mId) mbCity mbEndStationCode mbOrigin minimalData _platformType mbRouteCode mbStartStationCode vehicleType_ = do
  merchantOpCity <-
    case mbCity of
      Nothing ->
        CQMOC.findById (Id "407c445a-2200-c45f-8d67-6f6dbfa28e73")
          >>= fromMaybeM (MerchantOperatingCityNotFound "merchantOpCityId-407c445a-2200-c45f-8d67-6f6dbfa28e73")
      Just city ->
        CQMOC.findByMerchantIdAndCity mId city
          >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> mId.getId <> "-city-" <> show city)
  let platformType = fromMaybe DIBC.APPLICATION _platformType
  integratedBPPConfigs <- SIBC.findAllIntegratedBPPConfig merchantOpCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicleType_) platformType
  SIBC.fetchAllIntegratedBPPConfigResult integratedBPPConfigs $ \integratedBPPConfig ->
    case (mbRouteCode, mbStartStationCode, mbEndStationCode) of
      -- Return possible Start stops, when End Stop is Known
      (Nothing, Nothing, Just endStationCode) -> do
        currentTime <- getCurrentTime
        routesWithStop <- OTPRest.getRouteStopMappingByStopCode endStationCode integratedBPPConfig
        let routeCodes = nub $ map (.routeCode) routesWithStop
        routeStops <-
          EulerHS.Prelude.concatMapM
            (\routeCode -> OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig)
            routeCodes
        -- A route's stops are platforms, so a station is served at whichever of its platforms the
        -- route calls at. Resolved once, not per route.
        endStationCodes <- OTPRest.getEquivalentStopCodes endStationCode integratedBPPConfig
        let serviceableStops = DTB.findBoundedDomain routeStops currentTime ++ filter (\stop -> stop.timeBounds == DTB.Unbounded) routeStops
            groupedStopsByRouteCode = groupBy (\a b -> a.routeCode == b.routeCode) $ sortBy (compare `on` (.routeCode)) serviceableStops
            possibleStartStops =
              nubBy (\a b -> a.stopCode == b.stopCode) $
                concatMap
                  ( \stops ->
                      let mbEndStopSequence = (.sequenceNum) <$> find (\stop -> stop.stopCode `elem` endStationCodes) stops
                       in sortBy (compare `on` (.sequenceNum)) $ filter (\stop -> maybe False (\endStopSequence -> stop.stopCode `notElem` endStationCodes && stop.sequenceNum < endStopSequence) mbEndStopSequence) stops
                  )
                  groupedStopsByRouteCode
        let startStops =
              map
                ( \routeStop ->
                    FRFSStationAPI
                      { name = Just routeStop.stopName,
                        code = routeStop.stopCode,
                        routeCodes = Nothing,
                        lat = Just routeStop.stopPoint.lat,
                        lon = Just routeStop.stopPoint.lon,
                        integratedBppConfigId = integratedBPPConfig.id,
                        stationType = Nothing,
                        sequenceNum = Nothing,
                        address = Nothing,
                        distance = Nothing,
                        color = Nothing,
                        routeDetails = Nothing,
                        towards = Nothing,
                        timeTakenToTravelUpcomingStop = Nothing,
                        parentStopCode = Nothing,
                        unserviceable = routeStop.unserviceable,
                        offRouteLine = Nothing
                      }
                )
                possibleStartStops
        mkStationsAPIWithDistance merchantOpCity integratedBPPConfig startStops mbOrigin
      -- Return possible End stops, when Route & Start Stop is Known
      (Just routeCode, Just startStationCode, Nothing) -> do
        routeStops <- OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig
        currentTime <- getCurrentTime
        startStationCodes <- OTPRest.getEquivalentStopCodes startStationCode integratedBPPConfig
        let serviceableStops = DTB.findBoundedDomain routeStops currentTime ++ filter (\stop -> stop.timeBounds == DTB.Unbounded) routeStops
            startSeqNum = fromMaybe 0 ((.sequenceNum) <$> find (\stop -> stop.stopCode `elem` startStationCodes) serviceableStops)
            filteredRouteStops = filter (\stop -> stop.stopCode `notElem` startStationCodes && stop.sequenceNum > startSeqNum) serviceableStops
        let endStops =
              map
                ( \routeStop ->
                    FRFSStationAPI
                      { name = Just routeStop.stopName,
                        code = routeStop.stopCode,
                        routeCodes = Nothing,
                        lat = Just routeStop.stopPoint.lat,
                        lon = Just routeStop.stopPoint.lon,
                        stationType = Just (if routeStop.sequenceNum == 1 then START else if routeStop.sequenceNum < length filteredRouteStops then INTERMEDIATE else END),
                        sequenceNum = Just routeStop.sequenceNum,
                        integratedBppConfigId = integratedBPPConfig.id,
                        address = Nothing,
                        distance = Nothing,
                        color = Nothing,
                        routeDetails = Nothing,
                        towards = Nothing,
                        timeTakenToTravelUpcomingStop = Nothing,
                        parentStopCode = Nothing,
                        unserviceable = routeStop.unserviceable,
                        offRouteLine = routeStop.offRouteLine
                      }
                )
                filteredRouteStops
        mkStationsAPIWithDistance merchantOpCity integratedBPPConfig endStops mbOrigin
      -- Return all Stops, when only the Route is Known
      (Just routeCode, Nothing, Nothing) -> do
        currentTime <- getCurrentTime
        routeStops <- OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig
        let serviceableStops = DTB.findBoundedDomain routeStops currentTime ++ filter (\stop -> stop.timeBounds == DTB.Unbounded) routeStops
            stopsSortedBySequenceNumber = sortBy (compare `on` RouteStopMapping.sequenceNum) serviceableStops
        let stops =
              map
                ( \routeStop ->
                    FRFSStationAPI
                      { name = Just routeStop.stopName,
                        code = routeStop.stopCode,
                        routeCodes = Nothing,
                        lat = Just routeStop.stopPoint.lat,
                        lon = Just routeStop.stopPoint.lon,
                        stationType = Just (if routeStop.sequenceNum == 1 then START else if routeStop.sequenceNum < length stopsSortedBySequenceNumber then INTERMEDIATE else END),
                        sequenceNum = Just routeStop.sequenceNum,
                        integratedBppConfigId = integratedBPPConfig.id,
                        address = Nothing,
                        distance = Nothing,
                        color = Nothing,
                        routeDetails = Nothing,
                        towards = Nothing,
                        timeTakenToTravelUpcomingStop = Nothing,
                        parentStopCode = Nothing,
                        unserviceable = routeStop.unserviceable,
                        offRouteLine = routeStop.offRouteLine
                      }
                )
                stopsSortedBySequenceNumber
        mkStationsAPIWithDistance merchantOpCity integratedBPPConfig stops mbOrigin
      -- Return all possible End Stops across all the Routes, when only the Start Stop is Known
      (Nothing, Just startStationCode, Nothing) -> do
        currentTime <- getCurrentTime
        routesWithStop <- OTPRest.getRouteStopMappingByStopCode startStationCode integratedBPPConfig
        let routeCodes = nub $ map (.routeCode) routesWithStop
        routeStops <- EulerHS.Prelude.concatMapM (\routeCode -> OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig) routeCodes
        startStationCodes <- OTPRest.getEquivalentStopCodes startStationCode integratedBPPConfig
        let serviceableStops = DTB.findBoundedDomain routeStops currentTime ++ filter (\stop -> stop.timeBounds == DTB.Unbounded) routeStops
            groupedStopsByRouteCode = groupBy (\a b -> a.routeCode == b.routeCode) $ sortBy (compare `on` (.routeCode)) serviceableStops
            possibleEndStops =
              groupBy (\a b -> a.stopCode == b.stopCode) $
                sortBy (compare `on` (.stopCode)) $
                  concatMap
                    ( \stops ->
                        let mbStartStopSequence = (.sequenceNum) <$> find (\stop -> stop.stopCode `elem` startStationCodes) stops
                         in sortBy (compare `on` (.sequenceNum)) $ filter (\stop -> maybe False (\startStopSequence -> stop.stopCode `notElem` startStationCodes && stop.sequenceNum > startStopSequence) mbStartStopSequence) stops
                    )
                    groupedStopsByRouteCode
        let endStops =
              concatMap
                ( \routeStops' ->
                    case routeStops' of
                      routeStop : xs ->
                        let routeCodes' = nub $ routeStop.routeCode : map (.routeCode) xs
                         in [ FRFSStationAPI
                                { name = if fromMaybe False minimalData then Nothing else Just routeStop.stopName,
                                  code = routeStop.stopCode,
                                  routeCodes = Just routeCodes',
                                  lat = if fromMaybe False minimalData then Nothing else Just routeStop.stopPoint.lat,
                                  lon = if fromMaybe False minimalData then Nothing else Just routeStop.stopPoint.lon,
                                  integratedBppConfigId = integratedBPPConfig.id,
                                  stationType = Nothing,
                                  sequenceNum = Nothing,
                                  address = Nothing,
                                  distance = Nothing,
                                  color = Nothing,
                                  routeDetails = Nothing,
                                  towards = Nothing,
                                  timeTakenToTravelUpcomingStop = Nothing,
                                  parentStopCode = Nothing,
                                  unserviceable = routeStop.unserviceable,
                                  offRouteLine = Nothing
                                }
                            ]
                      _ -> []
                )
                possibleEndStops
        mkStationsAPIWithDistance merchantOpCity integratedBPPConfig endStops mbOrigin
      -- Return all the Stops
      _ -> do
        stations <- OTPRest.findAllStationsByVehicleType Nothing Nothing vehicleType_ integratedBPPConfig
        let stops =
              map
                ( \Station {..} ->
                    FRFSStationAPI
                      { color = Nothing,
                        routeDetails = Nothing,
                        distance = Nothing,
                        sequenceNum = Nothing,
                        stationType = Nothing,
                        towards = Nothing,
                        timeTakenToTravelUpcomingStop = Nothing,
                        name = Just name,
                        routeCodes = Nothing,
                        integratedBppConfigId = integratedBPPConfig.id,
                        unserviceable = Nothing,
                        offRouteLine = Nothing,
                        ..
                      }
                )
                stations
        mkStationsAPIWithDistance merchantOpCity integratedBPPConfig stops mbOrigin
  where
    mkStationsAPIWithDistance merchantOpCity integratedBPPConfig stations = \case
      Just origin -> tryStationsAPIWithOSRMDistances mId merchantOpCity origin stations integratedBPPConfig
      Nothing -> return stations

postFrfsSearch :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Prelude.Maybe Context.City -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id DIBC.IntegratedBPPConfig) -> Maybe [Spec.ServiceTierType] -> Spec.VehicleCategory -> API.Types.UI.FRFSTicketService.FRFSSearchAPIReq -> Environment.Flow API.Types.UI.FRFSTicketService.FRFSSearchAPIRes
postFrfsSearch (mbPersonId, merchantId) mbCity mbEnforceFRFSPass mbHasPasses mbIntegratedBPPConfigId mbNewServiceTiers vehicleType_ req = withTimeAPI "frfsSearch" "total" $
  Metrics.withTimeFRFSMerchant "frfsSearch" "total" merchantId.getId $ do
    personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
    whenJust req.imeiNumber $ \imeiNumber ->
      unless (imeiNumber == "") $ do
        encryptedImeiNumber <- encrypt imeiNumber
        QP.updateImeiNumber (Just encryptedImeiNumber) personId
    let platformType = fromMaybe DIBC.APPLICATION req.platformType
    merchantOperatingCityId <-
      case mbCity of
        Just city ->
          CQMOC.findByMerchantIdAndCity merchantId city
            >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchantId.getId <> "-city-" <> show city)
            >>= return . (.id)
        Nothing ->
          CQP.findCityInfoById personId
            >>= fromMaybeM (PersonCityInformationNotFound personId.getId)
            >>= return . (.merchantOperatingCityId)

    merchantOperatingCity <- CQMOC.findById merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityDoesNotExist merchantOperatingCityId.getId)
    integratedBPPConfig <- SIBC.findIntegratedBPPConfig mbIntegratedBPPConfigId merchantOperatingCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicleType_) platformType

    -- If vehicle number is provided and serviceTier is not provided in request, try to get the service tier from OTP REST
    mbServiceTierFromVehicle <- case (req.vehicleNumber, req.serviceTier) of
      (Just vehicleNumber, Nothing) -> do
        mbVehicleMetadata <- JMU.getVehicleMetadataFromInMem [integratedBPPConfig] vehicleNumber
        return $ mbVehicleMetadata <&> (\(_, metadata) -> metadata.serviceType)
      _ -> return Nothing

    -- Use service tier from vehicle if available, otherwise use from request
    let finalServiceTier = mbServiceTierFromVehicle <|> req.serviceTier
        requestedRouteDetails =
          [ FRFSRouteDetails
              { routeCode = req.routeCode,
                startStationCode = req.fromStationCode,
                endStationCode = req.toStationCode,
                serviceTier = finalServiceTier
              }
          ]
        (blacklistedServiceTiers, blacklistedFareQuoteTypes) = JMU.getBlacklistedFilters Nothing mbNewServiceTiers

    -- if metro hopper is enabled via enableMetroFrfsSearch config then call the Metro Hopper (swithc planner) for metro
    frfsRouteDetails <-
      if vehicleType_ == Spec.METRO && isNothing req.routeCode
        then do
          mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId}) Nothing
          if fromMaybe False (mbRiderConfig >>= (.enableMetroFrfsSearch))
            then do
              eHopLegs <- try @_ @SomeException $ OTPRest.getMetroHop integratedBPPConfig req.fromStationCode req.toStationCode
              case fmap (filter (not . null)) <$> eHopLegs of
                Right (Just hopJourneys@(_ : _)) -> do
                  logInfo $ "Metro hop journeys for " <> req.fromStationCode <> " -> " <> req.toStationCode <> ": " <> show (map (map (.routeCode)) hopJourneys)
                  pure
                    [ [ FRFSRouteDetails
                          { routeCode = Just hopLeg.routeCode,
                            startStationCode = hopLeg.srcStopCode,
                            endStationCode = hopLeg.destStopCode,
                            serviceTier = finalServiceTier
                          }
                        | hopLeg <- hopLegs
                      ]
                      | hopLegs <- hopJourneys
                    ]
                Right _ -> pure [requestedRouteDetails]
                Left err -> do
                  logError $ "Metro hop lookup failed for " <> req.fromStationCode <> " -> " <> req.toStationCode <> ", falling back to the requested route: " <> show err
                  pure [requestedRouteDetails]
            else pure [requestedRouteDetails]
        else pure [requestedRouteDetails]
    logInfo $
      "FRFS Search params → "
        <> "vehicleNumber="
        <> show req.vehicleNumber
        <> ", serviceTier="
        <> show finalServiceTier
        <> ", routeCode="
        <> show req.routeCode
    frfsSearchResponse <- postFrfsSearchHandler (personId, merchantId) merchantOperatingCity integratedBPPConfig vehicleType_ req frfsRouteDetails Nothing Nothing Nothing Nothing (\_ -> pure ()) blacklistedServiceTiers blacklistedFareQuoteTypes True Nothing mbHasPasses mbEnforceFRFSPass True -- the journey leg upsert function is not required here
    mbCrisSdkToken <-
      withTryCatch "getCrisSdkToken" (getCrisSdkToken personId merchantOperatingCity.id integratedBPPConfig vehicleType_ req.fromStationCode req.toStationCode frfsSearchResponse.quotes) >>= \case
        Right token -> return token
        Left err -> do
          logError $ "Failed to get CRIS sdk token for search " <> frfsSearchResponse.searchId.getId <> ": " <> show err
          return Nothing
    return $ frfsSearchResponse {crisSdkToken = mbCrisSdkToken}

postFrfsDiscoverySearch :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id DIBC.IntegratedBPPConfig) -> API.Types.UI.FRFSTicketService.FRFSDiscoverySearchAPIReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postFrfsDiscoverySearch (_, merchantId) mbIntegratedBPPConfigId req = do
  let platformType = fromMaybe DIBC.APPLICATION req.platformType
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchantId req.city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchantId.getId <> " ,city: " <> show req.city)
  merchant <- CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId, merchantId = merchant.id.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory req.vehicleType), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback merchantOpCity.id merchant.id (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory req.vehicleType))) >>= fromMaybeM (InternalError "Beckn Config not found")
  integratedBPPConfig <- SIBC.findIntegratedBPPConfig mbIntegratedBPPConfigId merchantOpCity.id (frfsVehicleCategoryToBecknVehicleCategory req.vehicleType) platformType
  CallExternalBPP.discoverySearch merchant bapConfig integratedBPPConfig False req
  return Kernel.Types.APISuccess.Success

gtfsRefreshMarkerTtlSec :: Int
gtfsRefreshMarkerTtlSec = 60

gtfsPollIntervalMicros :: Int
gtfsPollIntervalMicros = 1000000

getFrfsGtfs ::
  (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id DIBC.IntegratedBPPConfig) ->
  Kernel.Prelude.Maybe DIBC.PlatformType ->
  Kernel.Prelude.Int ->
  Context.City ->
  Spec.VehicleCategory ->
  Environment.Flow API.Types.UI.FRFSTicketService.FRFSGtfsRes
getFrfsGtfs (_mbPersonId, merchantId) mbIntegratedBppConfigId mbPlatformType maxWaitSec city vehicleType = do
  let platformType = fromMaybe DIBC.APPLICATION mbPlatformType
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchantId city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchantId.getId <> " ,city: " <> show city)
  integratedBPPConfig <- SIBC.findIntegratedBPPConfig mbIntegratedBppConfigId merchantOpCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicleType) platformType
  let key = frfsGtfsCacheKey integratedBPPConfig.id.getId
  mbCached <- Hedis.safeGet key
  case mbCached of
    Just g | g.ready -> pure g
    _ -> do
      merchant <- CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
      bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId, merchantId = merchant.id.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory vehicleType), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback merchantOpCity.id merchant.id (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory vehicleType))) >>= fromMaybeM (InternalError "Beckn Config not found")
      let discReq = API.Types.UI.FRFSTicketService.FRFSDiscoverySearchAPIReq {city = city, vehicleType = vehicleType, platformType = Just platformType}
      gotRefresh <- Hedis.setNxExpire (key <> ":refresh") gtfsRefreshMarkerTtlSec ()
      when gotRefresh $
        CallExternalBPP.discoverySearch merchant bapConfig integratedBPPConfig True discReq
      waitForGtfs key integratedBPPConfig.id (max 0 maxWaitSec)
  where
    emptyResFor ibcTypedId = API.Types.UI.FRFSTicketService.FRFSGtfsRes {integratedBppConfigId = ibcTypedId, ready = False, routes = [], stops = [], routeStops = [], fares = []}
    waitForGtfs key ibcTypedId 0 =
      fromMaybe (emptyResFor ibcTypedId) <$> Hedis.safeGet key
    waitForGtfs key ibcTypedId n = do
      mb <- Hedis.safeGet key
      case mb of
        Just g | g.ready -> pure g
        _ -> liftIO (EulerHS.Prelude.threadDelay gtfsPollIntervalMicros) >> waitForGtfs key ibcTypedId (n - 1)

postFrfsSearchHandler ::
  (CallExternalBPP.FRFSSearchFlow m r, HasShortDurationRetryCfg r c, HasField "cloudType" r (Maybe CloudType), HasMasterCloudForwarder r) =>
  (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  DMOC.MerchantOperatingCity ->
  DIBC.IntegratedBPPConfig ->
  Spec.VehicleCategory ->
  API.Types.UI.FRFSTicketService.FRFSSearchAPIReq ->
  [[FRFSRouteDetails]] ->
  Maybe (Id DPO.PartnerOrgTransaction) ->
  Maybe (Id DPO.PartnerOrganization) ->
  Maybe HighPrecMoney ->
  Maybe Text ->
  (Text -> m ()) ->
  [Spec.ServiceTierType] ->
  [DFRFSQuote.FRFSQuoteType] ->
  Bool ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Bool ->
  Bool ->
  m API.Types.UI.FRFSTicketService.FRFSSearchAPIRes
postFrfsSearchHandler (personId, merchantId) merchantOperatingCity integratedBPPConfig vehicleType_ FRFSSearchAPIReq {..} frfsRouteDetails mbPOrgTxnId mbPOrgId mbFare multimodalSearchRequestId upsertJourneyLegAction blacklistedServiceTiers blacklistedFareQuoteTypes isSingleMode mbProviderRouteId mbHasPasses mbEnforceFRFSPass fromFrfsSearch = do
  merchant <- CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId, merchantId = merchant.id.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory vehicleType_), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback merchantOperatingCity.id merchant.id (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory vehicleType_))) >>= fromMaybeM (InternalError "Beckn Config not found")
  cloudType <- asks (.cloudType)
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  (fromStation, toStation) <-
    JMU.measureLatency
      ( do
          fromStationInfo <- OTPRest.getStationByGtfsIdAndStopCode fromStationCode integratedBPPConfig >>= fromMaybeM (InvalidRequest $ "Invalid from station id: " <> fromStationCode <> " or integratedBPPConfigId: " <> integratedBPPConfig.id.getId)
          toStationInfo <- OTPRest.getStationByGtfsIdAndStopCode toStationCode integratedBPPConfig >>= fromMaybeM (InvalidRequest $ "Invalid to station id: " <> toStationCode <> " or integratedBPPConfigId: " <> integratedBPPConfig.id.getId)
          return (fromStationInfo, toStationInfo)
      )
      "getStations postFrfsSearchHandler"
  route <-
    maybe
      (pure Nothing)
      (\routeCode' -> OTPRest.getRouteByRouteId integratedBPPConfig routeCode')
      routeCode

  searchReqId <- generateGUID
  now <- getCurrentTime
  hasApplicablePass <-
    if not (FRFSPassOverride.passOfferAllowed integratedBPPConfig mbEnforceFRFSPass)
      then pure Nothing
      else
        if mbHasPasses == Just True
          then pure (Just True)
          else
            withTryCatch "postFrfsSearchHandler:checkHasPass" (FRFSPassOverride.localTripDay person (maybe now (max now) tripTime) >>= FRFSPassOverride.checkHasPass person) >>= \case
              Right hasPass -> pure (Just hasPass)
              Left _ -> pure Nothing
  let validTill = addUTCTime (maybe 30 intToNominalDiffTime bapConfig.searchTTLSec) now
      searchReq =
        DFRFSSearch.FRFSSearch
          { id = searchReqId,
            multimodalSearchRequestId = multimodalSearchRequestId <|> if integratedBPPConfig.platformType == DIBC.MULTIMODAL then Just searchReqId.getId else Nothing,
            vehicleType = vehicleType_,
            merchantId = merchantId,
            merchantOperatingCityId = fromStation.merchantOperatingCityId,
            createdAt = now,
            updatedAt = now,
            fromStationCode = fromStation.code,
            toStationCode = toStation.code,
            fromStationPoint = LatLong <$> fromStation.lat <*> fromStation.lon,
            toStationPoint = LatLong <$> toStation.lat <*> toStation.lon,
            fromStationName = Just fromStation.name,
            toStationName = Just toStation.name,
            fromStationAddress = fromStation.address,
            toStationAddress = toStation.address,
            routeCode = route <&> (.code),
            riderId = personId,
            partnerOrgTransactionId = mbPOrgTxnId,
            partnerOrgId = mbPOrgId,
            integratedBppConfigId = integratedBPPConfig.id,
            isOnSearchReceived = Nothing,
            onSearchFailed = Nothing,
            validTill = Just validTill,
            searchAsParentStops = searchAsParentStops,
            cloudType = cloudType,
            clientSdkVersion = person.clientSdkVersion,
            clientBundleVersion = person.clientBundleVersion,
            busLocationData = fromMaybe [] busLocationData,
            isSingleMode = Just isSingleMode,
            hasApplicablePass = hasApplicablePass,
            enforceFRFSPass = mbEnforceFRFSPass,
            ..
          }
  JMU.measureLatency (upsertJourneyLegAction searchReqId.getId) "frfsSearch upsertJourneyLeg"
  QFRFSSearch.create searchReq
  Metrics.incrementFRFSSearchCount merchantId.getId searchReq.merchantOperatingCityId.getId (show vehicleType_)
  withTryCatch "postFrfsSearchHandler:callExternalBPPSearch" (withTimeAPI "frfsSearch" "callExternalBPPSearch" $ Metrics.withTimeFRFSMerchant "frfsSearch" "callExternalBPPSearch" merchantId.getId $ JMU.measureLatency (CallExternalBPP.search merchant merchantOperatingCity bapConfig searchReq mbFare frfsRouteDetails integratedBPPConfig blacklistedServiceTiers blacklistedFareQuoteTypes isSingleMode mbProviderRouteId fromFrfsSearch) "frfsSearch callExternalBPP")
    >>= \case
      Left err -> do
        QFRFSSearch.updateOnSearchFailed searchReqId (Just True)
        throwM err
      Right _ -> pure ()
  quotes <-
    withTimeAPI "frfsSearch" "getFrfsSearchQuote" (Metrics.withTimeFRFSMerchant "frfsSearch" "getFrfsSearchQuote" merchantId.getId (withTryCatch "getFrfsSearchQuote" (JMU.measureLatency (getFrfsSearchQuote (Just personId, merchantId) searchReqId mbHasPasses tripTime) "frfsSearch getFrfsSearchQuote")))
      >>= \case
        Right frfsQuotes -> return frfsQuotes
        Left _ -> return []
  return $ FRFSSearchAPIRes {crisSdkToken = Nothing, quotes = quotes, searchId = searchReqId}

getCrisSdkToken :: (CallExternalBPP.FRFSSearchFlow m r, HasShortDurationRetryCfg r c) => Kernel.Types.Id.Id Domain.Types.Person.Person -> Kernel.Types.Id.Id DMOC.MerchantOperatingCity -> DIBC.IntegratedBPPConfig -> Spec.VehicleCategory -> Text -> Text -> [FRFSQuoteAPIRes] -> m (Maybe Text)
getCrisSdkToken personId merchantOperatingCityId integratedBPPConfig vehicleType_ fromStationCode toStationCode quotes
  | vehicleType_ /= Spec.SUBWAY = return Nothing
  | otherwise =
    case integratedBPPConfig.providerConfig of
      DIBC.CRIS config ->
        if config.useRouteFareV4 == Just True
          then
            mkGetSDKDataReq personId >>= \case
              Just (mobileNo, deviceID) -> do
                getSdkDataResp <- getSDKData config mobileNo deviceID
                return $ Just getSdkDataResp.sdkData
              Nothing -> return Nothing
          else do
            (viaPoints, changeOver, rawChangeOver) <- CallAPI.getChangeOverAndViaPoints basicRouteDetails integratedBPPConfig
            routeFareReq <- CallAPI.getRouteFareRequest fromStationCode toStationCode changeOver rawChangeOver viaPoints personId False
            snd <$> RouteFareV3.getRouteFare config merchantOperatingCityId routeFareReq True
      _ -> return Nothing
  where
    basicRouteDetails =
      fromMaybe [CallAPI.BasicRouteDetail {routeCode = "-", startStopCode = fromStationCode, endStopCode = toStationCode, color = Nothing}] $
        listToMaybe (mapMaybe segmentsOfQuote quotes)

    segmentsOfQuote :: FRFSQuoteAPIRes -> Maybe [CallAPI.BasicRouteDetail]
    segmentsOfQuote quote = do
      routeStations <- quote.routeStations
      guard (not $ null routeStations)
      mapM toBasicRouteDetail routeStations

    toBasicRouteDetail :: FRFSRouteStationsAPI -> Maybe CallAPI.BasicRouteDetail
    toBasicRouteDetail routeStation = do
      firstStation <- listToMaybe routeStation.stations
      lastStation <- listToMaybe (reverse routeStation.stations)
      Just CallAPI.BasicRouteDetail {routeCode = routeStation.code, startStopCode = firstStation.code, endStopCode = lastStation.code, color = routeStation.color}

routeStationsDistance :: Maybe [FRFSRouteStationsAPI] -> Maybe Meters
routeStationsDistance mbRouteStations = do
  routeStations <- mbRouteStations
  guard (not $ null routeStations)
  highPrecMetersToMeters . sum <$> mapM segmentDistance routeStations
  where
    segmentDistance routeStation = do
      points <- mapM (\station -> LatLong <$> station.lat <*> station.lon) routeStation.stations
      case points of
        (_ : rest@(_ : _)) -> Just $ sum (zipWith CD.distanceBetweenInMeters points rest)
        _ -> Nothing

enrichQuotesWithPassOverride ::
  (CacheFlow m r, EsqDBFlow m r, FinanceBeamFlow.BeamFlow m r) =>
  DIBC.IntegratedBPPConfig ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Domain.Types.FRFSSearch.FRFSSearch ->
  Maybe Bool ->
  Maybe UTCTime ->
  m [FRFSPassOverride.ApplicablePass]
enrichQuotesWithPassOverride integratedBppConfig personId search mbClientHasPasses mbTripTime
  | not (FRFSPassOverride.passOfferAllowed integratedBppConfig search.enforceFRFSPass) = pure []
  | search.hasApplicablePass == Just False && mbClientHasPasses /= Just True = pure []
  | otherwise = do
    now <- getCurrentTime
    let tripTime = maybe now (max now) mbTripTime
        mbKnownHasPass = if mbClientHasPasses == Just True then Just True else search.hasApplicablePass
    QP.findById personId >>= \case
      Nothing -> pure []
      Just person -> OnePass.applicablePassesWithPoints integratedBppConfig person search.vehicleType tripTime mbKnownHasPass

getFrfsSearchQuote :: (CallExternalBPP.FRFSSearchFlow m r, HasShortDurationRetryCfg r c) => (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id Domain.Types.FRFSSearch.FRFSSearch -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> m [API.Types.UI.FRFSTicketService.FRFSQuoteAPIRes]
getFrfsSearchQuote (mbPersonId, merchantId_) searchId_ mbHasPasses mbTripTime = do
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  search <- QFRFSSearch.findById searchId_ >>= fromMaybeM (InvalidRequest "Invalid search id")
  integratedBppConfig <- SIBC.findIntegratedBPPConfigFromEntity search
  unless (personId == search.riderId) $ throwError AccessDenied
  (quotes :: [DFRFSQuote.FRFSQuote]) <- B.runInReplica $ QFRFSQuote.findAllBySearchId searchId_
  quotesWithCategories <- mapM (\quote -> (quote,) <$> QFRFSQuoteCategory.findAllByQuoteId quote.id) quotes
  mbJourneyLeg <- QJourneyLeg.findByLegSearchId (Just searchId_.getId)
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = search.merchantOperatingCityId.getId}) Nothing
  let cbConfig = PTCircuitBreaker.parseCircuitBreakerConfig (mbRiderConfig >>= (.ptCircuitBreakerConfig))
      ptMode = PTCircuitBreaker.vehicleCategoryToPTMode search.vehicleType
  observingFailures <- PTCircuitBreaker.checkObservingFailures ptMode PTCircuitBreaker.BookingAPI search.merchantOperatingCityId cbConfig
  let routeFilteredQuotesWithCategories =
        case search.routeCode of
          Just searchRouteCode ->
            let quoteRouteCode (quote, _) = (decodeFromText =<< quote.routeStationsJson :: Maybe [FRFSRouteStationsAPI]) >>= listToMaybe <&> (.code)
                matchingQuotesWithCategories = filter (\qc -> quoteRouteCode qc == Just searchRouteCode) quotesWithCategories
             in if null matchingQuotesWithCategories then quotesWithCategories else matchingQuotesWithCategories
          Nothing -> quotesWithCategories
  logInfo $ "getFrfsSearchQuote searchId=" <> searchId_.getId <> " requestedRouteCode=" <> show search.routeCode <> " totalQuotes=" <> show (length quotesWithCategories) <> " quotesAfterRouteFilter=" <> show (length routeFilteredQuotesWithCategories)
  sortedQuotesWithCategories <- case search.vehicleType of
    Spec.BUS -> do
      let cfgMap = maybe (JourneyUtils.toCfgMap JourneyUtils.defaultBusTierSortingConfig) JourneyUtils.toCfgMap (mbRiderConfig >>= (.busTierSortingConfig))
      let cfgMap' = FRFSUtils.adjustCfgMapForPreferredTier (mbJourneyLeg >>= (.userPreferredServiceTier)) cfgMap
      let serviceTierTypeFromQuote quote quoteCategories = JourneyUtils.getServiceTierFromQuote quoteCategories quote <&> (.serviceTierType)
      return $
        sortBy
          ( \(quote1, quoteCategories1) (quote2, quoteCategories2) ->
              compare
                (maybe maxBound (JourneyUtils.tierRank cfgMap') (serviceTierTypeFromQuote quote1 quoteCategories1))
                (maybe maxBound (JourneyUtils.tierRank cfgMap') (serviceTierTypeFromQuote quote2 quoteCategories2))
          )
          routeFilteredQuotesWithCategories
    _ ->
      return $
        sortBy
          ( \(_, quoteCategories1) (_, quoteCategories2) ->
              let mbAdultPrice1 = find (\category -> category.category == ADULT) quoteCategories1 <&> (.price)
                  mbAdultPrice2 = find (\category -> category.category == ADULT) quoteCategories2 <&> (.price)
               in compare (maybe 0 (.amount) mbAdultPrice1) (maybe 0 (.amount) mbAdultPrice2)
          )
          routeFilteredQuotesWithCategories
  let adultPriceOf quoteCategories = find (\c -> c.category == ADULT) quoteCategories <&> (.price)
      -- Amount of the quote's order as it is shown (all selected tickets).
      orderAmountOf quoteCategories = (FRFSUtils.mkFareParameters (FRFSUtils.mkCategoryPriceItemFromQuoteCategories quoteCategories)).totalPrice.amount
      -- One offer-list and policy call per search, made with the first quote
      -- that has an adult fare, in that quote's offer segment.
      mbReprQuoteWithCategories = listToMaybe [(quote, quoteCategories, adultPrice) | (quote, quoteCategories) <- sortedQuotesWithCategories, Just adultPrice <- [adultPriceOf quoteCategories]]
  mbOfferWithPricer <- case (mbJourneyLeg, mbReprQuoteWithCategories) of
    (Nothing, Just (reprQuote, reprCategories, adultPrice)) -> do
      standaloneLeg <- JMTypes.mkStandaloneFrfsMinimalLegInfo search (Just adultPrice) (JourneyUtils.getServiceTierFromQuote reprCategories reprQuote)
      withTryCatch
        "getFrfsSearchQuote:cumulativeOffer"
        ( do
            logics <- SOffer.getCumulativeOfferLogics search.merchantOperatingCityId
            SOffer.cumulativeOfferForDisplayWithPricer logics merchantId_ personId search.merchantOperatingCityId (FRFSUtils.getPaymentType (integratedBppConfig.platformType == DIBC.MULTIMODAL) search.vehicleType) adultPrice (Just (orderAmountOf reprCategories)) reprQuote.offerSegment Nothing [standaloneLeg] Nothing
        )
        >>= \case
          Left _ -> pure Nothing
          Right mbResp -> pure (fmap (reprQuote.offerSegment,) mbResp)
    _ -> pure Nothing
  applicablePassesForSearch <- enrichQuotesWithPassOverride integratedBppConfig personId search mbHasPasses mbTripTime
  (mbPassLegStops, stopMatchedPasses) <- FRFSUtils.passLegStops integratedBppConfig applicablePassesForSearch search.fromStationCode search.toStationCode
  quotesRes <-
    mapM
      ( \(quote, quoteCategories) -> do
          let decodedRouteStations :: Maybe [FRFSRouteStationsAPI] = decodeFromText =<< quote.routeStationsJson
              frfsRouteDetails = FRFSUtils.mkFRFSQuoteRouteDetails quote.vehicleType decodedRouteStations
              mbFirstRouteStation = decodedRouteStations >>= listToMaybe
              mbVehicleServiceTier = mbFirstRouteStation >>= (.vehicleServiceTier)
              serviceTierType = mbVehicleServiceTier <&> (._type)
              serviceTierName = mbVehicleServiceTier <&> (.shortName)
              routeCode = mbFirstRouteStation <&> (.code)

          let (routeStations :: Maybe [FRFSRouteStationsAPI], stations :: Maybe [FRFSStationAPI]) =
                if integratedBppConfig.platformType == DIBC.MULTIMODAL
                  then (Nothing, Nothing)
                  else (decodedRouteStations, decodeFromText quote.stationsJson)
          -- Per-sub-leg transit route details for interchange journeys. These rows are persisted
          -- alongside the Journey/JourneyLeg during the discovery flow (buildInterchangeJourney), so
          -- here we simply read them back off the leg tied to this search. Every quote here belongs to
          -- searchId_, so reuse the leg fetched once above instead of looking it up again per quote.
          -- Only the MULTIMODAL platform builds interchange journeys, so we skip it otherwise.
          let routeDetails =
                if integratedBppConfig.platformType == DIBC.MULTIMODAL
                  then (map mkRouteDetail . (.routeDetails)) <$> mbJourneyLeg
                  else Nothing
          let fareParameters = FRFSUtils.mkFareParameters (FRFSUtils.mkCategoryPriceItemFromQuoteCategories quoteCategories)
              categories = map mkCategoryInfoResponse quoteCategories
          singleAdultTicketPrice <- (find (\category -> category.categoryType == ADULT) fareParameters.priceItems <&> (.unitPrice)) & fromMaybeM (InternalError "Adult Ticket Unit Price not found.")
          adultQuantity <- (find (\category -> category.categoryType == ADULT) fareParameters.priceItems <&> (.quantity)) & fromMaybeM (InternalError "Adult Ticket Quantity not found.")
          let passOptions = FRFSPassOverride.passOptionsForQuote integratedBppConfig mbPassLegStops stopMatchedPasses serviceTierType (maybe singleAdultTicketPrice (.price) (find (\category -> category.category == ADULT) quoteCategories)) singleAdultTicketPrice (map (\priceItem -> (priceItem.unitPrice, priceItem.quantity)) fareParameters.priceItems)
              -- Offers are restricted by segment (udf2 at payment), so only quotes in
              -- the segment the offers were fetched for get an offered price: the
              -- policy's first offer that discounts the quote's own total. Other
              -- quotes keep the offer card only (the payment page shows whether it applies).
              quoteOffer = case mbOfferWithPricer of
                Just (offerSegment, (offer, priceFor))
                  | null passOptions && quote.offerSegment == offerSegment -> Just (SOffer.withSelectedOffer (priceFor (orderAmountOf quoteCategories)) offer)
                  | otherwise -> Just (SOffer.withSelectedOffer Nothing offer)
                Nothing -> Nothing
          return $
            FRFSTicketService.FRFSQuoteAPIRes
              { quoteId = quote.id,
                _type = quote._type,
                applicablePasses = map FRFSPassOverride.mkPassOptionAPIEntity passOptions,
                price = singleAdultTicketPrice.amount,
                priceWithCurrency = mkPriceAPIEntity singleAdultTicketPrice,
                quantity = adultQuantity,
                validTill = quote.validTill,
                vehicleType = quote.vehicleType,
                discountedTickets = quote.discountedTickets,
                eventDiscountAmount = quote.eventDiscountAmount,
                distance = case quote.vehicleType of
                  Spec.SUBWAY -> quote.fareDetails <&> (.distance)
                  Spec.METRO -> routeStationsDistance decodedRouteStations
                  _ -> Nothing,
                integratedBppConfigId = quote.integratedBppConfigId,
                stations = fromMaybe [] stations,
                observingFailures = Just observingFailures,
                offer = quoteOffer,
                providerRouteId = quote.fareDetails <&> (.providerRouteId),
                ticketTypeCode = quote.fareDetails <&> (.ticketTypeCode),
                routeGroupKey = quote.routeGroupKey,
                ..
              }
      )
      sortedQuotesWithCategories

  routeTierByRouteCode <-
    if integratedBppConfig.sortQuotesByRouteServiceTiers /= Just True || length quotesRes < 2
      then pure Map.empty
      else do
        let quoteRouteCodes = nub $ mapMaybe (.routeCode) quotesRes
        routeTiers <- forM quoteRouteCodes $ \quoteRouteCode -> do
          mbTiers <-
            withTryCatch "getFrfsSearchQuote:routeTier" (OTPRest.getRouteByRouteId integratedBppConfig quoteRouteCode) <&> \case
              -- applicableServiceTypes is only sent when a route runs more than one tier; a single-tier route still resolves via serviceTierType.
              Right (Just route) -> route.applicableServiceTypes <|> ((: []) <$> route.serviceTierType)
              _ -> Nothing
          pure $ (quoteRouteCode,) <$> mbTiers
        pure $ Map.fromList (catMaybes routeTiers)
  if Map.null routeTierByRouteCode
    then return quotesRes
    else do
      let isRouteTierQuote quoteRes =
            fromMaybe False $ do
              tier <- quoteRes.serviceTierType
              tiers <- quoteRes.routeCode >>= (`Map.lookup` routeTierByRouteCode)
              pure (tier `elem` tiers)
          (matchingRouteTier, otherTiers) = partition isRouteTierQuote quotesRes
      logInfo $ "getFrfsSearchQuote routeTiers=" <> show (Map.toList routeTierByRouteCode) <> " quotesAtRouteTier=" <> show (length matchingRouteTier)
      return $ matchingRouteTier <> otherTiers

postFrfsQuoteV2Confirm :: (CallExternalBPP.FRFSConfirmFlow m r c, HasField "blackListedJobs" r [Text], HasFlowEnv m r '["seatBookingConfirmAPIRateLimitOptions" ::: APIRateLimitOptions], HasField "cloudType" r (Maybe CloudType), HasField "enableAPILatencyLogging" r Bool, HasField "enableAPIPrometheusMetricLogging" r Bool, HasMasterCloudForwarder r) => (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id DFRFSQuote.FRFSQuote -> Maybe Bool -> API.Types.UI.FRFSTicketService.FRFSQuoteConfirmReq -> m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
postFrfsQuoteV2Confirm (mbPersonId, merchantId) quoteId mbIsMockPayment req =
  withTimeAPI "frfsConfirm" "quoteV2Confirm" $
    Metrics.withTimeFRFSMerchant "frfsConfirm" "quoteV2Confirm" merchantId.getId $
      postFrfsQuoteV2ConfirmWithTimeAPI (mbPersonId, merchantId) quoteId mbIsMockPayment req

postFrfsQuoteV2ConfirmWithTimeAPI :: (CallExternalBPP.FRFSConfirmFlow m r c, HasField "blackListedJobs" r [Text], HasFlowEnv m r '["seatBookingConfirmAPIRateLimitOptions" ::: APIRateLimitOptions], HasField "cloudType" r (Maybe CloudType), HasMasterCloudForwarder r) => (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id DFRFSQuote.FRFSQuote -> Maybe Bool -> API.Types.UI.FRFSTicketService.FRFSQuoteConfirmReq -> m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
postFrfsQuoteV2ConfirmWithTimeAPI (mbPersonId, merchantId) quoteId mbIsMockPayment req = do
  personId <- fromMaybeM (InvalidRequest "personId not found") mbPersonId
  selectedQuoteCategories <-
    case req.offered of
      Just offeredCategories
        | not (null offeredCategories) ->
          pure $
            map
              ( \offeredCategory ->
                  FRFSTicketService.FRFSCategorySelectionReq
                    { quoteCategoryId = offeredCategory.quoteCategoryId,
                      quantity = offeredCategory.quantity,
                      seatIds = offeredCategory.seatIds
                    }
              )
              offeredCategories
      _ -> do
        quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId quoteId
        pure $
          map
            ( \quoteCategory ->
                let quantity =
                      fromMaybe quoteCategory.selectedQuantity
                        case quoteCategory.category of
                          ADULT -> req.ticketQuantity
                          _ -> Just quoteCategory.selectedQuantity
                 in FRFSTicketService.FRFSCategorySelectionReq {quoteCategoryId = quoteCategory.id, quantity, seatIds = quoteCategory.seatIds}
            )
            quoteCategories

  quote <- B.runInReplica $ QFRFSQuote.findById quoteId >>= fromMaybeM (InvalidRequest "Invalid quote id")
  integratedBppConfig <- SIBC.findIntegratedBPPConfigFromEntity quote

  -- Apply rate limit only when seats will actually be held (manual selection or auto-assign)
  let hasNonEmptySeatIds =
        any (maybe False (not . null) . (.seatIds)) selectedQuoteCategories
  mbSeatSelectionType <- case quote.vehicleNumber of
    Just vNo -> do
      mbMapping <- CQVehicleSeatLayoutMapping.findByVehicleNoAndGtfsIdCached vNo integratedBppConfig.feedKey
      pure $ mbMapping >>= (.seatSelectionType)
    Nothing -> pure Nothing
  let hasAutoAssignFlow = quote.vehicleType == Spec.BUS && isJust req.tripId && mbSeatSelectionType == Just DVSLM.AUTO_ASSIGNED
  when (hasNonEmptySeatIds || hasAutoAssignFlow) $
    whenJust req.tripId $ \tripId ->
      checkRateLimitSeatBooking (rateLimitKey personId.getId tripId)

  case integratedBppConfig.providerConfig of
    DIBC.ONDC _ | quote.vehicleType == Spec.BUS -> do
      merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
      merchantOperatingCity <- CQMOC.findById quote.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound quote.merchantOperatingCityId.getId)
      bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId, merchantId = merchant.id.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory quote.vehicleType), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback merchantOperatingCity.id merchant.id (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory quote.vehicleType))) >>= fromMaybeM (InternalError "Beckn Config not found")
      (_, booking, _, _, _) <- confirmAndUpsertBooking personId quote selectedQuoteCategories req.crisSdkResponse (Just True) mbIsMockPayment integratedBppConfig Nothing req.isSpotBooking Nothing Nothing req.purchasedPassPaymentId True
      select merchant merchantOperatingCity bapConfig quote selectedQuoteCategories req.crisSdkResponse (Just True) req.enableOffer
      getFrfsBookingStatus (Just personId, merchantId) booking.id
    _ -> do
      postFrfsQuoteV2ConfirmUtil (Just personId, merchantId) quote selectedQuoteCategories req.crisSdkResponse (Just True) req.enableOffer mbIsMockPayment integratedBppConfig req.tripId req.isSpotBooking Nothing Nothing req.purchasedPassPaymentId True
  where
    rateLimitKey :: Text -> Text -> Text
    rateLimitKey personId' tripId' = "BAP:FRFS_CONFIRM_RATE_LIMIT:" <> personId' <> ":" <> tripId'

postFrfsQuoteConfirm :: (CallExternalBPP.FRFSConfirmFlow m r c, HasField "blackListedJobs" r [Text], HasFlowEnv m r '["seatBookingConfirmAPIRateLimitOptions" ::: APIRateLimitOptions], HasField "cloudType" r (Maybe CloudType), HasField "enableAPILatencyLogging" r Bool, HasField "enableAPIPrometheusMetricLogging" r Bool, HasMasterCloudForwarder r) => (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id DFRFSQuote.FRFSQuote -> Maybe Bool -> m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
postFrfsQuoteConfirm (mbPersonId, merchantId_) quoteId mbIsMockPayment =
  withTimeAPI "frfsConfirm" "quoteConfirm" $
    Metrics.withTimeFRFSMerchant "frfsConfirm" "quoteConfirm" merchantId_.getId $
      postFrfsQuoteV2ConfirmWithTimeAPI (mbPersonId, merchantId_) quoteId mbIsMockPayment (API.Types.UI.FRFSTicketService.FRFSQuoteConfirmReq {offered = Nothing, ticketQuantity = Nothing, childTicketQuantity = Nothing, crisSdkResponse = Nothing, enableOffer = Nothing, tripId = Nothing, isSpotBooking = Nothing, purchasedPassPaymentId = Nothing, cabId = Nothing})

postFrfsQuotePaymentRetry :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id DFRFSQuote.FRFSQuote -> Environment.Flow API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
postFrfsQuotePaymentRetry = error "Logic yet to be decided"

checkRateLimitSeatBooking ::
  ( Hedis.HedisFlow m r,
    CacheFlow m r,
    DB.EsqDBFlow m r,
    DB.EsqDBReplicaFlow m r,
    HasFlowEnv m r '["seatBookingConfirmAPIRateLimitOptions" ::: APIRateLimitOptions]
  ) =>
  Text ->
  m ()
checkRateLimitSeatBooking hitsCountKey = do
  rateLimitOptions <- asks (.seatBookingConfirmAPIRateLimitOptions)
  checkSlidingWindowLimitWithOptions hitsCountKey rateLimitOptions

frfsOrderStatusHandler ::
  (CallExternalBPP.FRFSConfirmFlow m r c, HasField "blackListedJobs" r [Text], HasField "cloudType" r (Maybe CloudType), HasMasterCloudForwarder r) =>
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  DPayment.PaymentStatusResp ->
  (DJL.JourneyLeg -> Id DFRFSQuote.FRFSQuote -> m ()) ->
  m (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)
frfsOrderStatusHandler merchantId paymentStatusResponse switchFRFSQuoteTier = do
  orderShortId <- DPayment.getOrderShortId paymentStatusResponse
  logDebug $ "frfs ticket order bap webhookc call" <> orderShortId.getShortId
  order <- QPaymentOrder.findByShortId orderShortId >>= fromMaybeM (PaymentOrderNotFound orderShortId.getShortId)
  bookingPayments <- QFRFSTicketBookingPayment.findAllByOrderId order.id
  -- The loop below confirms each leg in turn, and evaluateConditions marks the whole fulfillment
  -- FAILED if ANY leg failed -- which refunds the entire order. A pass leg refused partway through
  -- therefore refunds legs that already confirmed and are holding live tickets. Settle it before
  -- anything is issued: if the pass can no longer cover the order, fail every leg, so the full
  -- refund is the correct outcome rather than a partial one. Marking FAILED is enough -- the FAILED
  -- branch of frfsBookingStatus reports without confirming, so the loop needs no changes.
  --
  -- Only while EVERY leg is still pre-confirm. This handler also runs long after confirmation --
  -- the refund-status job, the hourly order check, CheckMultimodalConfirmFail -- and by then a
  -- drained pass would make an already-failed sibling look uncoverable and flip a CONFIRMED leg,
  -- with its tickets still live, into FAILED. A booking in that state can no longer be cancelled
  -- (soft cancel requires CONFIRMED), so its trip could never be credited back.
  orderBookings <- mapMaybeM (QFRFSTicketBooking.findById . (.frfsTicketBookingId)) bookingPayments
  let preConfirm booking =
        booking.status `elem` [DFRFSTicketBooking.NEW, DFRFSTicketBooking.APPROVED, DFRFSTicketBooking.PAYMENT_PENDING]
      passBackedLegs = filter (isJust . (.overrideAppliedEntityId)) orderBookings
  case (listToMaybe passBackedLegs, all preConfirm orderBookings) of
    (Just firstPassLeg, True) -> do
      mbRider <- QP.findById firstPassLeg.riderId
      whenJust mbRider $ \rider -> do
        -- A fully covered leg has NO payment row (OnInit builds the order from payableBookings
        -- only), so it is absent from orderBookings and its trips go uncounted. Confirming a paid
        -- leg confirms the covered ones too, which can drain the very term the paid leg is about to
        -- debit. Pull them in from the journey.
        --
        -- Restricted to covered legs sharing a term with a PAID leg on this order. A covered leg on
        -- an unrelated exhausted term would otherwise fail every paid leg and refund the order --
        -- where today it simply fails on its own, with no money involved.
        (_, journeyBookings) <- getAllJourneyFrfsBookings firstPassLeg
        let paidTerms = mapMaybe (.overrideAppliedEntityId) passBackedLegs
            coveredLegs =
              filter
                ( \booking ->
                    preConfirm booking
                      && FRFSPassOverride.isFullyPassCovered booking.overriddenAmount
                      && maybe False (`elem` paidTerms) booking.overrideAppliedEntityId
                )
                journeyBookings
        uncoverablePassLegs <- FRFSPassOverride.passLegsNotCoverable rider (orderBookings <> coveredLegs)
        unless (null uncoverablePassLegs) $ do
          logError $
            "FRFSPassOverride: pass leg(s) on this order can no longer be covered, failing every leg orderShortId="
              <> orderShortId.getShortId
              <> " legs="
              <> show (map (.getId) uncoverablePassLegs)
          forM_ (filter preConfirm orderBookings <> coveredLegs) $ \booking ->
            void $ FRFSUtils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "pass_leg_not_coverable" booking
    _ -> pure ()
  bookingsStatusWithBooking <-
    mapM
      ( \bookingPayment -> do
          booking <- QFRFSTicketBooking.findById bookingPayment.frfsTicketBookingId >>= fromMaybeM (InvalidRequest "Invalid booking id")
          person <- QP.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
          paymentOrder <- QPaymentOrder.findById bookingPayment.paymentOrderId >>= fromMaybeM (InvalidRequest "Payment order not found")
          integratedBppConfig <- SIBC.findIntegratedBPPConfigFromEntity booking
          journeyId <- getJourneyIdFromBooking booking
          bookingStatus <- frfsBookingStatus (booking.riderId, merchantId) (integratedBppConfig.platformType == DIBC.MULTIMODAL) (withPaymentStatusResponseHandler bookingPayment paymentOrder) booking person switchFRFSQuoteTier

          return (bookingStatus, booking, journeyId)
      )
      bookingPayments
  let (bookingsStatus, _, journeyIds) = unzip3 bookingsStatusWithBooking
      journeyId = listToMaybe $ catMaybes journeyIds
  return $
    ( evaluateConditions
        [ (Nothing, Just FRFSTicketService.REFUND_PENDING, DPayment.FulfillmentRefundPending, all), -- Paid But Refund Pending (Could be due to Booking Cancellation/Failure/Async Ticket Generation Failure)
          (Nothing, Just FRFSTicketService.REFUND_INITIATED, DPayment.FulfillmentRefundInitiated, all), -- Paid But Refund Initiated (Could be due to Booking Cancellation/Failure/Async Ticket Generation Failure)
          (Nothing, Just FRFSTicketService.REFUND_FAILED, DPayment.FulfillmentRefundFailed, all), -- Paid But Refund Failed (Could be due to Booking Cancellation/Failure/Async Ticket Generation Failure)
          (Nothing, Just FRFSTicketService.REFUNDED, DPayment.FulfillmentRefunded, all), -- Paid But Refunded (Could be due to Booking Cancellation/Failure/Async Ticket Generation Failure/Auto Refund)
          (Just DFRFSTicketBooking.CONFIRMED, Nothing, DPayment.FulfillmentSucceeded, all), -- Ticket Generated
          (Just DFRFSTicketBooking.FAILED, Nothing, DPayment.FulfillmentFailed, any) -- If Any Booking Failed, fulfillment cannot happen and should be marked as Failed
        ]
        bookingsStatus,
      journeyId <&> (.getId),
      Nothing
    )
  where
    -- evaluateConditions :: Foldable t => [(Maybe DFRFSTicketBooking.FRFSTicketBookingStatus, Maybe FRFSTicketService.FRFSBookingPaymentStatusAPI, Payment.PaymentFulfillmentStatus, ((a -> Bool) -> t a -> Bool))] -> [API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes] -> Payment.PaymentFulfillmentStatus
    evaluateConditions _ [] = DPayment.FulfillmentPending
    evaluateConditions [] _ = DPayment.FulfillmentPending
    evaluateConditions (condition : conditions) bookings = do
      let (mbBookingStatus, mbBookingPaymentStatus, paymentFulfillmentStatus, conditionFn) = condition
      if conditionFn
        ( \booking ->
            maybe True (\bookingStatus -> bookingStatus == booking.status) mbBookingStatus
              && maybe True (\paymentStatus -> Just paymentStatus == (booking.payment <&> (.status))) mbBookingPaymentStatus
        )
        bookings
        then paymentFulfillmentStatus
        else evaluateConditions conditions bookings

    withPaymentStatusResponseHandler ::
      ( EncFlow m r,
        EsqDBFlow m r,
        CacheFlow m r,
        MonadFlow m,
        EsqDBReplicaFlow m r,
        ServiceFlow m r,
        SchedulerFlow r,
        HasBAPMetrics m r,
        HasFlowEnv m r '["smsCfg" ::: SmsConfig],
        HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig]
      ) =>
      DFRFSTicketBookingPayment.FRFSTicketBookingPayment ->
      DPaymentOrder.PaymentOrder ->
      ( (DFRFSTicketBookingPayment.FRFSTicketBookingPayment, DPaymentOrder.PaymentOrder, Maybe DPayment.PaymentStatusResp) ->
        m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
      ) ->
      m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
    withPaymentStatusResponseHandler paymentBooking paymentOrder action = action (paymentBooking, paymentOrder, Just paymentStatusResponse)

getFrfsBookingStatus ::
  (CallExternalBPP.FRFSConfirmFlow m r c, HasField "blackListedJobs" r [Text], HasField "cloudType" r (Maybe CloudType), HasMasterCloudForwarder r, Finance.HasActorInfo m r) =>
  (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Kernel.Types.Id.Id DFRFSTicketBooking.FRFSTicketBooking ->
  m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
getFrfsBookingStatus (mbPersonId, merchantId_) bookingId = do
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  booking <- B.runInReplica $ QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Invalid booking id")
  integratedBppConfig <- SIBC.findIntegratedBPPConfigFromEntity booking
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- Master, not replica: frfsBookingStatus may write FAILED earlier in this same request (expired
  -- validTill) and then dispatch on the row it re-read from master, so a replica read here can
  -- report a status this request has already moved past. Only reached for a fully pass-covered
  -- booking -- a non-pass booking with no payment row throws instead -- so the shared path is
  -- untouched.
  let noPaymentRes = do
        latestBooking <- QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Invalid booking id")
        quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId latestBooking.quoteId
        buildFRFSTicketBookingStatusAPIRes latestBooking quoteCategories Nothing
  frfsBookingStatus (personId, merchantId_) (integratedBppConfig.platformType == DIBC.MULTIMODAL) (withPaymentStatusResponseHandler integratedBppConfig booking person noPaymentRes) booking person (\_ _ -> pure ())
  where
    withPaymentStatusResponseHandler ::
      ( EncFlow m r,
        EsqDBFlow m r,
        CacheFlow m r,
        Finance.HasActorInfo m r,
        EsqDBReplicaFlow m r,
        ServiceFlow m r,
        SchedulerFlow r
      ) =>
      DIBC.IntegratedBPPConfig ->
      DFRFSTicketBooking.FRFSTicketBooking ->
      DP.Person ->
      m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes ->
      ((DFRFSTicketBookingPayment.FRFSTicketBookingPayment, DPaymentOrder.PaymentOrder, Maybe DPayment.PaymentStatusResp) -> m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes) ->
      m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
    withPaymentStatusResponseHandler integratedBppConfig booking person noPaymentRes action = do
      mbPaymentBooking <- B.runInReplica $ QFRFSTicketBookingPayment.findTicketBookingPayment booking
      case mbPaymentBooking of
        Nothing -> do
          isFree <- FRFSUtils.noPaymentDue booking
          if isFree then noPaymentRes else throwError $ InvalidRequest "Payment booking not found for approved TicketBookingId"
        Just paymentBooking -> withPaymentOrder paymentBooking
      where
        withPaymentOrder paymentBooking = do
          paymentOrder <- QPaymentOrder.findById paymentBooking.paymentOrderId >>= fromMaybeM (InvalidRequest "Payment order not found for approved TicketBookingId")
          let commonPersonId = Kernel.Types.Id.cast @DP.Person @DPayment.Person booking.riderId
          let orderStatusCall = Payment.orderStatus booking.merchantId booking.merchantOperatingCityId Nothing (getPaymentType (integratedBppConfig.platformType == DIBC.MULTIMODAL) booking.vehicleType) (Just person.id.getId) person.clientSdkVersion paymentOrder.isMockPayment
              commonMerchantOperatingCityId = Kernel.Types.Id.cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity booking.merchantOperatingCityId
          paymentStatusResponse <- DPayment.orderStatusService commonMerchantOperatingCityId commonPersonId paymentOrder.id orderStatusCall
          action (paymentBooking, paymentOrder, Just paymentStatusResponse)

getFrfsBookingList :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Maybe Spec.VehicleCategory -> Environment.Flow [API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes]
getFrfsBookingList (mbPersonId, _merchantId) mbLimit mbOffset mbOverrideEntityId mbVehicleCategory = do
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  bookings <- B.runInReplica $ QFRFSTicketBooking.findAllByRiderId mbLimit mbOffset personId mbVehicleCategory mbOverrideEntityId
  mapM
    ( \booking -> do
        quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId booking.quoteId
        buildFRFSTicketBookingStatusAPIRes booking quoteCategories Nothing
    )
    bookings

-- refunds only reference the order (no transaction-level FK), so attach the order's
-- refunds to whichever transaction was actually CHARGED (the only one refundable).
pairTransactionsWithRefunds :: [DPaymentTransaction.PaymentTransaction] -> [DRefunds.Refunds] -> [(DPaymentTransaction.PaymentTransaction, [DRefunds.Refunds])]
pairTransactionsWithRefunds transactions refunds =
  map (\txn -> (txn, if txn.status == KPayment.CHARGED then refunds else [])) transactions

getFrfsBookingPaymentAttempts :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Id DFRFSTicketBooking.FRFSTicketBooking -> Environment.Flow (Id DFRFSTicketBooking.FRFSTicketBooking, [(DPaymentOrder.PaymentOrder, [(DPaymentTransaction.PaymentTransaction, [DRefunds.Refunds])])])
getFrfsBookingPaymentAttempts (mbPersonId, merchantId) bookingId = do
  booking <- QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Invalid booking id")
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  unless (personId == booking.riderId && merchantId == booking.merchantId) $ throwError AccessDenied
  ticketBookingPayments <- QFRFSTicketBookingPayment.findAllTBPByBookingId bookingId
  orderGroups <-
    mapM
      ( \tbp -> do
          order <- QPaymentOrder.findById tbp.paymentOrderId >>= fromMaybeM (InvalidRequest "Payment order not found for TicketBookingId")
          transactions <- QPaymentTransaction.findAllByOrderId order.id
          refunds <- QRefunds.findAllByOrderId order.shortId
          pure (order, pairTransactionsWithRefunds transactions refunds)
      )
      ticketBookingPayments
  pure (bookingId, orderGroups)

getPaymentAttemptsForCustomer :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.Flow [(DPaymentOrder.PaymentOrder, [(DPaymentTransaction.PaymentTransaction, [DRefunds.Refunds])])]
getPaymentAttemptsForCustomer (mbPersonId, merchantId) mbLimit mbOffset = do
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  orders <- QPaymentOrder.findAllByPersonId personId.getId merchantId.getId mbLimit mbOffset
  -- batched instead of one findAllByOrderId call per order; grouping via a stable sort
  -- on orderId preserves the createdAt-desc order already established per order.
  allTransactions <- QPaymentTransaction.findAllByOrderIds (map (.id) orders)
  let transactionsByOrderId = Map.fromList [(txn.orderId, grp) | grp@(txn : _) <- groupBy (\a b -> a.orderId == b.orderId) (sortOn (.orderId) allTransactions)]
  mapM
    ( \order -> do
        refunds <- QRefunds.findAllByOrderId order.shortId
        let transactions = fromMaybe [] (Map.lookup order.id transactionsByOrderId)
        pure (order, pairTransactionsWithRefunds transactions refunds)
    )
    orders

cancelFRFSTicketBooking :: DFRFSTicketBooking.FRFSTicketBooking -> Environment.Flow ()
cancelFRFSTicketBooking booking = do
  logTagInfo ("BookingId-" <> getId booking.id) ("Cancellation reason " <> show DBCR.ByApplication)
  void $ FRFSUtils.markFRFSBookingStatus DFRFSTicketBooking.FAILED "cancelled_by_application" booking

postFrfsBookingCanCancel :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Id DFRFSTicketBooking.FRFSTicketBooking -> Environment.Flow APISuccess.APISuccess
postFrfsBookingCanCancel (mbPersonId, merchantId) bookingId = do
  merchant <- CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  ticketBooking <- QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Invalid ticketBookingId")
  whenJust mbPersonId $ \personId -> unless (personId == ticketBooking.riderId) $ throwError AccessDenied
  merchantOperatingCity <- CQMOC.findById ticketBooking.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantOperatingCityId- " <> show ticketBooking.merchantOperatingCityId)
  bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId, merchantId = merchant.id.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory ticketBooking.vehicleType), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback merchantOperatingCity.id merchant.id (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory ticketBooking.vehicleType))) >>= fromMaybeM (InternalError "Beckn Config not found")
  mbLiveDecision <- FRFSLiveTrip.getLiveTripDecision ticketBooking
  mbSideEffectData <- CallExternalBPP.cancel merchant merchantOperatingCity bapConfig Spec.SOFT_CANCEL CallExternalBPP.UserInitiated True False mbLiveDecision ticketBooking
  whenJust mbSideEffectData $ \(mRiderNumber, mRiderMobileCountryCode, mRiderLanguage, fareParameters, updatedBooking) ->
    FRFSCancel.handleCancelledSideEffects updatedBooking mRiderNumber mRiderMobileCountryCode mRiderLanguage fareParameters False
  return APISuccess.Success

getFrfsBookingCanCancelStatus :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Id DFRFSTicketBooking.FRFSTicketBooking -> Environment.Flow API.Types.UI.FRFSTicketService.FRFSCanCancelStatus
getFrfsBookingCanCancelStatus (mbPersonId, _) bookingId = do
  ticketBooking <- QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Invalid ticketBookingId")
  whenJust mbPersonId $ \personId -> unless (personId == ticketBooking.riderId) $ throwError AccessDenied
  -- Both stay Nothing when the tier is uncapped, so a client can tell that apart from "none used".
  mbQuota <- FRFSUtils.getCancellationQuota ticketBooking
  mbCancellationsUsed <- forM mbQuota FRFSUtils.getCancellationsUsed
  -- Folded into isCancellable too, so a client reading only that field does not offer a dead button.
  let quotaExhausted = fromMaybe False ((>=) <$> mbCancellationsUsed <*> ((.maxCancellations) <$> mbQuota))
      (mbCancelEntityId, mbCancelEntityName) = case (.source) <$> mbQuota of
        Just (FRFSUtils.PassQuota eid ename) -> (Just eid, ename)
        _ -> (Nothing, Nothing)
  mbLiveDecision <- FRFSLiveTrip.getLiveTripDecision ticketBooking
  let liveDenied = maybe False (not . (.canCancel)) mbLiveDecision
  return $
    FRFSCanCancelStatus
      { cancellationCharges = getAbsoluteValue ticketBooking.cancellationCharges,
        refundAmount = getAbsoluteValue ticketBooking.refundAmount,
        isCancellable = if quotaExhausted || liveDenied then Just False else ticketBooking.isBookingCancellable,
        cancellationsUsed = mbCancellationsUsed,
        maxCancellationCount = (.maxCancellations) <$> mbQuota,
        cancelOverrideEntityType = DFRFSTicketBooking.PassOverride <$ mbCancelEntityId,
        cancelOverrideEntityId = mbCancelEntityId,
        cancelOverrideEntityName = mbCancelEntityName
      }

postFrfsBookingCancel :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Id DFRFSTicketBooking.FRFSTicketBooking -> Environment.Flow APISuccess.APISuccess
postFrfsBookingCancel (mbPersonId, merchantId) bookingId = do
  merchant <- CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  ticketBooking <- QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Invalid booking id")
  whenJust mbPersonId $ \personId -> unless (personId == ticketBooking.riderId) $ throwError AccessDenied
  merchantOperatingCity <- CQMOC.findById ticketBooking.merchantOperatingCityId >>= fromMaybeM (InvalidRequest $ "Invalid merchant operating city id" <> ticketBooking.merchantOperatingCityId.getId)
  bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId, merchantId = merchant.id.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory ticketBooking.vehicleType), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback merchantOperatingCity.id merchant.id (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory ticketBooking.vehicleType))) >>= fromMaybeM (InternalError "Beckn Config not found")
  mbLiveDecision <- FRFSLiveTrip.getLiveTripDecision ticketBooking
  mbSideEffectData <- CallExternalBPP.cancel merchant merchantOperatingCity bapConfig Spec.CONFIRM_CANCEL CallExternalBPP.UserInitiated True False mbLiveDecision ticketBooking
  whenJust mbSideEffectData $ \(mRiderNumber, mRiderMobileCountryCode, mRiderLanguage, fareParameters, updatedBooking) -> do
    FRFSCancel.handleCancelledSideEffects updatedBooking mRiderNumber mRiderMobileCountryCode mRiderLanguage fareParameters False
    FRFSCancelJourney.cancelJourney updatedBooking
  return APISuccess.Success

postFrfsBookingReschedule ::
  (CallExternalBPP.FRFSConfirmFlow m r c, CallExternalBPP.FRFSSearchFlow m r, HasField "blackListedJobs" r [Text], HasField "cloudType" r (Maybe CloudType), HasMasterCloudForwarder r) =>
  (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  API.Types.UI.FRFSTicketService.FRFSRescheduleReq ->
  m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
postFrfsBookingReschedule userInfo oldBookingId req = postFrfsBookingReschedule' userInfo False oldBookingId req

-- | Dashboard-aware variant. `isDashboard = True` marks the call as originating from the ops
-- dashboard, letting the reschedule proceed inside its city/provider's grace window even after the
-- rider's own app would already be blocked. A rider-facing caller can never set this.
postFrfsBookingReschedule' ::
  (CallExternalBPP.FRFSConfirmFlow m r c, CallExternalBPP.FRFSSearchFlow m r, HasField "blackListedJobs" r [Text], HasField "cloudType" r (Maybe CloudType), HasMasterCloudForwarder r) =>
  (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Kernel.Prelude.Bool ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  API.Types.UI.FRFSTicketService.FRFSRescheduleReq ->
  m API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
postFrfsBookingReschedule' (mbPersonId, merchantId) isDashboard oldBookingId req = do
  personId <- fromMaybeM (InvalidRequest "personId not found") mbPersonId
  oldBooking <- B.runInReplica $ QFRFSTicketBooking.findById oldBookingId >>= fromMaybeM (InvalidRequest "Invalid booking id")
  unless (personId == oldBooking.riderId) $ throwError AccessDenied
  -- Optional: a fully pass-covered booking has no payment row. Paid/partial reschedules reuse it; a fully
  -- pass-covered one confirms the staging via the pass-covered path (no reused payment).
  mbOldPayment <- QFRFSTicketBookingPayment.findTicketBookingPayment oldBooking
  -- Lean atomic-swap: reuse the OLD booking's own quote in place (the request no longer carries a client quoteId).
  quote <- B.runInReplica $ QFRFSQuote.findById oldBooking.quoteId >>= fromMaybeM (InvalidRequest "Quote not found for booking being rescheduled")
  integratedBppConfig <- SIBC.findIntegratedBPPConfigFromEntity oldBooking
  case integratedBppConfig.providerConfig of
    DIBC.ONDC _ -> throwError $ InvalidRequest "Reschedule is not supported for ONDC-integrated operators"
    _ -> do
      -- Resolve the reschedule target stops/route. Absent request fields default to the old booking's, so a
      -- trip-only reschedule (no from/to/route in the request) behaves exactly as before. Providing a
      -- different from/to moves the boarding/alighting stop (validated to stay within the same cluster + same fare).
      let newFromCode = fromMaybe oldBooking.fromStationCode req.fromStationCode
          newToCode = fromMaybe oldBooking.toStationCode req.toStationCode
          stopsChanged = newFromCode /= oldBooking.fromStationCode || newToCode /= oldBooking.toStationCode
      newRouteCode <- (req.routeCode <|> oldBooking.routeCode) & fromMaybeM (InvalidRequest "Cannot determine route for this booking, reschedule not supported")
      -- A different route between the same stops still needs a genuine quote for that route (the copy path
      -- would clone the OLD route's stations); so the fresh search runs when the STOPS or the ROUTE changed.
      let routeChanged = oldBooking.routeCode /= Just newRouteCode
          needsFreshSearch = stopsChanged || routeChanged
      serviceTierType <-
        FRFSUtils.getServiceTierTypeFromRouteStationsJson oldBooking.routeStationsJson
          & fromMaybeM (InvalidRequest "Cannot determine service tier for this booking, reschedule not supported")
      mbLiveDecision <- FRFSLiveTrip.getLiveTripDecision oldBooking
      FRFSReschedule.validateRescheduleEligibility oldBooking req.tripId newFromCode newToCode newRouteCode integratedBppConfig mbLiveDecision isDashboard
      bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = oldBooking.merchantOperatingCityId.getId, merchantId = oldBooking.merchantId.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory oldBooking.vehicleType), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback oldBooking.merchantOperatingCityId oldBooking.merchantId (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory oldBooking.vehicleType))) >>= fromMaybeM (InternalError "Beckn Config not found")
      FRFSReschedule.withRescheduleLock oldBooking.id $ do
        freshOldBooking <- QFRFSTicketBooking.findById oldBooking.id >>= fromMaybeM (InvalidRequest "Invalid booking id")
        unless (freshOldBooking.status == DFRFSTicketBooking.CONFIRMED) $
          throwError $ InvalidRequest "Booking is no longer confirmed, cannot be rescheduled"
        oldLeg <-
          QJourneyLeg.findByLegSearchId (Just oldBooking.searchId.getId)
            >>= fromMaybeM (InvalidRequest "Journey leg not found for booking being rescheduled")
        -- Fresh internal search + quote/quote-categories for the staging booking (old quote untouched).
        -- Same stops AND same route (trip-only reschedule): copy the old quote. Different stops (same cluster)
        -- or a different route: run the real Direct search so the new stops/route get a genuine quote, then
        -- enforce same base fare.
        (freshSearchId, stagingQuote, freshCategories) <-
          if needsFreshSearch
            then do
              merchant <- CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
              merchantOperatingCity <- CQMOC.findById oldBooking.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound oldBooking.merchantOperatingCityId.getId)
              freshSearch <- FRFSReschedule.mkFreshSearchForNewStops oldBooking quote req.tripId newFromCode newToCode newRouteCode integratedBppConfig bapConfig.searchTTLSec
              -- Keep the old booking's service tier; blacklist nothing else that would drop it. The real
              -- Direct search (Flow.search + onSearch) persists the quote+categories synchronously.
              let (blSt, blFqt) = JMU.getBlacklistedFilters (Just False) (Just [serviceTierType])
                  routeDetails = [FRFSRouteDetails {startStationCode = newFromCode, endStationCode = newToCode, routeCode = Just newRouteCode, serviceTier = Just serviceTierType}]
              CallExternalBPP.search merchant merchantOperatingCity bapConfig freshSearch Nothing [routeDetails] integratedBppConfig blSt blFqt (fromMaybe True oldBooking.isSingleMode) Nothing False
              newQuotes <- QFRFSQuote.findAllBySearchId freshSearch.id
              newQuote <-
                find (\q -> FRFSUtils.getServiceTierTypeFromRouteStationsJson q.routeStationsJson == Just serviceTierType) newQuotes
                  & fromMaybeM (InvalidRequest "No serviceable quote found for the new stops/route at the same service tier")
              newCategories <- QFRFSQuoteCategory.findAllByQuoteId newQuote.id
              -- Same-fare only: the reused payment fixes the charged amount, so a fare change is not supported.
              -- Compare BASE prices (confirm passes enableOffer=False, so offers are frozen and irrelevant here).
              oldCategories <- QFRFSQuoteCategory.findAllByQuoteId quote.id
              let newBaseFare = sum (map (\c -> c.price.amount * fromIntegral c.selectedQuantity) newCategories)
                  oldBaseFare = sum (map (\c -> c.price.amount * fromIntegral c.selectedQuantity) oldCategories)
              unless (newBaseFare == oldBaseFare) $
                throwError $ InvalidRequest "Reschedule to a different stop or route is only allowed when the fare is unchanged"
              pure (freshSearch.id, newQuote, newCategories)
            else FRFSReschedule.mkFreshSearchAndFreshQuote oldBooking quote req.tripId integratedBppConfig bapConfig.searchTTLSec
        -- Reject a malformed seat selection: duplicate categories, or categories absent from the fresh quote.
        let offeredCategories = maybe [] (map (.category)) req.offered
            validCategories = map (.category) freshCategories
        unless (length offeredCategories == length (nub offeredCategories)) $
          throwError $ InvalidRequest "Duplicate category in reschedule seat selection"
        unless (all (`elem` validCategories) offeredCategories) $
          throwError $ InvalidRequest "Unknown category in reschedule seat selection"
        let selectedQuoteCategories =
              map
                ( \c ->
                    FRFSTicketService.FRFSCategorySelectionReq
                      { quoteCategoryId = c.id,
                        quantity = c.selectedQuantity,
                        seatIds = (.seatIds) <$> find (\s -> s.category == c.category) (fromMaybe [] req.offered)
                      }
                )
                freshCategories
        -- Staging booking is created + confirmed; if confirmation fails the old booking is left untouched.
        eStatusRes <- withTryCatch "FRFSReschedule:confirm" (postFrfsQuoteV2ConfirmUtil (Just personId, merchantId) stagingQuote selectedQuoteCategories Nothing (Just True) (Just False) Nothing integratedBppConfig (Just req.tripId) Nothing Nothing (Just (RescheduleCtx oldBooking.id (mbOldPayment <&> (.id)))) Nothing False)
        statusRes <- case eStatusRes of
          Right r -> pure r
          Left err -> do
            -- Confirmation threw. If a staging booking was already created, roll it back (release its held
            -- seats, restore the old payment's categories, mark it FAILED) -- rollbackFailedReschedule does
            -- all three. If it threw before the staging booking existed, restore the old payment's categories
            -- directly (a fully pass-covered booking has none, so there is nothing to restore).
            mbStaging <- QFRFSTicketBooking.findBySearchId freshSearchId
            case mbStaging of
              Just staging -> do
                eRollback <- withTryCatch "FRFSReschedule:rollbackFailedRescheduleOnConfirmThrow" (FRFSReschedule.rollbackFailedReschedule staging.id)
                case eRollback of
                  Left rbErr -> logError $ "FRFSReschedule: rollbackFailedReschedule failed after confirm threw (manual cleanup needed) stagingBookingId=" <> staging.id.getId <> ": " <> show rbErr
                  Right () -> pure ()
              Nothing -> whenJust mbOldPayment $ \oldPayment -> do
                oldQuoteCategories <- QFRFSQuoteCategory.findAllByQuoteId oldBooking.quoteId
                eRestore <- withTryCatch "FRFSReschedule:restorePaymentCategoriesOnConfirmThrow" (FRFSReschedule.syncPaymentCategories oldPayment.id oldQuoteCategories)
                case eRestore of
                  Left restoreErr -> logError $ "FRFSReschedule: failed to restore old payment categories after confirm threw (manual cleanup needed) oldBookingId=" <> oldBooking.id.getId <> ": " <> show restoreErr
                  Right () -> pure ()
            throwM err
        finalStatus <- getFrfsBookingStatus (Just personId, merchantId) statusRes.bookingId
        if finalStatus.status == DFRFSTicketBooking.CONFIRMED
          then do
            stagingBookingForLeg <- QFRFSTicketBooking.findById statusRes.bookingId >>= fromMaybeM (InvalidRequest "Staging booking not found for leg data refresh")
            eLegRefresh <-
              withTryCatch "FRFSReschedule:refreshJourneyLegData" $
                FRFSReschedule.refreshJourneyLegDataOnReschedule oldLeg freshSearchId stagingBookingForLeg req.tripId newRouteCode newFromCode newToCode integratedBppConfig
            case eLegRefresh of
              Right () -> do
                eCleanup <- withTryCatch "FRFSReschedule:completeReschedule" (FRFSReschedule.completeReschedule oldBooking.id statusRes.bookingId isDashboard)
                case eCleanup of
                  Left err -> logError $ "FRFSReschedule: completeReschedule failed after leg refresh (manual cleanup needed) oldBookingId=" <> oldBooking.id.getId <> ": " <> show err
                  Right () -> pure ()
                pure finalStatus
              Left err -> do
                logError $ "FRFSReschedule: journey-leg data refresh failed, rolling back to keep original booking oldBookingId=" <> oldBooking.id.getId <> ": " <> show err
                res <- withTryCatch "FRFSReschedule:rollbackAfterRefreshFail" (FRFSReschedule.rollbackFailedReschedule statusRes.bookingId)
                case res of
                  Left rbErr -> logError $ "FRFSReschedule: rollbackFailedReschedule failed after refresh failure (manual cleanup needed) stagingBookingId=" <> statusRes.bookingId.getId <> ": " <> show rbErr
                  Right () -> pure ()
                throwError $ InvalidRequest "Reschedule could not be completed, your original booking is unchanged."
          else do
            res <- withTryCatch "FRFSReschedule:rollbackFailedReschedule" (FRFSReschedule.rollbackFailedReschedule statusRes.bookingId)
            case res of
              Left err -> logError $ "FRFSReschedule: rollbackFailedReschedule failed for staging booking " <> statusRes.bookingId.getId <> ": " <> show err
              Right () -> pure ()
            throwError $ InvalidRequest "Reschedule failed: the selected trip could not be confirmed. Your original booking is unchanged."

getFrfsBookingCancelStatus :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Id DFRFSTicketBooking.FRFSTicketBooking -> Environment.Flow FRFSTicketService.FRFSCancelStatus
getFrfsBookingCancelStatus (mbPersonId, _) bookingId = do
  ticketBooking <- QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Invalid booking id")
  whenJust mbPersonId $ \personId -> unless (personId == ticketBooking.riderId) $ throwError AccessDenied
  pure
    FRFSTicketService.FRFSCancelStatus
      { cancellationCharges = getAbsoluteValue ticketBooking.cancellationCharges,
        refundAmount = if ticketBooking.status == DFRFSTicketBooking.CANCELLED then getAbsoluteValue ticketBooking.refundAmount else Nothing
      }

getAbsoluteValue :: Maybe HighPrecMoney -> Maybe HighPrecMoney
getAbsoluteValue mbRefundAmount = case mbRefundAmount of
  Nothing -> Nothing
  Just rfValue -> do
    let HighPrecMoney value = rfValue
    Just (HighPrecMoney $ abs value)

getFrfsConfig :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Context.City -> Environment.Flow API.Types.UI.FRFSTicketService.FRFSConfigAPIRes
getFrfsConfig (pId, mId) opCity = do
  merchantOpCity <- CQMOC.findByMerchantIdAndCity mId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> mId.getId <> " ,city: " <> show opCity)
  Domain.Types.FRFSConfig.FRFSConfig {..} <- getConfig (FRFSConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (InvalidRequest "FRFS Config not found")
  stats <- maybe (pure Nothing) CQP.findPersonStatsById pId
  let isEventOngoing' = fromMaybe False isEventOngoing
      ticketsBookedInEvent = fromMaybe 0 ((.ticketsBookedInEvent) =<< stats)
  return FRFSTicketService.FRFSConfigAPIRes {isEventOngoing = isEventOngoing', cityId = merchantOperatingCityId, ..}

getFrfsAutocomplete ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Text ->
  Kernel.Prelude.Maybe Int ->
  Kernel.Prelude.Maybe Int ->
  Kernel.Prelude.Maybe DIBC.PlatformType ->
  Context.City ->
  Kernel.External.Maps.Types.LatLong ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.Flow API.Types.UI.FRFSTicketService.AutocompleteRes
getFrfsAutocomplete (_, mId) mbInput mbLimit mbOffset _platformType opCity origin vehicle = do
  merchantOpCity <- CQMOC.findByMerchantIdAndCity mId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> mId.getId <> " ,city: " <> show opCity)
  let platformType = fromMaybe DIBC.APPLICATION _platformType
  frfsConfig <-
    getConfig (FRFSConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
      >>= fromMaybeM (InternalError $ "FRFS config not found for merchant operating city Id " <> show merchantOpCity.id)
  integratedBPPConfigs <- SIBC.findAllIntegratedBPPConfig merchantOpCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicle) platformType

  stops <-
    SIBC.fetchAllIntegratedBPPConfigResult integratedBPPConfigs $ \integratedBPPConfig ->
      case mbInput of
        Nothing -> do
          allStops <- OTPRest.findAllStationsByVehicleType Nothing Nothing vehicle integratedBPPConfig
          currentTime <- getCurrentTime
          let serviceableStops = DTB.findBoundedDomain allStops currentTime ++ filter (\stop -> stop.timeBounds == DTB.Unbounded) allStops
              stopsWithinRadius =
                filter
                  ( \stop ->
                      let straightLineDist = highPrecMetersToMeters (CD.distanceBetweenInMeters origin (LatLong (fromMaybe merchantOpCity.lat stop.lat) (fromMaybe merchantOpCity.long stop.lon)))
                       in straightLineDist <= frfsConfig.straightLineDistance
                  )
                  serviceableStops

          stopsWithDistance <- tryStationsAPIWithOSRMDistances mId merchantOpCity origin (mkStationsAPI integratedBPPConfig stopsWithinRadius) integratedBPPConfig
          let stopsWithinActualRadius = filter (\stop -> maybe True (\distance -> distance <= frfsConfig.radius) stop.distance) stopsWithDistance
          return stopsWithinActualRadius
        Just userInput -> do
          matchingStops <- OTPRest.findAllMatchingStations (Just userInput) mbLimit mbOffset vehicle integratedBPPConfig
          currentTime <- getCurrentTime
          let serviceableStops = DTB.findBoundedDomain matchingStops currentTime ++ filter (\stop -> stop.timeBounds == DTB.Unbounded) matchingStops
          stopsWithDistance <- tryStationsAPIWithOSRMDistances mId merchantOpCity origin (mkStationsAPI integratedBPPConfig (filter (\stop -> maybe True (any (`elem` [END, INTERMEDIATE])) stop.possibleTypes) serviceableStops)) integratedBPPConfig
          return stopsWithDistance
  routes <-
    SIBC.fetchAllIntegratedBPPConfigResult integratedBPPConfigs $ \integratedBPPConfig ->
      case mbInput of
        Nothing -> return []
        Just userInput -> do
          matchingRoutes <- OTPRest.findAllMatchingRoutes (Just userInput) mbLimit mbOffset vehicle integratedBPPConfig
          currentTime <- getCurrentTime
          let serviceableRoutes = DTB.findBoundedDomain matchingRoutes currentTime ++ filter (\route -> route.timeBounds == DTB.Unbounded) matchingRoutes

          let routes =
                map
                  ( \route ->
                      FRFSRouteAPI
                        { code = route.code,
                          shortName = route.shortName,
                          longName = route.longName,
                          startPoint = route.startPoint,
                          endPoint = route.endPoint,
                          timeBounds = Just route.timeBounds,
                          totalStops = Nothing,
                          stops = Nothing,
                          waypoints = Nothing,
                          integratedBppConfigId = integratedBPPConfig.id,
                          availableServiceTiers = Nothing
                        }
                  )
                  serviceableRoutes
          return routes
  return API.Types.UI.FRFSTicketService.AutocompleteRes {routes = routes, stops = stops}
  where
    mkStationsAPI integratedBPPConfig =
      map
        ( \Station {..} ->
            FRFSStationAPI
              { color = Nothing,
                routeDetails = Nothing,
                routeCodes = Nothing,
                distance = Nothing,
                sequenceNum = Nothing,
                stationType = Nothing,
                towards = Nothing,
                timeTakenToTravelUpcomingStop = Nothing,
                name = Just name,
                integratedBppConfigId = integratedBPPConfig.id,
                unserviceable = Nothing,
                offRouteLine = Nothing,
                ..
              }
        )

postFrfsTicketVerify ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe DIBC.PlatformType ->
  Context.City ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  API.Types.UI.FRFSTicketService.FRFSTicketVerifyReq ->
  Environment.Flow APISuccess.APISuccess
postFrfsTicketVerify (_mbPersonId, merchantId) _platformType opCity vehicleCategory req = do
  merchantOperatingCity <- CQMOC.findByMerchantIdAndCity merchantId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchantId.getId <> "-city-" <> show opCity)
  bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId, merchantId = merchantId.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (frfsVehicleCategoryToBecknVehicleCategory vehicleCategory), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback merchantOperatingCity.id merchantId (show Spec.FRFS) (frfsVehicleCategoryToBecknVehicleCategory vehicleCategory))) >>= fromMaybeM (InternalError "Beckn Config not found")
  let platformType = fromMaybe DIBC.APPLICATION _platformType
  _ <- CallExternalBPP.verifyTicket merchantId merchantOperatingCity bapConfig vehicleCategory req.qrData platformType
  return APISuccess.Success

postFrfsBookingFeedback ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id DFRFSTicketBooking.FRFSTicketBooking ->
    API.Types.UI.FRFSTicketService.FRFSBookingFeedbackReq ->
    Environment.Flow APISuccess.APISuccess
  )
postFrfsBookingFeedback (mbPersonId, merchantId) bookingId req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  merchant <- CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  booking <- QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Invalid booking id")
  unless (booking.riderId == personId) $ throwError (InvalidRequest "Booking does not belong to this rider")

  let (isFareAccepted, feedbackDetails, mbDriverRating, mbFleetRating) = case req of
        FRFSTicketService.BookingFareAccepted fareAcceptedReq -> (Just fareAcceptedReq.isFareAccepted, Nothing, Nothing, Nothing)
        FRFSTicketService.BookingFeedback feedbackReq -> (Nothing, Just feedbackReq.feedbackDetails, Nothing, Nothing)
        FRFSTicketService.BookingRating ratingReq -> (Nothing, ratingReq.feedbackDetails, ratingReq.driverRating, ratingReq.fleetRating)
  whenJust mbDriverRating $ \v -> unless (v >= 1 && v <= 5) $ throwError (InvalidRequest "Driver rating value should be between 1 and 5")
  whenJust mbFleetRating $ \v -> unless (v >= 1 && v <= 5) $ throwError (InvalidRequest "Fleet rating value should be between 1 and 5")
  (mbDriverBadges, mbFleetBadges) <- case req of
    FRFSTicketService.BookingRating ratingReq -> resolveChipBadges booking mbDriverRating mbFleetRating (fromMaybe [] ratingReq.feedbackAnswers)
    _ -> pure (Nothing, Nothing)

  existingFeedback <- QFRFSTicketBookingFeedback.findByBookingId bookingId
  case existingFeedback of
    Just old ->
      void $
        QFRFSTicketBookingFeedback.updateByBookingId
          (isFareAccepted <|> old.isFareAccepted)
          (feedbackDetails <|> old.feedbackDetails)
          (mbDriverRating <|> old.driverRating)
          (mbFleetRating <|> old.fleetRating)
          bookingId
    Nothing -> do
      feedbackId <- generateGUID
      now <- getCurrentTime
      let feedback =
            DFRFSTicketBookingFeedback.FRFSTicketBookingFeedback
              { id = feedbackId,
                bookingId = bookingId,
                isFareAccepted = isFareAccepted,
                feedbackDetails = feedbackDetails,
                driverRating = mbDriverRating,
                fleetRating = mbFleetRating,
                merchantId = merchantId,
                merchantOperatingCityId = booking.merchantOperatingCityId,
                createdAt = now,
                updatedAt = now
              }
      void $ QFRFSTicketBookingFeedback.create feedback

  case req of
    -- The rider's feedback row is already durably written above. A BPP outage must not turn
    -- that success into an error response, so failures here are logged and swallowed.
    FRFSTicketService.BookingRating ratingReq ->
      withTryCatch "forwardShuttleRating" (forwardShuttleRating merchant booking ratingReq mbDriverBadges mbFleetBadges)
        >>= \case
          Right _ -> pure ()
          Left err -> logError $ "Error forwarding shuttle driver rating to BPP: " <> show err
    _ -> pure ()

  return APISuccess.Success

-- | Forward a shuttle driver rating to dynamic-offer-driver-app (BPP) so it can update the
-- driver's DriverStats and the bus/fleet aggregate. The two are independent: a booking with no
-- recorded driver still forwards its bus rating, and only the driver half is dropped.
forwardShuttleRating :: Merchant.Merchant -> DFRFSTicketBooking.FRFSTicketBooking -> FRFSTicketService.BookingRatingReq -> Maybe [CallBPPInternal.BadgeMetadata] -> Maybe [Text] -> Environment.Flow ()
forwardShuttleRating merchant booking ratingReq mbDriverBadges mbFleetBadges =
  when (isJust ratingReq.driverRating || isJust ratingReq.fleetRating || isJust mbDriverBadges || isJust mbFleetBadges) $ do
    mbGtfsId <- fmap (.feedKey) <$> CQIBC.findById booking.integratedBppConfigId
    let mbFleetNumber = booking.finalBoardedVehicleNumber <|> booking.vehicleNumber
        mbDriverRating = if isJust booking.driverId then ratingReq.driverRating else Nothing
        mbFleetRating = if isJust mbFleetNumber && isJust mbGtfsId then ratingReq.fleetRating else Nothing
        mbDriverBadgesToSend = if isJust booking.driverId then mbDriverBadges else Nothing
        mbFleetBadgesToSend = if isJust mbFleetNumber && isJust mbGtfsId then mbFleetBadges else Nothing
    when (isJust ratingReq.driverRating && isNothing mbDriverRating) $
      logWarning $ "FRFS rating: booking " <> booking.id.getId <> " has no driverId; dropping the driver rating."
    when (isJust ratingReq.fleetRating && isNothing mbFleetRating) $
      logWarning $ "FRFS rating: booking " <> booking.id.getId <> " has no boarded vehicle or gtfsId; dropping the fleet rating."
    when (isJust mbDriverRating || isJust mbFleetRating || isJust mbDriverBadgesToSend || isJust mbFleetBadgesToSend) $ do
      let ratingBppReq =
            CallBPPInternal.FRFSBookingRatingReq
              { bookingId = booking.id.getId,
                driverBadgeToken = booking.driverId,
                driverRating = mbDriverRating,
                fleetRating = mbFleetRating,
                feedbackDetails = ratingReq.feedbackDetails,
                driverBadges = mbDriverBadgesToSend,
                fleetBadges = mbFleetBadgesToSend,
                fleetNumber = mbFleetNumber,
                gtfsId = mbGtfsId,
                merchantId = merchant.driverOfferMerchantId
              }
      void $ CallBPPInternal.sendFrfsBookingRating merchant.driverOfferApiKey merchant.driverOfferBaseUrl ratingBppReq

-- | Chips the rider picked, kept only when the question belongs to the booking's travel mode and to
-- the star value given for its category, and the key is one of that question's badges; split by category.
-- A category with no star in this request keeps no chips, since chip questions are shown per star value.
-- Driver chips carry their English text like ride-hailing's, since the driver profile shows it.
resolveChipBadges :: DFRFSTicketBooking.FRFSTicketBooking -> Maybe Int -> Maybe Int -> [DFF.FeedbackAnswer] -> Environment.Flow (Maybe [CallBPPInternal.BadgeMetadata], Maybe [Text])
resolveChipBadges booking mbDriverRating mbFleetRating answers
  | null answers = pure (Nothing, Nothing)
  | otherwise = do
    rows <- CQFF.findAllFeedbackByMerchantOpCityId booking.merchantOperatingCityId
    let travelMode = JMTypes.castCategoryToMode booking.vehicleType
        modeRows = filter (\row -> row.travelMode == Just travelMode) rows
        matchesRating mbRating row = maybe False (\stars -> isNothing row.rating || row.rating == Just stars) mbRating
        chipsFor category mbRating =
          nubBy
            (\chip otherChip -> chip.badgeKey == otherChip.badgeKey)
            [ chip
              | answer <- answers,
                row <- modeRows,
                row.id.getId == answer.questionId,
                row.categoryName == category,
                matchesRating mbRating row,
                chip <- mapMaybe (DFeedback.findByBadgeKey answer.answer) (fromMaybe [] row.badges)
            ]
        nonEmptyChips chips = if null chips then Nothing else Just chips
    pure (nonEmptyChips (chipsFor DFF.DRIVER mbDriverRating), nonEmptyChips (map (.badgeKey) (chipsFor DFF.VEHICLE mbFleetRating)))

getFrfsBookingRating ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id DFRFSTicketBooking.FRFSTicketBooking ->
    Environment.Flow API.Types.UI.FRFSTicketService.FRFSBookingRatingAggRes
  )
getFrfsBookingRating (mbPersonId, merchantId) bookingId = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  merchant <- CQM.findById merchantId >>= fromMaybeM (InvalidRequest "Invalid merchant id")
  booking <- QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Invalid booking id")
  unless (booking.riderId == personId) $ throwError (InvalidRequest "Booking does not belong to this rider")
  mbGtfsId <- fmap (.feedKey) <$> CQIBC.findById booking.integratedBppConfigId
  let fleetNumber = booking.finalBoardedVehicleNumber <|> booking.vehicleNumber
  if isNothing booking.driverId && isNothing fleetNumber
    then pure emptyBookingRatingAgg
    else
      withTryCatch "getFrfsBookingRatingAgg" (CallBPPInternal.getFrfsBookingRatingAgg merchant.driverOfferApiKey merchant.driverOfferBaseUrl merchant.driverOfferMerchantId booking.driverId fleetNumber mbGtfsId)
        >>= \case
          Right res ->
            pure
              API.Types.UI.FRFSTicketService.FRFSBookingRatingAggRes
                { driverRating = res.driverRating,
                  driverRatingCount = res.driverRatingCount,
                  fleetRating = res.fleetRating,
                  fleetRatingCount = res.fleetRatingCount
                }
          Left err -> do
            logError $ "Error fetching FRFS driver/fleet rating aggregates: " <> show err
            pure emptyBookingRatingAgg

emptyBookingRatingAgg :: API.Types.UI.FRFSTicketService.FRFSBookingRatingAggRes
emptyBookingRatingAgg =
  API.Types.UI.FRFSTicketService.FRFSBookingRatingAggRes
    { driverRating = Nothing,
      driverRatingCount = Nothing,
      fleetRating = Nothing,
      fleetRatingCount = Nothing
    }

tryStationsAPIWithOSRMDistances :: Id Merchant.Merchant -> MerchantOperatingCity -> LatLong -> [FRFSStationAPI] -> DIBC.IntegratedBPPConfig -> Environment.Flow [FRFSStationAPI]
tryStationsAPIWithOSRMDistances merchantId merchantOpCity origin stops integratedBPPConfig = do
  if null stops
    then return []
    else do
      let transformedStops =
            map
              ( \stop ->
                  StationResult
                    { lat = fromMaybe merchantOpCity.lat stop.lat,
                      lon = fromMaybe merchantOpCity.long stop.lon,
                      code = stop.code,
                      routeCodes = stop.routeCodes,
                      name = stop.name,
                      stationType = stop.stationType,
                      sequenceNum = stop.sequenceNum,
                      parentStopCode = stop.parentStopCode,
                      unserviceable = stop.unserviceable,
                      offRouteLine = stop.offRouteLine
                    }
              )
              stops

      let maxBatchSize = 100
          stopBatches = chunksOf maxBatchSize transformedStops

      batchedResults <- fmap concat $
        forM stopBatches $ \batch -> do
          res <-
            withTryCatch "getFrfsAutocompleteDistances:tryStationsAPIWithOSRMDistances" $
              Maps.getFrfsAutocompleteDistances merchantId merchantOpCity.id Nothing $
                GetDistancesReq
                  { origins = NonEmpty.fromList batch,
                    destinations = NonEmpty.fromList [origin],
                    distanceUnit = Meter,
                    sourceDestinationMapping = Nothing,
                    travelMode = Just Maps.CAR
                  }
          case res of
            Left _ -> return $ map (\StationResult {..} -> FRFSStationAPI {lat = Just lat, lon = Just lon, address = Nothing, color = Nothing, routeDetails = Nothing, distance = Nothing, towards = Nothing, timeTakenToTravelUpcomingStop = Nothing, integratedBppConfigId = integratedBPPConfig.id, ..}) batch
            Right stopsDistanceResp ->
              return $ map (\stop -> mkStopToAPI stop.origin stop.distance) (NonEmpty.toList stopsDistanceResp)

      return batchedResults
  where
    mkStopToAPI stop distance =
      FRFSStationAPI
        { name = stop.name,
          code = stop.code,
          routeCodes = stop.routeCodes,
          lat = Just stop.lat,
          lon = Just stop.lon,
          distance = Just distance,
          stationType = stop.stationType,
          sequenceNum = stop.sequenceNum,
          parentStopCode = stop.parentStopCode,
          timeTakenToTravelUpcomingStop = Nothing,
          address = Nothing,
          color = Nothing,
          routeDetails = Nothing,
          towards = Nothing,
          integratedBppConfigId = integratedBPPConfig.id,
          unserviceable = stop.unserviceable,
          offRouteLine = stop.offRouteLine
        }

postFrfsStationsPossibleStops ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Context.City ->
  Kernel.Prelude.Maybe DIBC.PlatformType ->
  Spec.VehicleCategory ->
  API.Types.UI.FRFSTicketService.FRFSPossibleStopsReq ->
  Environment.Flow [API.Types.UI.FRFSTicketService.FRFSStationAPI]
postFrfsStationsPossibleStops (_personId, mId) mbCity _platformType vehicleType_ req = do
  merchantOpCity <-
    case mbCity of
      Nothing ->
        CQMOC.findById (Id "407c445a-2200-c45f-8d67-6f6dbfa28e73")
          >>= fromMaybeM (MerchantOperatingCityNotFound "merchantOpCityId-407c445a-2200-c45f-8d67-6f6dbfa28e73")
      Just city ->
        CQMOC.findByMerchantIdAndCity mId city
          >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> mId.getId <> "-city-" <> show city)
  let platformType = fromMaybe DIBC.APPLICATION _platformType
  integratedBPPConfigs <- SIBC.findAllIntegratedBPPConfig merchantOpCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicleType_) platformType

  allPossibleEndStops <- SIBC.fetchAllIntegratedBPPConfigResult integratedBPPConfigs $ \integratedBPPConfig -> do
    endStopsForAllStarts <- mapM (getPossibleEndStopsForStartStation integratedBPPConfig) req.stationCodes
    return $ concat endStopsForAllStarts

  let uniqueEndStops = nubBy (\a b -> a.code == b.code) allPossibleEndStops
  return uniqueEndStops
  where
    getPossibleEndStopsForStartStation :: DIBC.IntegratedBPPConfig -> Text -> Environment.Flow [API.Types.UI.FRFSTicketService.FRFSStationAPI]
    getPossibleEndStopsForStartStation integratedBPPConfig startStationCode = do
      currentTime <- getCurrentTime
      routesWithStop <- OTPRest.getRouteStopMappingByStopCode startStationCode integratedBPPConfig
      let routeCodes = nub $ map (.routeCode) routesWithStop
      routeStops <- EulerHS.Prelude.concatMapM (\routeCode -> OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig) routeCodes
      -- A route's stops are platforms, so a station is served at whichever of its platforms the
      -- route calls at. Resolved once per start station, not per route.
      startStationCodes <- OTPRest.getEquivalentStopCodes startStationCode integratedBPPConfig
      let serviceableStops = DTB.findBoundedDomain routeStops currentTime ++ filter (\stop -> stop.timeBounds == DTB.Unbounded) routeStops
          groupedStopsByRouteCode = groupBy (\a b -> a.routeCode == b.routeCode) $ sortBy (compare `on` (.routeCode)) serviceableStops
          possibleEndStops =
            groupBy (\a b -> a.stopCode == b.stopCode) $
              sortBy (compare `on` (.stopCode)) $
                concatMap
                  ( \stops ->
                      let mbStartStopSequence = (.sequenceNum) <$> find (\stop -> stop.stopCode `elem` startStationCodes) stops
                       in sortBy (compare `on` (.sequenceNum)) $ filter (\stop -> maybe False (\startStopSequence -> stop.stopCode `notElem` startStationCodes && stop.sequenceNum > startStopSequence) mbStartStopSequence) stops
                  )
                  groupedStopsByRouteCode
      let endStops =
            concatMap
              ( \routeStops' ->
                  case routeStops' of
                    routeStop : xs ->
                      let routeCodes' = nub $ routeStop.routeCode : map (.routeCode) xs
                       in [ FRFSStationAPI
                              { name = Just routeStop.stopName,
                                code = routeStop.stopCode,
                                routeCodes = Just routeCodes',
                                lat = Just routeStop.stopPoint.lat,
                                lon = Just routeStop.stopPoint.lon,
                                integratedBppConfigId = integratedBPPConfig.id,
                                stationType = Nothing,
                                sequenceNum = Nothing,
                                address = Nothing,
                                distance = Nothing,
                                color = Nothing,
                                routeDetails = Nothing,
                                towards = Nothing,
                                timeTakenToTravelUpcomingStop = Nothing,
                                parentStopCode = Just startStationCode, -- Set the parent stop code
                                unserviceable = routeStop.unserviceable,
                                offRouteLine = Nothing
                              }
                          ]
                    _ -> []
              )
              possibleEndStops
      return endStops

select :: (CallExternalBPP.FRFSConfirmFlow m r c, HasField "blackListedJobs" r [Text], HasField "cloudType" r (Maybe CloudType), HasMasterCloudForwarder r) => Merchant -> MerchantOperatingCity -> BecknConfig -> DFRFSQuote.FRFSQuote -> [FRFSTicketService.FRFSCategorySelectionReq] -> Maybe CrisSdkResponse -> Maybe Bool -> Maybe Bool -> m ()
select merchant merchantOperatingCity bapConfig quote selectedQuoteCategories crisSdkResponse isSingleMode mbEnableOffer = do
  quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId quote.id
  updatedQuoteCategories <-
    updateQuoteCategoriesWithSelections
      Nothing
      ( selectedQuoteCategories <&> \category ->
          QuoteCategorySelection
            { qcQuoteCategoryId = category.quoteCategoryId,
              qcQuantity = category.quantity,
              qcSeatIds = category.seatIds,
              qcSeatLabels = Nothing
            }
      )
      quoteCategories
  CallExternalBPP.select merchant merchantOperatingCity bapConfig quote updatedQuoteCategories crisSdkResponse isSingleMode mbEnableOffer

getFrfsTripRouteSeats ::
  ( Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Environment.Flow SeatLayoutResp
getFrfsTripRouteSeats (mbPersonId, _merchantId) tripId routeId mbFromStopCode mbToStopCode vehicleNumber = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  personCityInfo <- QP.findCityInfoById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = personCityInfo.merchantOperatingCityId.getId}) Nothing
  let seatBookingCleanupTtl' = mRiderConfig >>= (.seatBookingCleanupTtl)
  shouldRun <- Hedis.setNxExpire "frfs:seat_hold_reaper_lock" (fromMaybe 120 seatBookingCleanupTtl') ("1" :: Text)
  when shouldRun $
    fork "frfs-seat-hold-reaper" SeatHold.seatHoldReaperImpl
  logInfo $ "FRFSTicketService:getFrfsTripRouteSeats routeId=" <> routeId <> " tripId=" <> tripId <> " vehicleNumber=" <> show vehicleNumber <> " from=" <> show mbFromStopCode <> " to=" <> show mbToStopCode

  let cityId = personCityInfo.merchantOperatingCityId
  integratedBPPConfig <- fromMaybeM (InvalidRequest "Integrated BPP config not found") =<< listToMaybe <$> SIBC.findAllIntegratedBPPConfig cityId Enums.BUS DIBC.MULTIMODAL

  vehicleNo <- vehicleNumber & fromMaybeM (InvalidRequest "Vehicle number not found")
  seatLayoutId <-
    CQVehicleSeatLayoutMapping.findByVehicleNoAndGtfsIdCached vehicleNo integratedBPPConfig.feedKey
      >>= fromMaybeM (InvalidRequest "Seat layout mapping not found for vehicle")
      <&> (.seatLayoutId)
  seats <- CQSeat.findAllByLayoutId seatLayoutId

  fromToStops <- case (mbFromStopCode, mbToStopCode) of
    (Just fromStopCode, Just toStopCode) -> do
      mIndices <- JMU.getRouteStopIndices routeId fromStopCode toStopCode integratedBPPConfig
      case mIndices of
        Just (fromIdx, toIdx) -> pure (fromIdx, toIdx)
        _ -> throwError $ InvalidRequest "Invalid from/to stop code"
    _ -> return (0, maxBound :: Int)
  let (fromIdx, toIdx) = fromToStops
  rawSeatListWithStatus <- SeatBooking.getTripAvailability tripId fromIdx toIdx seats
  seatLayout <- QSeatLayout.findById seatLayoutId >>= fromMaybeM (InvalidRequest "SeatLayout not found")
  let seatListWithStatus = map (applyQuotaLogic fromIdx toIdx) rawSeatListWithStatus
  let availCount = length $ filter (\s -> s.status == API.Types.UI.FRFSTicketService.AVAILABLE) seatListWithStatus
  logInfo $ "FRFSTicketService:getFrfsTripRouteSeats tripId=" <> tripId <> " totalSeats=" <> show (length seatListWithStatus) <> " available=" <> show availCount
  return $ SeatLayoutResp {seatLayout = seatLayout, seats = seatListWithStatus}
  where
    applyQuotaLogic :: Int -> Int -> SeatWithStatus -> SeatWithStatus
    applyQuotaLogic fromIdx toIdx seatWithStatus =
      if JMU.meetsSeatQuota fromIdx toIdx seatWithStatus.seat
        then seatWithStatus
        else seatWithStatus {SeatWithStatus.status = BLOCKED}

getFrfsRouteSeatLayout ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Environment.Flow API.Types.UI.FRFSTicketService.SeatLayoutDetailsResp
getFrfsRouteSeatLayout (mbPersonId, _merchantId) routeId mbVehicleNumber = do
  logInfo $ "FRFSTicketService:getFrfsRouteSeatLayout routeId=" <> routeId <> " vehicleNumber=" <> show mbVehicleNumber
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  personCityInfo <- QP.findCityInfoById personId >>= fromMaybeM (PersonNotFound personId.getId)

  let cityId = personCityInfo.merchantOperatingCityId
  integratedBPPConfig <- fromMaybeM (InvalidRequest "Integrated BPP config not found") =<< listToMaybe <$> SIBC.findAllIntegratedBPPConfig cityId Enums.BUS DIBC.MULTIMODAL

  vehicleNo <- mbVehicleNumber & fromMaybeM (InvalidRequest "Vehicle number not found")
  seatLayoutId <-
    CQVehicleSeatLayoutMapping.findByVehicleNoAndGtfsIdCached vehicleNo integratedBPPConfig.feedKey
      >>= fromMaybeM (InvalidRequest "Seat layout mapping not found for vehicle")
      <&> (.seatLayoutId)

  seats <- CQSeat.findAllByLayoutId seatLayoutId
  seatLayout <- QSeatLayout.findById seatLayoutId >>= fromMaybeM (InvalidRequest "SeatLayout not found")
  logInfo $ "FRFSTicketService:getFrfsRouteSeatLayout routeId=" <> routeId <> " seatLayoutId=" <> seatLayoutId.getId <> " seatCount=" <> show (length seats)
  return $ SeatLayoutDetailsResp {seatLayout = seatLayout, seats = seats}

postFrfsRouteServiceability ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  FRFSTicketService.FRFSRouteServiceabilityReq ->
  Environment.Flow API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle
postFrfsRouteServiceability (mbPersonId, _merchantId) routeId req = do
  logInfo $ "FRFSTicketService:postFrfsRouteServiceability routeId=" <> routeId
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)

  let cityId = person.merchantOperatingCityId
  integratedBPPConfig <- fromMaybeM (InvalidRequest "Integrated BPP config not found") =<< listToMaybe <$> SIBC.findAllIntegratedBPPConfig cityId Enums.BUS DIBC.MULTIMODAL

  busesForRoutes <- CQMMB.getBusesForRoutes [routeId] integratedBPPConfig

  schedulesForRoutes <-
    mapConcurrently
      (\routeCode -> OTPRest.getRouteBusSchedule routeCode Nothing integratedBPPConfig)
      [routeId]

  frfsTierMap <- map (\t -> (t._type, t)) <$> CQFRFSVehicleServiceTier.findAllByMerchantOperatingCityIdAndIntegratedBPPConfigId cityId integratedBPPConfig.id
  routesWithLiveVehicles <-
    catMaybes
      <$> mapConcurrently
        (\(r, s) -> JMRouteServiceability.buildRouteWithLiveVehicle r s integratedBPPConfig req.startStopCode req.endStopCode frfsTierMap Nothing 5 (fromMaybe False req.allowUpcomingTrips) False Nothing Nothing)
        (zip busesForRoutes schedulesForRoutes)

  case routesWithLiveVehicles of
    (result : _) -> return result
    [] ->
      return $
        API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle
          { liveVehicles = [],
            schedules = [],
            routeCode = routeId,
            routeShortName = "",
            routeTag = Nothing,
            overrideSourceStopCode = Nothing,
            overrideDestinationStopCode = Nothing
          }

getFrfsActiveRoutes ::
  (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) ->
  Spec.VehicleCategory ->
  Environment.Flow [FRFSTicketService.ActiveRouteRes]
getFrfsActiveRoutes (mbPersonId, merchantId) vehicleType = do
  case vehicleType of
    Spec.BUS -> do
      personId <- mbPersonId & fromMaybeM (InvalidRequest "Invalid person id")
      personCityInfo <- CQP.findCityInfoById personId >>= fromMaybeM (PersonCityInformationNotFound personId.getId)
      baseUrl <- MM.getOTPRestServiceReq merchantId personCityInfo.merchantOperatingCityId
      bppConfigs <- SIBC.findAllIntegratedBPPConfig personCityInfo.merchantOperatingCityId (frfsVehicleCategoryToBecknVehicleCategory vehicleType) DIBC.MULTIMODAL
      nandiRoutes <- concat <$> mapM (NandiFlow.getRoutesServedToday baseUrl) (nub $ map (.feedKey) bppConfigs)
      pure $ map (\r -> FRFSTicketService.ActiveRouteRes {routeId = r.routeId, lastScheduleTime = r.lastScheduleTime}) nandiRoutes
    _ -> pure []

getFrfsTripRouteManifest ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Text ->
  Text ->
  Environment.Flow FRFSTripPassengerManifestResp
getFrfsTripRouteManifest (mbPersonId, _merchantId) tripId routeId = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- Conductor view (passenger names and phones): only a GIMS-verified conductor login may read it.
  unless (person.identifierType == DP.CONDUCTORTOKEN && isJust person.operatorBadgeToken) $ throwError AccessDenied
  buildTripRouteManifest tripId routeId

buildTripRouteManifest ::
  Text ->
  Text ->
  Environment.Flow FRFSTripPassengerManifestResp
buildTripRouteManifest tripId routeId = do
  bookings <- JMU.measureLatency (QFRFSTicketBooking.findAllConfirmedByTripId tripId) "findAllByTripId"
  case listToMaybe bookings of
    Nothing ->
      pure $ FRFSTripPassengerManifestResp {manifest = []}
    Just firstBooking -> buildManifestForBookings firstBooking bookings tripId routeId

buildManifestForBookings ::
  DFRFSTicketBooking.FRFSTicketBooking ->
  [DFRFSTicketBooking.FRFSTicketBooking] ->
  Text ->
  Text ->
  Environment.Flow FRFSTripPassengerManifestResp
buildManifestForBookings firstBooking bookings tripId routeId = do
  integratedBPPConfig <- SIBC.findIntegratedBPPConfigById firstBooking.integratedBppConfigId
  -- a shared-route feed (our own drivers) carries knobs; an operator feed does not and gets no passenger state
  let (waybillNo, tripNo) = JMU.getWaybillNoAndTripNoFromTripId tripId
  schedule <- JMU.measureLatency (OTPRest.getBusTripSchedule waybillNo tripNo routeId integratedBPPConfig) "getBusTripSchedule"
  scheduleDetail <-
    schedule & listToMaybe
      & fromMaybeM (InvalidRequest "Bus schedule not found")
  let stops = scheduleDetail.eta
  let bookingIds = map (.id) bookings
  allTickets <- JMU.measureLatency (QFRFSTicket.findAllByTicketBookingIds bookingIds) "findAllByTicketBookingIds"
  let ticketMap = Map.fromListWith (++) $ map (\t -> (t.frfsTicketBookingId, [t])) allTickets
  let riderIds = map (.riderId) bookings
  persons <- JMU.measureLatency (QP.findAllByIds riderIds) "findAllByIds"
  let personMap = Map.fromList $ map (\p -> (p.id, p)) persons
  -- Booked ticket quantity is the quantity that was actually paid for and ticketed, which lives on the payment
  -- categories of the booking's ticket-generation payment (frfsTicketBookingPaymentIdForTicketGeneration). On a
  -- multi-init re-order the quote categories are overwritten to the latest order and can diverge from what was
  -- paid, so we prefer payment categories -- mirroring ticket generation in SharedLogic.FRFSStatus -- and fall
  -- back to quote categories only for the (rare) confirmed booking that has no payment categories.
  quantityOf <- JMU.measureLatency (FRFSUtils.bookedQuantityLookup bookings) "bookedQuantityLookup"
  passengerData <- forM bookings $ \booking ->
    case Map.lookup booking.riderId personMap of
      Nothing -> pure Nothing
      Just person -> do
        mobileNumber <- mapM decrypt person.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
        let frfsTickets = fromMaybe [] (Map.lookup booking.id ticketMap)
        let isCheckedIn = any (\t -> t.status == DFRFSTicket.USED) frfsTickets
        let pName = Data.Text.intercalate " " $ catMaybes [person.firstName, person.lastName]
        let bookingQuantity = quantityOf booking
        let pInfo =
              PassengerInfo
                { personId = person.id,
                  name = pName,
                  phone = mobileNumber,
                  bookingId = booking.id,
                  checkedIn = isCheckedIn,
                  quantity = bookingQuantity,
                  hasOtp = False,
                  state = Nothing
                }
        pure $ Just (booking.fromStationCode, booking.toStationCode, pInfo)
  let validPassengerData = catMaybes passengerData
  let boardingMap = Map.fromListWith (++) [(fromStop, [p]) | (fromStop, _, p) <- validPassengerData]
  let alightingMap = Map.fromListWith (++) [(toStop, [p]) | (_, toStop, p) <- validPassengerData]
  let stopManifests =
        map
          ( \stop ->
              let sCode = stop.stopCode
               in PassengerStopManifest
                    { stopCode = sCode,
                      stopName = stop.stopName,
                      boardingPassengers = fromMaybe [] (Map.lookup sCode boardingMap),
                      alightingPassengers = fromMaybe [] (Map.lookup sCode alightingMap)
                    }
          )
          stops
  pure $
    FRFSTripPassengerManifestResp
      { manifest = stopManifests
      }

postFrfsFleetOperatorTripAction ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  FRFSTicketService.FleetOperatorTripActionReq ->
  Environment.Flow FRFSTicketService.FleetOperatorTripActionResp
postFrfsFleetOperatorTripAction (mbPersonId, merchantId) req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Invalid person id")
  personCityInfo <- CQP.findCityInfoById personId >>= fromMaybeM (PersonCityInformationNotFound personId.getId)
  postFrfsFleetOperatorTripAction' (merchantId, personCityInfo.merchantOperatingCityId) req

-- | City-anchored variant for the dashboard, which has no logged-in customer to derive the operating city from.
postFrfsFleetOperatorTripAction' ::
  ( Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id DMOC.MerchantOperatingCity
  ) ->
  FRFSTicketService.FleetOperatorTripActionReq ->
  Environment.Flow FRFSTicketService.FleetOperatorTripActionResp
postFrfsFleetOperatorTripAction' (merchantId, merchantOperatingCityId) req = do
  baseUrl <- MM.getOTPRestServiceReq merchantId merchantOperatingCityId
  bppConfig <- fromMaybeM (InvalidRequest "Integrated BPP config not found") . listToMaybe =<< SIBC.findAllIntegratedBPPConfig merchantOperatingCityId Enums.BUS DIBC.MULTIMODAL
  let gtfsId = bppConfig.feedKey
      anchor =
        GimsOperationAnchor
          { conductor_token = req.conductorToken,
            driver_token = req.driverToken,
            vehicle_number = req.vehicleNumber
          }
  -- currentOperation returns the waybill + the ordered real (non-dead, non-inactive) trip_numbers
  -- directly. Cheaper than currentTripDetails, which also resolves route names per trip that we'd
  -- discard here. We drive tripAction off these real numbers, not a contiguous 1-based sequence.
  gimsOps <- NandiFlow.gimsCurrentOperation baseUrl gtfsId anchor
  let waybillNo = gimsOps.waybill_no
      allTripNumbers = fromMaybe [1 .. gimsOps.number_of_trips] gimsOps.trip_numbers
      redisKey = waybillNo <> ":tripnumber"
  mbPrevTrip <- Hedis.get redisKey
  let prevTrip = fromMaybe 0 (mbPrevTrip :: Maybe Int)
  case req.action of
    FOTripAction.TripStart -> do
      -- Next real (non-dead) trip number after the last one started. GIMS sends the actual
      -- trip_numbers (e.g. [2,3] when trip 1 is a dead-trip), so advance through those rather
      -- than assuming a contiguous 1-based sequence.
      nextTrip <- listToMaybe (filter (> prevTrip) allTripNumbers) & fromMaybeM (InvalidRequest "No more trips available for this waybill")
      now <- getCurrentTime
      let epochNow = round (utcTimeToPOSIXSeconds now * 1000) :: Int64
      void $ NandiFlow.gimsTripAction baseUrl gtfsId GimsTripActionReq {action = GimsTripActionStart, trip_number = Just nextTrip, timestamp = Just epochNow, conductor_token = req.conductorToken, driver_token = req.driverToken, vehicle_number = req.vehicleNumber}
      Hedis.setExp redisKey nextTrip 172800 -- 2 days TTL for the trip number in Redis
      -- Trip-start passenger notifications are now triggered from the provider (BPP) tripAction
      -- over the internal API (see `notifyBusTripStartedForTrip` + FRFSInternal), since the
      -- fleet-operator flow is migrating to the provider side. Keeping it only there avoids
      -- double-notifying riders when both endpoints exist during migration.
      pure
        FRFSTicketService.FleetOperatorTripActionResp
          { currentTripNumber = nextTrip,
            hasUpcomingTrips = not (null (filter (> nextTrip) allTripNumbers))
          }
    FOTripAction.TripEnd -> do
      when (prevTrip == 0) $
        throwError $ InvalidRequest "No active trip to end"
      now <- getCurrentTime
      let epochNow = round (utcTimeToPOSIXSeconds now * 1000) :: Int64
      void $ NandiFlow.gimsTripAction baseUrl gtfsId GimsTripActionReq {action = GimsTripActionEnd, trip_number = Just prevTrip, timestamp = Just epochNow, conductor_token = req.conductorToken, driver_token = req.driverToken, vehicle_number = req.vehicleNumber}
      pure
        FRFSTicketService.FleetOperatorTripActionResp
          { currentTripNumber = prevTrip,
            hasUpcomingTrips = not (null (filter (> prevTrip) allTripNumbers))
          }
    FOTripAction.TripReset -> do
      void $ NandiFlow.gimsTripAction baseUrl gtfsId GimsTripActionReq {action = GimsTripActionReset, trip_number = Nothing, timestamp = Nothing, conductor_token = req.conductorToken, driver_token = req.driverToken, vehicle_number = req.vehicleNumber}
      void $ Hedis.del redisKey
      pure
        FRFSTicketService.FleetOperatorTripActionResp
          { currentTripNumber = 0,
            hasUpcomingTrips = not (null allTripNumbers)
          }
    FOTripAction.TripRollback -> do
      -- Undo the last forward step: revert the "frontier" trip (the active one, or the
      -- highest completed — which is always the Redis cursor `prevTrip`) back to UPCOMING,
      -- leaving NO trip active, and step the cursor back to the previous real trip so the
      -- next "Start Next" re-starts the rolled-back trip.
      when (prevTrip <= 0) $ throwError $ InvalidRequest "No trip to rollback"
      now <- getCurrentTime
      let epochNow = round (utcTimeToPOSIXSeconds now * 1000) :: Int64
      void $ NandiFlow.gimsTripAction baseUrl gtfsId GimsTripActionReq {action = GimsTripActionRollback, trip_number = Just prevTrip, timestamp = Just epochNow, conductor_token = req.conductorToken, driver_token = req.driverToken, vehicle_number = req.vehicleNumber}
      let newCursor = fromMaybe 0 (listToMaybe (reverse (filter (< prevTrip) allTripNumbers)))
      if newCursor <= 0 then void (Hedis.del redisKey) else Hedis.setExp redisKey newCursor 172800 -- 2 days TTL
      pure
        FRFSTicketService.FleetOperatorTripActionResp
          { currentTripNumber = 0, -- no active trip after a rollback
            hasUpcomingTrips = not (null (filter (> newCursor) allTripNumbers))
          }

handleBusTripEndedForTrip :: Text -> Environment.Flow ()
handleBusTripEndedForTrip tripId = do
  bookings <- QFRFSTicketBooking.findAllConfirmedByTripId tripId
  unless (null bookings) $ do
    legs <- QJourneyLeg.findAllByLegSearchIds (map (\b -> b.searchId.getId) bookings)
    let legMap = Map.fromList $ mapMaybe (\l -> (,l) <$> l.legSearchId) legs
    persons <- QP.findAllByIds (map (.riderId) bookings)
    let personMap = Map.fromList $ map (\p -> (p.id, p)) persons
    now <- getCurrentTime
    updated <- fmap catMaybes $
      forM bookings $ \booking ->
        case Map.lookup booking.searchId.getId legMap of
          Nothing -> pure Nothing
          Just leg -> do
            let hasTripStarted = maybe False (now >=) booking.startTime
            mbJourney <- if hasTripStarted then QJourney.findByPrimaryKey leg.journeyId else pure Nothing
            case mbJourney of
              Just journey
                | journey.status `elem` [DJourney.CONFIRMED, DJourney.INPROGRESS] -> do
                  tickets <- QFRFSTicket.findAllByTicketBookingId booking.id
                  journeyLegs <- QJourneyLeg.getJourneyLegs journey.id
                  let travelled = journey.status == DJourney.INPROGRESS || any (\t -> t.status == DFRFSTicket.USED) tickets
                      isLegFinished l = l.id == leg.id || all (\rd -> rd.trackingStatus == Just JMState.Finished) l.routeDetails
                      allLegsFinished = all isLegFinished (filter (\l -> l.isDeleted /= Just True) journeyLegs)
                  if travelled
                    then do
                      forM_ leg.routeDetails $ \rd -> QRouteDetails.updateTrackingStatusWithTime (Just JMState.Finished) rd.id now
                      when allLegsFinished $ do
                        QJourney.updateStatusAndEndTime DJourney.FEEDBACK_PENDING journey.id
                        whenJust (Map.lookup booking.riderId personMap) $ \person ->
                          fork "notifyBusTripEnded" $ Notifications.notifyBusTripEnded person (fromMaybe "" leg.finalBoardedBusNumber) (fromMaybe "" booking.routeName) tripId journey.id
                      pure $ Just journey.id
                    else pure Nothing
              _ -> pure Nothing
    logInfo $ "handleBusTripEndedForTrip tripId=" <> tripId <> " bookings=" <> show (length bookings) <> " journeysUpdated=" <> show (length updated)

-- | Notify every confirmed passenger of a trip that their bus has started.
-- Lives on the rider app because it needs rider `Person` device tokens (atlas_app);
-- the provider (BPP) tripAction triggers it over the internal API in `FRFSInternal`.
notifyBusTripStartedForTrip :: Text -> Environment.Flow ()
notifyBusTripStartedForTrip tripId = do
  -- Fetch all confirmed bookings for this trip
  bookings <- QFRFSTicketBooking.findAllConfirmedByTripId tripId
  unless (null bookings) $ do
    -- Batch-load up front instead of querying inside the loop: persons (already batched) and all journey
    -- legs in one indexed lookup (legId is a secondary key).
    let riderIds = map (.riderId) bookings
    persons <- QP.findAllByIds riderIds
    let personMap = Map.fromList $ map (\p -> (p.id, p)) persons
    legs <- QJourneyLeg.findAllByLegSearchIds (map (\b -> b.searchId.getId) bookings)
    let legMap = Map.fromList $ mapMaybe (\l -> (,l) <$> l.legSearchId) legs
    -- Process all passengers sequentially in this single thread
    forM_ bookings $ \booking -> do
      let mbJourneyLeg = Map.lookup booking.searchId.getId legMap
      -- journeyId comes straight off the batched leg (no extra query).
      let mbJourneyId = (.journeyId) <$> mbJourneyLeg
      case Map.lookup booking.riderId personMap of
        Nothing -> pure ()
        Just person -> do
          -- Only notify for shuttle/premium tiers configured per city (RiderConfig.busTrackingNotificationTiers).
          mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
          let allowedTiers = fromMaybe [] (mbRiderConfig >>= (.busTrackingNotificationTiers))
              isShuttle = maybe False (`elem` allowedTiers) booking.serviceTierType
          when isShuttle $ do
            -- Send trip start notification sequentially
            let routeName = fromMaybe "" booking.routeName
            let vehicleNo = fromMaybe "" (mbJourneyLeg >>= (.finalBoardedBusNumber))
            logInfo $ "Notifying passenger " <> person.id.getId <> " that bus trip has started on route " <> routeName <> "for journeyId" <> show mbJourneyId
            -- Sends push (primary) + opt-in WhatsApp (secondary), both handled inside notifyBusTripStarted.
            -- The WhatsApp `trip_tracking_enabled` template carries a static deep link, so no URL variable is passed.
            Notifications.notifyBusTripStarted person vehicleNo routeName tripId mbJourneyId

-- | Rounds to the nearest 10m under 1km (smooths gps jitter), else km to one decimal place.
formatApproachingDistance :: Double -> Text
formatApproachingDistance distanceMeters =
  let roundedMeters = round (distanceMeters / 10) * 10 :: Int
   in if roundedMeters >= 1000
        then
          let totalTenthsKm = round (fromIntegral roundedMeters / 100 :: Double) :: Int
              wholeKm = totalTenthsKm `div` 10
              tenths = totalTenthsKm `mod` 10
           in if tenths == 0
                then Data.Text.pack (show wholeKm) <> " km"
                else Data.Text.pack (show wholeKm) <> "." <> Data.Text.pack (show tenths) <> " km"
        else Data.Text.pack (show roundedMeters) <> " m"

-- | Shared prep for both stop-notification flows below: batched bookings/persons/legs, plus
-- route/vehicle info resolved once per event (same for every booking).
fetchStopBookingsForNotify ::
  Text ->
  Text ->
  Text ->
  Text ->
  Environment.Flow
    ( [DFRFSTicketBooking.FRFSTicketBooking],
      Map (Id DP.Person) DP.Person,
      Map Text DJL.JourneyLeg,
      Text,
      Maybe Text,
      Maybe DIBC.IntegratedBPPConfig
    )
fetchStopBookingsForNotify tripId stopCode routeId vehicleNumber = do
  bookings <- QFRFSTicketBooking.findAllConfirmedByTripId tripId
  let stopBookings = filter (\b -> b.fromStationCode == stopCode) bookings
  let riderIds = map (.riderId) stopBookings
  persons <- QP.findAllByIds riderIds
  let personMap = Map.fromList $ map (\p -> (p.id, p)) persons
  legs <- QJourneyLeg.findAllByLegSearchIds (map (\b -> b.searchId.getId) stopBookings)
  let legMap = Map.fromList $ mapMaybe (\l -> (,l) <$> l.legSearchId) legs
  (routeNumber, mbVehicleTagNumber, mbIntegratedBPPConfig) <- case stopBookings of
    (sampleBooking : _) -> do
      integratedBPPConfig <- SIBC.findIntegratedBPPConfigFromEntity sampleBooking
      mbRoute <- OTPRest.getRouteByRouteId integratedBPPConfig routeId
      mbVehicleMetadata <- JMU.getVehicleMetadataFromInMem [integratedBPPConfig] vehicleNumber
      pure (maybe "" (.shortName) mbRoute, mbVehicleMetadata >>= (\(_, metadata) -> metadata.busTagNumber), Just integratedBPPConfig)
    [] -> pure ("", Nothing, Nothing)
  pure (stopBookings, personMap, legMap, routeNumber, mbVehicleTagNumber, mbIntegratedBPPConfig)

approachingNotificationKey :: Text -> RiderPushKey
approachingNotificationKey "nearing" = RiderPush_Bus_ApproachingNearing
approachingNotificationKey _ = RiderPush_Bus_ApproachingRelaxed

-- | Distance-threshold ("relaxed"/"nearing") stop-approach notification.
notifyBusApproachingStopForTrip :: Text -> Text -> FRFSInternal.NotifyBusApproachingReq -> Environment.Flow ()
notifyBusApproachingStopForTrip tripId stopCode req = do
  (stopBookings, personMap, legMap, routeNumber, mbVehicleTagNumber, _) <- fetchStopBookingsForNotify tripId stopCode req.routeId req.vehicleNumber
  unless (null stopBookings) $ do
    let distanceDisplay = formatApproachingDistance req.distanceMeters
        notificationKey = approachingNotificationKey req.thresholdType
    forM_ stopBookings $ \booking -> do
      let mbJourneyLeg = Map.lookup booking.searchId.getId legMap
          mbJourneyId = (.journeyId) <$> mbJourneyLeg
      case Map.lookup booking.riderId personMap of
        Nothing -> pure ()
        Just person -> do
          -- Only notify for tiers whitelisted per city (RiderConfig.busApproachingNotificationTiers)
          mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
          let allowedTiers = fromMaybe [] (mbRiderConfig >>= (.busApproachingNotificationTiers))
              isAllowedTier = maybe False (`elem` allowedTiers) booking.serviceTierType
          when isAllowedTier $ do
            -- booking.routeName is stored as either "X To Y" or "X - Y" — normalize to the dash form.
            let routeName = Data.Text.replace " To " " - " (fromMaybe "" booking.routeName)
                vehicleNo = fromMaybe "" booking.vehicleNumber
                stopName = fromMaybe "-" booking.fromStationName
            logInfo $ "Notifying passenger " <> person.id.getId <> " that bus is " <> distanceDisplay <> " from stop " <> stopCode <> " on trip " <> tripId
            Notifications.notifyBusApproachingStop person vehicleNo routeName routeNumber mbVehicleTagNumber tripId stopCode stopName notificationKey distanceDisplay mbJourneyId (Just booking.id.getId)

-- | Watermark-based "crossed" notification — fired when the bus leaves the stop right before this
-- one. Kept separate from the distance-threshold flow above so a future lookahead change (e.g.
-- notifying N stops ahead instead of 1) only touches this function.
notifyBusPrevStopCrossedForTrip :: Text -> Text -> FRFSInternal.NotifyBusApproachingReq -> Environment.Flow ()
notifyBusPrevStopCrossedForTrip tripId stopCode req = do
  (stopBookings, personMap, legMap, routeNumber, mbVehicleTagNumber, mbIntegratedBPPConfig) <- fetchStopBookingsForNotify tripId stopCode req.routeId req.vehicleNumber
  unless (null stopBookings) $ do
    -- crossedStopId is the gtfs stop code of the stop just left; resolve its display name once.
    mbPrevStopName <- case (mbIntegratedBPPConfig, req.crossedStopId) of
      (Just integratedBPPConfig, Just crossedStopId) ->
        fmap (.name) <$> OTPRest.getStationByGtfsIdAndStopCode crossedStopId integratedBPPConfig
      _ -> pure Nothing
    let prevStopName = fromMaybe "-" mbPrevStopName
    forM_ stopBookings $ \booking -> do
      let mbJourneyLeg = Map.lookup booking.searchId.getId legMap
          mbJourneyId = (.journeyId) <$> mbJourneyLeg
      case Map.lookup booking.riderId personMap of
        Nothing -> pure ()
        Just person -> do
          -- Only notify for tiers whitelisted per city (RiderConfig.busApproachingNotificationTiers)
          mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
          let allowedTiers = fromMaybe [] (mbRiderConfig >>= (.busApproachingNotificationTiers))
              isAllowedTier = maybe False (`elem` allowedTiers) booking.serviceTierType
          when isAllowedTier $ do
            -- booking.routeName is stored as either "X To Y" or "X - Y" — normalize to the dash form.
            let routeName = Data.Text.replace " To " " - " (fromMaybe "" booking.routeName)
                vehicleNo = fromMaybe "" booking.vehicleNumber
                stopName = fromMaybe "-" booking.fromStationName
            logInfo $ "Notifying passenger " <> person.id.getId <> " that bus crossed prev stop " <> prevStopName <> " heading to stop " <> stopCode <> " on trip " <> tripId
            Notifications.notifyBusPrevStopCrossed person vehicleNo routeName routeNumber mbVehicleTagNumber tripId stopCode prevStopName stopName mbJourneyId (Just booking.id.getId)

postFrfsFleetOperatorCurrentOperation ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  FRFSTicketService.FleetOperatorCurrentOperationReq ->
  Environment.Flow FRFSTicketService.FleetOperatorCurrentOperationResp
postFrfsFleetOperatorCurrentOperation (mbPersonId, merchantId) req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Invalid person id")
  personCityInfo <- CQP.findCityInfoById personId >>= fromMaybeM (PersonCityInformationNotFound personId.getId)
  postFrfsFleetOperatorCurrentOperation' (merchantId, personCityInfo.merchantOperatingCityId) req

-- | City-anchored variant for the dashboard, which has no logged-in customer to derive the operating city from.
postFrfsFleetOperatorCurrentOperation' ::
  ( Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id DMOC.MerchantOperatingCity
  ) ->
  FRFSTicketService.FleetOperatorCurrentOperationReq ->
  Environment.Flow FRFSTicketService.FleetOperatorCurrentOperationResp
postFrfsFleetOperatorCurrentOperation' (merchantId, merchantOperatingCityId) req = do
  baseUrl <- MM.getOTPRestServiceReq merchantId merchantOperatingCityId
  bppConfig <- fromMaybeM (InvalidRequest "Integrated BPP config not found") . listToMaybe =<< SIBC.findAllIntegratedBPPConfig merchantOperatingCityId Enums.BUS DIBC.MULTIMODAL
  let gtfsId = bppConfig.feedKey
      anchor =
        GimsOperationAnchor
          { conductor_token = req.conductorToken,
            driver_token = req.driverToken,
            vehicle_number = req.vehicleNumber
          }
  gimsOps <- NandiFlow.gimsCurrentOperation baseUrl gtfsId anchor
  let redisKey = gimsOps.waybill_no <> ":tripnumber"
  mbPrevTrip <- Hedis.get redisKey
  logInfo $ "Current operation for waybill " <> gimsOps.waybill_no <> " is trip number " <> show mbPrevTrip
  let prevTrip = fromMaybe 0 (mbPrevTrip :: Maybe Int)
  resp <- NandiFlow.gimsCurrentTripDetails baseUrl gtfsId GimsCurrentTripDetailsReq {previous_trip_number = prevTrip, conductor_token = req.conductorToken, driver_token = req.driverToken, vehicle_number = req.vehicleNumber}

  let toTripInfo (t :: GimsTripInfo) =
        FRFSTicketService.OperatorTripInfo
          { tripNumber = t.trip_number,
            routeId = t.route_id,
            routeNumber = t.route_number,
            routeName = fromMaybe t.route_number t.route_name,
            isActiveTrip = t.is_active_trip,
            dutyDate = t.duty_date,
            startTime = t.start_time,
            endTime = t.end_time
          }
  pure
    FRFSTicketService.FleetOperatorCurrentOperationResp
      { waybillNo = resp.waybill_no,
        vehicleNumber = resp.vehicle_number,
        conductorToken = resp.conductor_token,
        driverToken = resp.driver_token,
        history = map toTripInfo resp.history,
        current = fmap toTripInfo resp.current,
        upcoming = map toTripInfo resp.upcoming
      }

postFrfsPassInstantBook ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  API.Types.UI.FRFSTicketService.FRFSPassInstantBookReq ->
  Environment.Flow API.Types.UI.FRFSTicketService.FRFSPassInstantBookResp
postFrfsPassInstantBook (mbPersonId, merchantId) mbForceBook req = do
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  payment <- QPurchasedPassPayment.findByPrimaryKey req.purchasedPassPaymentId >>= fromMaybeM (InvalidRequest $ "Purchased pass not found: " <> req.purchasedPassPaymentId.getId)
  unless (payment.personId == personId && payment.merchantId == merchantId) $ throwError AccessDenied
  unless (payment.status `elem` [DPurchasedPass.Active, DPurchasedPass.PreBooked]) $
    throwError (InvalidRequest "This pass is not active")
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = payment.merchantOperatingCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  istTime <- getLocalCurrentTime timeDiffFromUtc
  -- PreBooked covers both "active, just not flipped by the status job yet" and "starts in the future" -- only the latter should block booking.
  when (payment.startDate > Time.utctDay istTime) $
    throwError (PassActivationNotReady payment.id.getId $ "Pass will be active from " <> show payment.startDate)
  passId <- payment.passId & fromMaybeM (InvalidRequest "This purchase is not linked to a pass")
  passRow <- CQPass.findById passId >>= fromMaybeM (InvalidRequest $ "Pass not found: " <> passId.getId)
  let quantity = sum (map snd categoryQuantities)
  when (quantity <= 0 || any ((< 0) . snd) categoryQuantities) $ throwError (InvalidRequest "quantity must be positive")
  unless (length (nub (map fst categoryQuantities)) == length categoryQuantities) $
    throwError (InvalidRequest "Each ticket category can be given only once")
  mbPassBenefit <- FRFSPassOverride.benefitForPayment payment passRow
  whenJust mbPassBenefit $ \benefit ->
    unless (FRFSPassOverride.withinQuantityCap quantity benefit.maxTicketQuantityPerOverride) $
      throwError (InvalidRequest $ "This pass covers at most " <> show (fromMaybe 1 benefit.maxTicketQuantityPerOverride) <> " ticket(s) per booking")
  merchantOperatingCity <- CQMOC.findById payment.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityDoesNotExist payment.merchantOperatingCityId.getId)
  let platformType = fromMaybe DIBC.MULTIMODAL req.platformType
  -- A One Pass purse spans modes, so the mode comes from the request; a single-mode pass keeps its own.
  mbPointsConfig <- FRFSPassOverride.pointsConfigForPayment payment
  let coveredVehicleTypes = maybe [passRow.vehicleType] (.applicableVehicleTypes) mbPointsConfig
      vehicleType = fromMaybe passRow.vehicleType req.vehicleType
  unless (vehicleType `elem` coveredVehicleTypes) $
    throwError (InvalidRequest $ "This pass cannot be used on " <> show vehicleType)
  -- A pass that is not a purse books adult tickets only, as it did before categories were accepted.
  let coveredCategories = maybe [ADULT] DPassOverrideConfig.pointsTicketCategories mbPointsConfig
  whenJust (find (\(category, selected) -> selected > 0 && category `notElem` coveredCategories) categoryQuantities) $ \(category, _) ->
    throwError (InvalidRequest $ "This pass cannot be used for " <> show category <> " tickets")
  integratedBPPConfig <- SIBC.findIntegratedBPPConfig Nothing merchantOperatingCity.id (frfsVehicleCategoryToBecknVehicleCategory vehicleType) platformType
  when (FRFSPassOverride.isOndcConfig integratedBPPConfig) $
    throwError (InvalidRequest "Instant booking on a pass is not available for this operator")
  let recentWindow = max 1 (fromMaybe 300 integratedBPPConfig.passTicketOverlapWarningTime)
  resp <-
    existingBookingResp recentWindow False >>= \case
      Just res -> pure res
      Nothing ->
        Hedis.whenWithLockRedisAndReturnValue (PassInstantBook.lockKey req.purchasedPassPaymentId) 600 (existingBookingResp recentWindow True >>= maybe (instantBook personId merchantOperatingCity.city passRow vehicleType quantity integratedBPPConfig recentWindow payment) pure) >>= \case
          Left _ -> pure $ instantBookResp Nothing [] False True
          Right res -> pure res
  when resp.isRecentBooking $ throwError (PassRecentTicketExists recentWindow)
  pure resp
  where
    instantBookResp booking recentBookingIds isRecentBooking inProgress =
      FRFSTicketService.FRFSPassInstantBookResp {booking, recentBookingIds, isRecentBooking, inProgress, routeCode = Nothing, applicableRouteCodes = Nothing}

    -- 'quantity' alone books that many adult tickets, which is all a client without 'categories' sends.
    categoryQuantities :: [(FRFSQuoteCategoryType, Int)]
    categoryQuantities = maybe [(ADULT, fromMaybe 1 req.quantity)] (map (\selection -> (selection.category, selection.quantity))) req.categories

    selectedQuantityOf :: FRFSQuoteCategoryType -> Int
    selectedQuantityOf category = sum [selected | (selectedCategory, selected) <- categoryQuantities, selectedCategory == category]

    inProgressKey = PassInstantBook.inProgressKey req.purchasedPassPaymentId

    bookingsKey = PassInstantBook.bookingsKey req.purchasedPassPaymentId

    setInProgress mbSearchId attemptStartedAt =
      Hedis.setExp inProgressKey PassInstantBook.InProgress {PassInstantBook.searchId = mbSearchId, PassInstantBook.startedAt = attemptStartedAt} 600

    recordBooking recentWindow bookingId bookingStatus bookingSearchId bookingCreatedAt fromStopCode toStopCode =
      Hedis.hSetExp bookingsKey bookingId.getId PassInstantBook.RecentBooking {PassInstantBook.status = bookingStatus, PassInstantBook.searchId = bookingSearchId, PassInstantBook.createdAt = bookingCreatedAt, PassInstantBook.fromStopCode = Just fromStopCode, PassInstantBook.toStopCode = Just toStopCode} recentWindow

    isIssued booking = booking.status `elem` [DFRFSTicketBooking.CONFIRMING, DFRFSTicketBooking.CONFIRMED]

    liveRecentBookingIds recentWindow = do
      now <- getCurrentTime
      entries <- Hedis.hGetAll bookingsKey :: Environment.Flow [(Text, PassInstantBook.RecentBooking)]
      let (fresh, stale) = partition (\(_, entry) -> Time.diffUTCTime now entry.createdAt <= fromIntegral recentWindow) entries
      Hedis.hDel bookingsKey (map fst stale)
      -- Only bookings for THIS leg warn. A One Pass journey books several legs in a row on one pass,
      -- and a round-trip route pass books the reverse pair, so a pass-wide warning would refuse both.
      let sameLeg = filter (PassInstantBook.isSameLeg req.sourceStopCode req.destinationStopCode . snd) fresh
      liveBookings <- mapMaybeM (\(bookingId, _) -> mfilter (isLiveBooking now) <$> QFRFSTicketBooking.findById (Kernel.Types.Id.Id bookingId)) sameLeg
      pure . map (.id) $ sortOn (Down . (.createdAt)) liveBookings

    existingBookingResp recentWindow insideLock = do
      mbInProgress <- Hedis.safeGet inProgressKey :: Environment.Flow (Maybe PassInstantBook.InProgress)
      whenJust ((.searchId) =<< mbInProgress) $ \attemptSearchId -> do
        now <- getCurrentTime
        mbIssued <- mfilter (\booking -> isLiveBooking now booking && isIssued booking) <$> QFRFSTicketBooking.findBySearchId attemptSearchId
        whenJust mbIssued $ \booking -> recordBooking recentWindow booking.id booking.status booking.searchId booking.createdAt booking.fromStationCode booking.toStationCode
      recentBookingIds <- liveRecentBookingIds recentWindow
      case recentBookingIds of
        (_ : _)
          | mbForceBook /= Just True ->
            pure . Just $ instantBookResp Nothing recentBookingIds True False
        _
          | isJust mbInProgress && not insideLock -> pure . Just $ instantBookResp Nothing recentBookingIds False True
          | otherwise -> pure Nothing

    instantBook personId city passRow vehicleType quantity integratedBPPConfig recentWindow payment = do
      attemptStartedAt <- getCurrentTime
      setInProgress Nothing attemptStartedAt
      result <- withTryCatch "postFrfsPassInstantBook:bookNew" (bookNew personId city passRow vehicleType quantity integratedBPPConfig recentWindow attemptStartedAt payment)
      void $ Hedis.del inProgressKey
      case result of
        Left err -> throwM err
        Right (bookingStatus, mbRouteCode, applicableRouteCodes) ->
          pure
            FRFSTicketService.FRFSPassInstantBookResp
              { booking = Just bookingStatus,
                recentBookingIds = [],
                isRecentBooking = False,
                inProgress = False,
                routeCode = mbRouteCode,
                applicableRouteCodes = applicableRouteCodes
              }

    isLiveBooking now booking =
      booking.status
        `notElem` [ DFRFSTicketBooking.FAILED,
                    DFRFSTicketBooking.CANCELLED,
                    DFRFSTicketBooking.COUNTER_CANCELLED,
                    DFRFSTicketBooking.CANCEL_INITIATED,
                    DFRFSTicketBooking.RESCHEDULED
                  ]
        && not (booking.status == DFRFSTicketBooking.CONFIRMING && addUTCTime 5 booking.validTill < now)

    bookNew personId city passRow vehicleType quantity integratedBPPConfig recentWindow attemptStartedAt payment = do
      mbVehicle <- forM req.vehicleNumber $ \vehicleNumber -> do
        mbLive <-
          if mbForceBook == Just True
            then pure Nothing
            else OTPRest.getVehicleServiceType integratedBPPConfig vehicleNumber Nothing
        case mbLive of
          Just live -> pure (vehicleNumber, live.service_type, live.route_id)
          Nothing -> do
            (_, metadata) <- JMU.getVehicleMetadataFromInMem [integratedBPPConfig] vehicleNumber >>= fromMaybeM (PassInvalidVehicleNumber vehicleNumber)
            pure (vehicleNumber, metadata.serviceType, Nothing)
      let mbServiceTier = req.serviceTier <|> ((\(_, vehicleServiceTier, _) -> vehicleServiceTier) <$> mbVehicle)
      whenJust mbServiceTier $ \serviceTier ->
        unless (null passRow.applicableVehicleServiceTiers || serviceTier `elem` passRow.applicableVehicleServiceTiers) $
          throwError (PassUnserviceableOnServiceTier (show serviceTier))
      let mbLiveRouteCode = mbVehicle >>= (\(_, _, liveRouteCode) -> liveRouteCode)
      whenJust mbVehicle $ \(vehicleNumber, _, _) ->
        whenJust mbLiveRouteCode $ \liveRouteCode -> do
          onOppositeRoute <- vehicleOnOppositeRoute integratedBPPConfig liveRouteCode
          when onOppositeRoute $ throwError (PassRequestedVehicleOnOppositeRoute vehicleNumber)
      (mbRouteCode, mbApplicableRouteCodes) <- case req.routeCode of
        Just routeCode -> pure (Just routeCode, Nothing)
        Nothing
          | vehicleType == Spec.BUS -> do
            routeCodes <- FRFSUtils.stopPairRouteCodes integratedBPPConfig vehicleType mbServiceTier integratedBPPConfig.merchantOperatingCityId req.sourceStopCode req.destinationStopCode
            routeCode <- case mbLiveRouteCode of
              Just liveRouteCode | liveRouteCode `elem` routeCodes -> pure liveRouteCode
              _ -> case listToMaybe routeCodes of
                Just code -> pure code
                Nothing -> do
                  sourceStopName <- stopNameForError integratedBPPConfig req.sourceStopCode
                  destinationStopName <- stopNameForError integratedBPPConfig req.destinationStopCode
                  throwError (PassUnserviceableBetweenRequestedStops sourceStopName destinationStopName)
            pure (Just routeCode, Just routeCodes)
          | otherwise -> pure (Nothing, Nothing)
      let searchReq =
            FRFSSearchAPIReq
              { fromStationCode = req.sourceStopCode,
                toStationCode = req.destinationStopCode,
                routeCode = mbRouteCode,
                serviceTier = mbServiceTier,
                -- The search prices its pass options on adult tickets; confirm re-prices the real selection.
                quantity = if selectedQuantityOf ADULT > 0 then selectedQuantityOf ADULT else quantity,
                platformType = Just integratedBPPConfig.platformType,
                searchAsParentStops = Nothing,
                recentLocationId = Nothing,
                busLocationData = Nothing,
                vehicleNumber = req.vehicleNumber,
                tripTime = Nothing,
                imeiNumber = Nothing
              }
      searchRes <- postFrfsSearch (Just personId, merchantId) (Just city) (Just True) (Just True) (Just integratedBPPConfig.id) (pure <$> mbServiceTier) vehicleType searchReq
      setInProgress (Just searchRes.searchId) attemptStartedAt
      quoteRes <- pickPassCoveredQuote payment mbServiceTier mbRouteCode searchRes.quotes
      quote <- QFRFSQuote.findById quoteRes.quoteId >>= fromMaybeM (InvalidRequest $ "Invalid quote id: " <> quoteRes.quoteId.getId)
      quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId quote.id
      whenJust (find (\(category, selected) -> selected > 0 && category `notElem` map (.category) quoteCategories) categoryQuantities) $ \(category, _) ->
        throwError (InvalidRequest $ "No " <> show category <> " fare is available for this trip")
      let selections =
            [ FRFSTicketService.FRFSCategorySelectionReq
                { quoteCategoryId = quoteCategory.id,
                  quantity = selectedQuantityOf quoteCategory.category,
                  seatIds = if quoteCategory.category == ADULT then req.seatIds else Nothing
                }
              | quoteCategory <- quoteCategories
            ]
      eConfirmRes <- withTryCatch "postFrfsPassInstantBook:confirm" (postFrfsQuoteV2ConfirmUtil (Just personId, merchantId) quote selections req.crisSdkResponse (Just True) Nothing Nothing integratedBPPConfig req.tripId Nothing req.vehicleNumber Nothing (Just req.purchasedPassPaymentId) True)
      confirmRes <- case eConfirmRes of
        Right res -> pure res
        Left err -> do
          mbBooking <- QFRFSTicketBooking.findBySearchId searchRes.searchId
          whenJust (mfilter isIssued mbBooking) $ \booking ->
            recordBooking recentWindow booking.id booking.status booking.searchId booking.createdAt req.sourceStopCode req.destinationStopCode
          throwM err
      recordBooking recentWindow confirmRes.bookingId confirmRes.status searchRes.searchId confirmRes.createdAt req.sourceStopCode req.destinationStopCode
      bookingStatus <- getFrfsBookingStatus (Just personId, merchantId) confirmRes.bookingId
      pure (bookingStatus, mbRouteCode, mbApplicableRouteCodes)

    vehicleOnOppositeRoute integratedBPPConfig liveRouteCode =
      withTryCatch "postFrfsPassInstantBook:vehicleOnOppositeRoute" (oppositeRouteCheck integratedBPPConfig liveRouteCode) <&> \case
        Right onOppositeRoute -> onOppositeRoute
        Left _ -> False

    oppositeRouteCheck integratedBPPConfig liveRouteCode = do
      routeStops <- OTPRest.getRouteStopMappingByRouteCode liveRouteCode integratedBPPConfig
      sourceCodes <- OTPRest.getEquivalentStopCodes req.sourceStopCode integratedBPPConfig
      destinationCodes <- OTPRest.getEquivalentStopCodes req.destinationStopCode integratedBPPConfig
      let sequencesOf codes = [stop.sequenceNum | stop <- routeStops, stop.stopCode `elem` codes]
      pure $ case (sequencesOf sourceCodes, sequencesOf destinationCodes) of
        (sourceSequences@(_ : _), destinationSequences@(_ : _)) -> all (\destinationSequence -> all (destinationSequence <) sourceSequences) destinationSequences
        _ -> False

    pickPassCoveredQuote payment mbServiceTier mbRouteCode quotes = do
      let passOptions quote = filter (\option -> option.purchasedPassPaymentId == req.purchasedPassPaymentId) quote.applicablePasses
          fullyCovers quote = any (\option -> option.overriddenTotalPrice.amount <= 0) (passOptions quote)
          tierMatches quote = maybe True (\tier -> quote.serviceTierType == Just tier) mbServiceTier
          routeMatches quote = maybe True (\routeCode -> quote.routeCode == Just routeCode) mbRouteCode
          candidates = filter (\quote -> tierMatches quote && routeMatches quote) quotes
          covered = filter fullyCovers candidates
          -- A quote with no ADULT fare (e.g. a child/student-only route) still has a price worth comparing to the cap.
          representativeFare quote = (find ((== ADULT) . (.categoryName)) quote.categories <|> listToMaybe quote.categories) <&> (.categoryPrice.amount)
          exceedsCap cap = any (maybe False (> cap) . representativeFare) candidates
      case covered of
        (quote : _) -> pure quote
        []
          | null candidates -> throwError (InvalidRequest "No fare found for this trip")
          | any (not . null . passOptions) candidates -> throwError (InvalidRequest "This pass covers this trip only partially, book it with payment instead")
          | payment.availableTripCount == Just 0 ->
            throwError (InvalidRequest "You've used all the tickets on this pass")
          | Just cap <- payment.maximumOverrideableFarePerTicket,
            exceedsCap cap ->
            throwError (InvalidRequest $ "This trip costs more than your pass covers (up to " <> formatCap cap <> " per ticket)")
          | otherwise -> throwError (InvalidRequest "This pass cannot be used for this trip")

    formatCap cap = "₹" <> show (fromIntegral (round (realToFrac cap * 100 :: Double) :: Int) / 100 :: Double)
