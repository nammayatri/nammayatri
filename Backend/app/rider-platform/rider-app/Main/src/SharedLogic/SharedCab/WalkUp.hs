module SharedLogic.SharedCab.WalkUp
  ( withoutCabRows,
    cabRouteServiceTier,
    declaresSharedCab,
    isSharedCabTier,
    cabRouteStations,
    cabRouteView,
    findSharedCabConfig,
    enabledCabConfig,
    routeServiceability,
  )
where

import qualified API.Types.UI.FRFSTicketService as ApiFRFS
import qualified API.Types.UI.MultimodalConfirm as ApiTypes
import qualified BecknV2.FRFS.Enums as Spec
import qualified BecknV2.OnDemand.Enums as Enums
import Control.Applicative ((<|>))
import Data.List (nub, sortOn)
import qualified Data.Text as T
import Domain.Action.UI.Person as Fields
import Domain.Action.UI.SharedCabInternal (sharedCabEnabled)
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Person as DP
import Domain.Types.Route as Fields
import Domain.Types.RouteStopMapping as Fields
import qualified Environment
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.JourneyModule.Utils as JLU
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.SharedCab.Config as Config
import qualified SharedLogic.SharedCab.Demand as Demand
import SharedLogic.SharedCab.Interest (bestEffort)
import SharedLogic.SharedCab.LegState (isSharedCabAgency)
import qualified SharedLogic.SharedCab.Lts as Lts
import qualified SharedLogic.SharedCab.Schedule as Schedule
import qualified Storage.CachedQueries.Merchant.MultiModalBus as CQMMB
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.Queries.Person as QP
import Tools.Error

-- | The tier a route of this feed advertises in the public-transport data: a shared-cab route says SHARED_CAB, but only to a client
-- that declared the tier (`newServiceTiers`), so every other client gets exactly the data it got before.
cabRouteServiceTier :: Bool -> Maybe [Spec.ServiceTierType] -> Maybe Spec.ServiceTierType
cabRouteServiceTier isCabFeed declared = Spec.SHARED_CAB <$ guard (isCabFeed && declaresSharedCab declared)

-- | The client asked for the shared-cab tier: the app's shared-cab entry does, no bus client does.
declaresSharedCab :: Maybe [Spec.ServiceTierType] -> Bool
declaresSharedCab = maybe False (Spec.SHARED_CAB `elem`)

-- | Route serviceability and a stop's passing routes take the cab path only when the request names the SHARED_CAB tier.
isSharedCabTier :: Maybe Spec.ServiceTierType -> Bool
isSharedCabTier = (== Just Spec.SHARED_CAB)

-- | The bus fleet's configs of a city: the shared-cab feed shares the BUS category but is never a bus.
withoutCabRows :: (a -> Text) -> [a] -> [a]
withoutCabRows agencyKeyOf = filter (not . isSharedCabAgency . agencyKeyOf)

-- | A shared-cab route has no scheduled trip (frequency feed), so stops and shape come from the route's stop mapping, in stop order.
cabRouteStations :: Id DIBC.IntegratedBPPConfig -> Text -> Maybe Text -> Text -> [(Text, Text, Int, LatLong)] -> [ApiFRFS.FRFSStationAPI]
cabRouteStations integratedBppConfigId routeCode color longName stops =
  [ ApiFRFS.FRFSStationAPI
      { address = Nothing,
        code,
        color,
        distance = Nothing,
        integratedBppConfigId,
        lat = Just point.lat,
        lon = Just point.lon,
        name = Just name,
        parentStopCode = Nothing,
        routeCodes = Just [routeCode],
        routeDetails = Just longName,
        sequenceNum = Just sequenceNum,
        stationType = Nothing,
        timeTakenToTravelUpcomingStop = Nothing,
        towards = Nothing,
        unserviceable = Nothing,
        offRouteLine = Nothing
      }
    | (code, name, sequenceNum, point) <- sortOn (\(_, _, sequenceNum, _) -> sequenceNum) stops
  ]

-- | A cab route's stops and map shape: the route's own polyline when it has one, else a line through its stops.
cabRouteView :: Id DIBC.IntegratedBPPConfig -> Text -> Maybe Text -> Text -> [(Text, Text, Int, LatLong)] -> Maybe [LatLong] -> ([ApiFRFS.FRFSStationAPI], Maybe [LatLong])
cabRouteView integratedBppConfigId routeCode color longName stops polyline =
  ( cabRouteStations integratedBppConfigId routeCode color longName stops,
    polyline <|> if null stops then Nothing else Just [point | (_, _, _, point) <- sortOn (\(_, _, sequenceNum, _) -> sequenceNum) stops]
  )

-- | The city's shared-cab feed sits on its own config, told apart by its SHARED_CAB agency.
findSharedCabConfig :: Maybe (Id DP.Person) -> Environment.Flow (Maybe DIBC.IntegratedBPPConfig)
findSharedCabConfig mbPersonId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  city <- QP.findCityInfoById personId >>= fromMaybeM (PersonNotFound personId.getId)
  cabConfig <-
    IM.withInMemCache ["SharedCabConfig", city.merchantOperatingCityId.getId] 300 $
      find (isSharedCabAgency . (.agencyKey)) <$> SIBC.findAllIntegratedBPPConfig city.merchantOperatingCityId Enums.BUS DIBC.APPLICATION
  -- a suspended city lists no routes and resolves no codes
  enabledCabConfig (sharedCabEnabled city.merchantOperatingCityId) cabConfig

-- | The cab config while the city is on; a city without one (every bus-only city) never reads the switch.
enabledCabConfig :: Monad m => m Bool -> Maybe a -> m (Maybe a)
enabledCabConfig isEnabled = maybe (pure Nothing) (\cabConfig -> (cabConfig <$) . guard <$> isEnabled)

routeServiceability :: Maybe (Id DP.Person) -> ApiTypes.RouteServiceabilityReq -> Environment.Flow ApiTypes.RouteServiceabilityResp
routeServiceability mbPersonId req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  cabIbc <- findSharedCabConfig mbPersonId >>= fromMaybeM (InvalidRequest "Shared cab is not available in your city")
  legReqs <- case req.routeCodes of
    Just legReqs@(_ : _) -> pure legReqs
    _ -> do
      routes <- case (req.sourceStopCode, req.destinationStopCode) of
        (Just src, Just dest) -> JLU.getRouteCodesFromTo src dest cabIbc
        (Just src, Nothing) -> nub . map (.routeCode) <$> OTPRest.getRouteStopMappingByStopCode src cabIbc
        _ -> pure []
      pure $ case (req.sourceStopCode, routes) of
        (Just _, _ : _) -> [ApiTypes.RouteCodesWithLeg {legOrder = 0, routeCodes = routes}]
        _ -> []
  sharedCabRouteServiceability person cabIbc req legReqs

sharedCabRouteServiceability ::
  DP.Person ->
  DIBC.IntegratedBPPConfig ->
  ApiTypes.RouteServiceabilityReq ->
  [ApiTypes.RouteCodesWithLeg] ->
  Environment.Flow ApiTypes.RouteServiceabilityResp
sharedCabRouteServiceability person cabIbc req legReqs = do
  now <- getCurrentTime
  cfg <- Config.getTunables person.merchantOperatingCityId
  whenJust req.sourceStopCode $ \stopCode ->
    void $
      bestEffort (logError . ("shared-cab search not recorded: " <>)) $ do
        stopPoint <- fmap (.stopPoint) . listToMaybe <$> OTPRest.getRouteStopMappingByStopCode stopCode cabIbc
        Demand.recordSearch cabIbc.merchantOperatingCityId.getId person.id.getId stopCode stopPoint
        firstHit <- Demand.recordWaitHit cfg cabIbc.merchantOperatingCityId.getId stopCode (concatMap (.routeCodes) legReqs) person.id.getId
        when firstHit (Schedule.ensureDemandNudgeJob person.merchantId cabIbc.merchantOperatingCityId cfg.nudgeIntervalSec)
  legs <- forM legReqs $ \legReq -> do
    routes <- forM (nub legReq.routeCodes) $ \code -> do
      mbRoute <- OTPRest.getRouteByRouteId cabIbc code
      tracked <- either (const []) identity <$> withTryCatch "sharedCab:serviceability:tracked" (Lts.readRoutePositions cabIbc.id code)
      let live = [undeclaredVehicle now (isJust req.vehicleNumber) cab | cab <- tracked, Lts.isFreshPosition now cfg.ltsMaxAgeSec cab, maybe True (== cab.vehicleNumber) req.vehicleNumber]
          boardEta v = (.arrivalTimeUnix) <$> (find (\e -> Just e.stopCode == req.sourceStopCode) =<< v.eta)
      pure
        ApiTypes.RouteWithLiveVehicle
          { routeCode = code,
            routeShortName = maybe code (.shortName) mbRoute,
            overrideSourceStopCode = Nothing,
            overrideDestinationStopCode = Nothing,
            liveVehicles = sortOn (\v -> (isNothing (boardEta v), boardEta v)) live,
            routeTag = Nothing,
            schedules = []
          }
    pure ApiTypes.LegRouteWithLiveVehicle {legOrder = legReq.legOrder, routeWithLiveVehicles = routes}
  pure ApiTypes.RouteServiceabilityResp {legs, effectiveStops = Nothing, alternateRouteCodes = Nothing, pickEnabled = Just False}

-- | A cab gps-processor has on the route with no driver session behind it (the route was matched from its movement): shown where it
-- is and when it reaches the stops ahead, with no trip to pick and no seat count.
undeclaredVehicle :: UTCTime -> Bool -> Lts.CabTrack -> ApiTypes.LiveVehicleInfo
undeclaredVehicle now namedByPlate cab =
  ApiTypes.LiveVehicleInfo
    { number = if namedByPlate then cab.vehicleNumber else T.takeEnd 4 cab.vehicleNumber,
      vehicleTagNumber = Nothing,
      currentTripId = Nothing,
      serviceTierType = Spec.SHARED_CAB,
      vehicleVariant = Nothing,
      serviceTierName = Nothing,
      locationUTCTimestamp = cab.pingAt,
      eta = Just (map (Lts.stopEta now) cab.etas),
      position = cab.position,
      serviceSubTypes = Nothing,
      seatSelectionType = Nothing,
      isUpcomingTrip = Nothing,
      previousRouteId = Nothing,
      bearing = Nothing,
      availableSeats = Nothing,
      occupiedSeats = Nothing
    }
