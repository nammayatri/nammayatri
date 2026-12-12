module SharedLogic.StudentPass
  ( RouteDetail (..),
    RoutePair (..),
    processRouteDetails,
    verifyStudentPass,
  )
where

import qualified BecknV2.OnDemand.Enums as Enums
import qualified Data.List as L
import qualified Data.Text as T
import qualified Data.Time
import Domain.Types.FRFSRouteDetails (gtfsIdtoDomainCode)
import qualified Domain.Types.FRFSRouteFareProduct as Fields
import qualified Domain.Types.FRFSRouteStopStageFare as Fields
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PassVerifyTransaction as DPassVerifyTransaction
import qualified Domain.Types.RiderConfig as DRiderConfig
import qualified Domain.Types.RouteStopMapping as Fields
import qualified Domain.Types.Station as Fields
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Maps.Google.MapsClient.Types as GT
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.MultiModal.Interface as KMultiModal
import Kernel.External.MultiModal.Interface.Types (GeneralVehicleType (..), GetTransitRoutesReq (..), MultiModalLeg, SortingType (..))
import qualified Kernel.External.MultiModal.OpenTripPlanner.Types as OTPTypes
import qualified Kernel.Prelude
import Kernel.Types.Common (Meters (..), highPrecMetersToMeters)
import qualified Kernel.Types.Id as Id
import qualified Kernel.Types.TimeBound as DTB
import Kernel.Types.TryException (withTryCatch)
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common (fromMaybeM, getCurrentTime, logInfo)
import qualified Kernel.Utils.Common as Utils
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.FRFSRouteFareProduct as QFRFSRouteFareProduct
import qualified Storage.Queries.FRFSRouteStopStageFare as QFRFSRouteStopStageFare
import Tools.Error
import qualified Tools.MultiModal as TMultiModal

data RouteDetail = RouteDetail
  { srcStopId :: Kernel.Prelude.Text,
    srcStopName :: Kernel.Prelude.Text,
    destStopId :: Kernel.Prelude.Text,
    destStopName :: Kernel.Prelude.Text
  }
  deriving (Show, Eq, Generic)

data RoutePair = RoutePair
  { srcStopName :: Kernel.Prelude.Text,
    srcStopId :: Kernel.Prelude.Text,
    destStopName :: Kernel.Prelude.Text,
    destStopId :: Kernel.Prelude.Text,
    srcLatLong :: LatLong,
    destLatLong :: LatLong
  }
  deriving (Show, Eq, Generic)

processRouteDetails ::
  Id.Id DMOC.MerchantOperatingCity ->
  [RouteDetail] ->
  Environment.Flow (Kernel.Prelude.Maybe [Kernel.Prelude.Text], [RoutePair], Kernel.Prelude.Maybe Int)
processRouteDetails _ [] = pure (Nothing, [], Nothing)
processRouteDetails moid routeDetails = do
  let dedupedRouteDetails = L.nubBy (\a b -> a.srcStopId == b.srcStopId && a.destStopId == b.destStopId) routeDetails
  integratedBPPConfigs <- SIBC.findAllIntegratedBPPConfig moid Enums.BUS DIBC.MULTIMODAL
  case Kernel.Prelude.listToMaybe integratedBPPConfigs of
    Nothing -> pure (Nothing, [], Nothing)
    Just integratedBPPConfig -> do
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = moid.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist moid.getId)
      (allRouteIds, allRoutePairs, totalStages) <- foldM (processOneRouteDetail riderConfig integratedBPPConfig) ([], [], 0) dedupedRouteDetails
      pure (Just (L.nub allRouteIds), allRoutePairs, Just totalStages)

processOneRouteDetail ::
  DRiderConfig.RiderConfig ->
  DIBC.IntegratedBPPConfig ->
  ([Kernel.Prelude.Text], [RoutePair], Int) ->
  RouteDetail ->
  Environment.Flow ([Kernel.Prelude.Text], [RoutePair], Int)
processOneRouteDetail riderConfig integratedBPPConfig (accRouteIds, accRoutePairs, accStages) rd = do
  let srcStopCode = rd.srcStopId
      destStopCode = rd.destStopId
  srcMappings <- OTPRest.getRouteStopMappingByStopCode srcStopCode integratedBPPConfig
  destMappings <- OTPRest.getRouteStopMappingByStopCode destStopCode integratedBPPConfig
  let destRouteSet = map (.routeCode) destMappings
      commonRoutes = L.nub $ filter (`elem` destRouteSet) (map (.routeCode) srcMappings)

  mbSrcStationLatLong <- tryStationLatLong integratedBPPConfig srcStopCode
  mbDestStationLatLong <- tryStationLatLong integratedBPPConfig destStopCode
  let mbSrcMappingPt = (.stopPoint) <$> Kernel.Prelude.listToMaybe srcMappings
      mbDestMappingPt = (.stopPoint) <$> Kernel.Prelude.listToMaybe destMappings

  (routeIdsForPair, stages, srcLatLong, destLatLong) <- case commonRoutes of
    (routeCode : _) -> do
      mbStages <- tryStagesFromStageFare integratedBPPConfig commonRoutes srcStopCode destStopCode
      (s, srcLL, destLL) <- case mbStages of
        Just stages -> do
          srcLL <- (mbSrcStationLatLong <|> mbSrcMappingPt) & fromMaybeM (InternalError $ "Missing coordinates for stop " <> srcStopCode)
          destLL <- (mbDestStationLatLong <|> mbDestMappingPt) & fromMaybeM (InternalError $ "Missing coordinates for stop " <> destStopCode)
          pure (stages, srcLL, destLL)
        Nothing -> stagesAndCoordsFromTrip integratedBPPConfig routeCode srcStopCode destStopCode mbSrcStationLatLong mbDestStationLatLong
      pure (commonRoutes, s, srcLL, destLL)
    [] -> do
      logInfo $ "StudentPass route OTP fallback for srcStop=" <> srcStopCode <> " destStop=" <> destStopCode
      srcLL <- (mbSrcStationLatLong <|> mbSrcMappingPt) & fromMaybeM (InvalidRequest $ "Missing coordinates for stop " <> srcStopCode)
      destLL <- (mbDestStationLatLong <|> mbDestMappingPt) & fromMaybeM (InvalidRequest $ "Missing coordinates for stop " <> destStopCode)
      (otpRouteIds, otpStages) <- stagesViaOTP riderConfig integratedBPPConfig srcStopCode destStopCode srcLL destLL
      pure (otpRouteIds, otpStages, srcLL, destLL)
  let forwardPair =
        RoutePair
          { srcStopName = rd.srcStopName,
            srcStopId = srcStopCode,
            destStopName = rd.destStopName,
            destStopId = destStopCode,
            srcLatLong = srcLatLong,
            destLatLong = destLatLong
          }
      reversePair =
        RoutePair
          { srcStopName = rd.destStopName,
            srcStopId = destStopCode,
            destStopName = rd.srcStopName,
            destStopId = srcStopCode,
            srcLatLong = destLatLong,
            destLatLong = srcLatLong
          }
  pure (accRouteIds <> routeIdsForPair, accRoutePairs <> [forwardPair, reversePair], accStages + stages)

tryStagesFromStageFare ::
  DIBC.IntegratedBPPConfig ->
  [Kernel.Prelude.Text] ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Text ->
  Environment.Flow (Maybe Int)
tryStagesFromStageFare _ [] _ _ = pure Nothing
tryStagesFromStageFare integratedBPPConfig (routeCode : rest) srcStopCode destStopCode = do
  fareProducts <- QFRFSRouteFareProduct.findByRouteCode routeCode integratedBPPConfig.id
  case find (\fp -> fp.timeBounds == DTB.Unbounded) fareProducts of
    Nothing -> tryStagesFromStageFare integratedBPPConfig rest srcStopCode destStopCode
    Just fareProduct -> do
      mbSrc <- QFRFSRouteStopStageFare.findByRouteAndStopCode fareProduct.farePolicyId routeCode srcStopCode
      mbDest <- QFRFSRouteStopStageFare.findByRouteAndStopCode fareProduct.farePolicyId routeCode destStopCode
      case (mbSrc, mbDest) of
        (Just s, Just d) -> pure $ Just $ max 1 (abs (d.stage - s.stage))
        _ -> tryStagesFromStageFare integratedBPPConfig rest srcStopCode destStopCode

stagesAndCoordsFromTrip ::
  DIBC.IntegratedBPPConfig ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Text ->
  Maybe LatLong ->
  Maybe LatLong ->
  Environment.Flow (Int, LatLong, LatLong)
stagesAndCoordsFromTrip integratedBPPConfig routeCode srcStopCode destStopCode mbSrcStationLatLong mbDestStationLatLong = do
  trip <- OTPRest.getExampleTrip integratedBPPConfig routeCode >>= fromMaybeM (InvalidRequest "Could not fetch trip details for route")
  -- A trip's stops are platforms, so a station code matches through the platforms under it.
  srcStopCodes <- OTPRest.getEquivalentStopCodes srcStopCode integratedBPPConfig
  destStopCodes <- OTPRest.getEquivalentStopCodes destStopCode integratedBPPConfig
  srcTripStop <- OTPRest.findTripStopByStopCode trip srcStopCodes & fromMaybeM (InvalidRequest ("Source stop not found in trip: " <> srcStopCode))
  destTripStop <- OTPRest.findTripStopByStopCode trip destStopCodes & fromMaybeM (InvalidRequest ("Destination stop not found in trip: " <> destStopCode))
  stages <- case (OTPRest.extractStageFromTripStop srcTripStop, OTPRest.extractStageFromTripStop destTripStop) of
    (Just s, Just d) -> pure $ max 1 (abs (d - s))
    _ -> Utils.throwError $ InvalidRequest "Stage Calculation Failed"
  let srcLL = fromMaybe (LatLong {lat = srcTripStop.lat, lon = srcTripStop.lon}) mbSrcStationLatLong
      destLL = fromMaybe (LatLong {lat = destTripStop.lat, lon = destTripStop.lon}) mbDestStationLatLong
  pure (stages, srcLL, destLL)

stagesViaOTP ::
  DRiderConfig.RiderConfig ->
  DIBC.IntegratedBPPConfig ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Text ->
  LatLong ->
  LatLong ->
  Environment.Flow ([Kernel.Prelude.Text], Int)
stagesViaOTP riderConfig integratedBPPConfig srcStopCode destStopCode srcLL destLL = do
  transitServiceReq <- TMultiModal.getTransitServiceReq integratedBPPConfig.merchantId integratedBPPConfig.merchantOperatingCityId

  departureTime <- nextPeakHourIST
  let transitRoutesReq =
        GetTransitRoutesReq
          { origin = GT.WayPointV2 {location = GT.LocationV2 {latLng = GT.LatLngV2 {latitude = srcLL.lat, longitude = srcLL.lon}}},
            destination = GT.WayPointV2 {location = GT.LocationV2 {latLng = GT.LatLngV2 {latitude = destLL.lat, longitude = destLL.lon}}},
            arrivalTime = Nothing,
            departureTime = Just departureTime,
            mode = Nothing,
            transitPreferences = Nothing,
            transportModes = Just [Just (OTPTypes.TransportMode "BUS")],
            minimumWalkDistance = riderConfig.minimumWalkDistance,
            permissibleModes = [Bus, Walk],
            maxAllowedPublicTransportLegs = riderConfig.maxAllowedPublicTransportLegs,
            sortingType = Fastest,
            walkSpeed = Nothing
          }

  eOtpResponse <- withTryCatch "stagesViaOTP:getTransitRoutes" (KMultiModal.getTransitRoutes Nothing (Just integratedBPPConfig.merchantOperatingCityId.getId) transitServiceReq transitRoutesReq)
  otpResponse <- case eOtpResponse of
    Right (Just r) -> pure r
    _ -> Utils.throwError $ InvalidRequest $ "No routes found between stops " <> srcStopCode <> " and " <> destStopCode
  perItinerary <- forM otpResponse.routes $ \route -> do
    let busLegs = filter (\leg -> leg.mode == Bus) route.legs
    case busLegs of
      [] -> pure Nothing
      _ -> do
        legResults <- mapM (computeLegStages integratedBPPConfig) busLegs
        let computedLegs = catMaybes legResults
            partialStages = sum computedLegs
            cleanStages = if all isJust legResults then Just partialStages else Nothing
            itineraryRouteIds = collectBusLegRouteIds busLegs
        pure $ Just (cleanStages, partialStages, itineraryRouteIds)
  let usable = catMaybes perItinerary
      allRouteIds = L.nub $ concatMap (\(_, _, rids) -> rids) usable
      cleanStagesList = [s | (Just s, _, _) <- usable]
      partialStagesList = [p | (Nothing, p, _) <- usable]
  chosenStages <- case (cleanStagesList, partialStagesList) of
    (s : rest, _) -> pure (Kernel.Prelude.minimum (s : rest))
    ([], p : rest) -> pure (Kernel.Prelude.minimum (p : rest)) -- failing-bucket fallback: under-counts on purpose, see docstring
    ([], []) -> Utils.throwError $ InvalidRequest $ "No routes found between stops " <> srcStopCode <> " and " <> destStopCode
  pure (allRouteIds, max 1 chosenStages)

nextPeakHourIST :: Environment.Flow Data.Time.UTCTime
nextPeakHourIST = do
  now <- getCurrentTime
  let istOffset = 19800 :: Data.Time.NominalDiffTime -- +05:30
      nowIST = Data.Time.addUTCTime istOffset now
      today = Data.Time.utctDay nowIST
      tomorrow = Data.Time.addDays 1 today
      nineHrs = Data.Time.secondsToDiffTime (9 * 3600)
      tomorrowNineIST = Data.Time.UTCTime tomorrow nineHrs
  pure $ Data.Time.addUTCTime (negate istOffset) tomorrowNineIST

computeLegStages :: DIBC.IntegratedBPPConfig -> MultiModalLeg -> Environment.Flow (Maybe Int)
computeLegStages integratedBPPConfig leg = do
  let mbLegRouteCode = (Kernel.Prelude.listToMaybe leg.routeDetails >>= (.gtfsId)) <&> gtfsIdtoDomainCode
      mbFromCode = (leg.fromStopDetails >>= (.stopCode)) <|> ((leg.fromStopDetails >>= (.gtfsId)) <&> gtfsIdtoDomainCode)
      mbToCode = (leg.toStopDetails >>= (.stopCode)) <|> ((leg.toStopDetails >>= (.gtfsId)) <&> gtfsIdtoDomainCode)
  case (mbLegRouteCode, mbFromCode, mbToCode) of
    (Just legRouteCode, Just fromCode, Just toCode) -> do
      mbTrip <- OTPRest.getExampleTrip integratedBPPConfig legRouteCode
      -- A trip's stops are platforms, so a station code matches through the platforms under it.
      fromCodes <- OTPRest.getEquivalentStopCodes fromCode integratedBPPConfig
      toCodes <- OTPRest.getEquivalentStopCodes toCode integratedBPPConfig
      pure $ do
        trip <- mbTrip
        srcStop <- OTPRest.findTripStopByStopCode trip fromCodes
        destStop <- OTPRest.findTripStopByStopCode trip toCodes
        s <- OTPRest.extractStageFromTripStop srcStop
        d <- OTPRest.extractStageFromTripStop destStop
        pure (max 1 (abs (d - s)))
    _ -> pure Nothing

collectBusLegRouteIds :: [MultiModalLeg] -> [Kernel.Prelude.Text]
collectBusLegRouteIds busLegs =
  L.nub $
    [ gtfsIdtoDomainCode gtfsId
      | leg <- busLegs,
        rd <- leg.routeDetails,
        Just gtfsId <- [rd.gtfsId]
    ]

tryStationLatLong :: DIBC.IntegratedBPPConfig -> Kernel.Prelude.Text -> Environment.Flow (Maybe LatLong)
tryStationLatLong integratedBPPConfig stopCode = do
  mbStation <- OTPRest.getStationByGtfsIdAndStopCode stopCode integratedBPPConfig
  pure $ do
    station <- mbStation
    lat <- station.lat
    lon <- station.lon
    pure $ LatLong {lat = lat, lon = lon}

verifyStudentPass ::
  Meters ->
  Int ->
  [Kernel.Prelude.Text] ->
  [LatLong] ->
  Maybe Kernel.Prelude.Text ->
  [NandiTypes.RouteStopMappingInMemoryServer] ->
  DPassVerifyTransaction.PassVerifiedStatus
verifyStudentPass thresholdMeters minMatchingStops studentRouteIds studentStops mbBusRouteCode routeStopMapping =
  let applicableRouteIds = filter (not . T.null) (map T.strip studentRouteIds)
      primaryMatch = case T.strip <$> mbBusRouteCode of
        Just rc | not (T.null rc) -> rc `elem` applicableRouteIds
        _ -> False
   in if primaryMatch
        then DPassVerifyTransaction.FULLY_VERIFIED
        else
          let busStops = map (.stopPoint) routeStopMapping
              isWithinThreshold bus user =
                getMeters (highPrecMetersToMeters (distanceBetweenInMeters bus user)) <= getMeters thresholdMeters
              matchingStopCount = length [() | bus <- busStops, user <- studentStops, isWithinThreshold bus user]
           in if matchingStopCount >= minMatchingStops
                then DPassVerifyTransaction.PARTIALLY_VERIFIED
                else DPassVerifyTransaction.NOT_VERIFIED
