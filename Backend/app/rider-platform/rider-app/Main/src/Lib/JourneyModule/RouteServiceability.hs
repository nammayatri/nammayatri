module Lib.JourneyModule.RouteServiceability where

import qualified API.Types.UI.MultimodalConfirm
import qualified BecknV2.FRFS.Enums
import Data.List (nub, partition)
import qualified Data.Map.Strict as Map
import Data.Time (Day, utctDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import qualified Domain.Types.FRFSVehicleServiceTier as DFRFSVehicleServiceTier
import qualified Domain.Types.IntegratedBPPConfig as DIntegratedBPPConfig
import qualified Domain.Types.Route as Fields
import qualified Domain.Types.VehicleSeatLayoutMapping as DVSLM
import Domain.Utils (mapConcurrently)
import Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (all, any, catMaybes, concatMap, elem, find, foldr, groupBy, id, length, map, mapM_, null, readMaybe, toList, whenJust)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude hiding (whenJust)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Error
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.JourneyLeg.Common.FRFSJourneyUtils as JLCF
import qualified Lib.JourneyModule.Utils as JMU
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.FRFSSeatBooking as SeatBooking
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.Scheduler.Jobs.FRFSSeatHoldReaper as SeatHold
import qualified Storage.CachedQueries.Merchant.MultiModalBus as CQMMB
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.CachedQueries.Seat as CQSeat
import qualified Storage.CachedQueries.VehicleSeatLayoutMappingExtra as CQVehicleSeatLayoutMapping
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Tools.Fields as Fields

upcomingFreshnessThresholdSec :: Int
upcomingFreshnessThresholdSec = 300

getFreshUpcomingBuses :: Text -> DIntegratedBPPConfig.IntegratedBPPConfig -> [Text] -> Flow [CQMMB.FullBusData]
getFreshUpcomingBuses routeId integratedBPPConfig liveVehicleNos = do
  now <- getCurrentTime
  let nowSec = floor (utcTimeToPOSIXSeconds now) :: Int
  upcoming <- CQMMB.getUpcomingRoutesBuses routeId integratedBPPConfig
  pure $
    filter
      ( \b ->
          (nowSec - b.busData.timestamp) <= upcomingFreshnessThresholdSec
            && not (b.vehicleNumber `elem` liveVehicleNos)
      )
      upcoming.buses

-- | The trip the bus is running now. The requested route's schedule only knows trips on that route, so for a bus
--   still on its previous trip we use the trip id gps-server wrote ("{waybillNo}-{tripNo}").
currentTripIdOf :: CQMMB.BusData -> Maybe Text -> Maybe Text
currentTripIdOf busData mbScheduleTripId
  | busData.is_upcoming_trip == Just True = busData.current_trip_id <|> mbScheduleTripId
  | otherwise = mbScheduleTripId

schedulesOnDates :: [Text] -> Day -> Maybe [Day] -> NandiTypes.BusScheduleDetails -> (NandiTypes.BusScheduleDetails, [Day])
schedulesOnDates _ _ Nothing busScheduleDetails = (busScheduleDetails, [])
schedulesOnDates boardingStopCodes todayIST (Just selectedDates) busScheduleDetails =
  foldr
    ( \detail (kept, days) ->
        let mbBoardingEta = find (\e -> e.stopCode `elem` boardingStopCodes) detail.eta
            mbBoardingDay = utctDay . (.arrivalTime) <$> mbBoardingEta
            isActiveTrip = detail.is_active_trip == Just True
         in ( if isActiveTrip || maybe False (`elem` selectedDates) mbBoardingDay then detail : kept else kept,
              maybe days (\day -> if day >= todayIST then day : days else days) mbBoardingDay
            )
    )
    ([], [])
    busScheduleDetails

-- | Shared function to build RouteWithLiveVehicle for a single route.
--   Used by both FRFSTicketService and MultimodalConfirm.
buildRouteWithLiveVehicle ::
  CQMMB.RouteWithBuses ->
  NandiTypes.BusScheduleDetails ->
  DIntegratedBPPConfig.IntegratedBPPConfig ->
  Text ->
  Text ->
  [(BecknV2.FRFS.Enums.ServiceTierType, DFRFSVehicleServiceTier.FRFSVehicleServiceTier)] ->
  Maybe LatLong ->
  Int ->
  Bool ->
  Bool ->
  Maybe Text ->
  Maybe Text ->
  Flow (Maybe API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle)
buildRouteWithLiveVehicle routeInfo busScheduleDetails integratedBPPConfig fromStopCode toStopCode frfsTierMap mbSourceStopLatLong maxLiveVehicles allowUpcomingTrips includeZeroAvailableSeats mbOverrideSourceStopCode mbOverrideDestinationStopCode = do
  upcomingBuses <-
    if allowUpcomingTrips
      then getFreshUpcomingBuses routeInfo.routeId integratedBPPConfig (map (.vehicleNumber) routeInfo.buses)
      else pure []
  let mergedBuses = routeInfo.buses <> upcomingBuses
  let vehicleNos = nub $ map (.vehicle_no) busScheduleDetails <> map (.vehicleNumber) mergedBuses
  seatLayoutMappingsByVehicleNo <-
    mapConcurrently
      ( \vehicleNo -> do
          mapping <-
            JMU.measureLatency
              (CQVehicleSeatLayoutMapping.findByVehicleNoAndGtfsIdCached vehicleNo integratedBPPConfig.feedKey)
              ("buildRouteWithLiveVehicle: findByVehicleNoAndGtfsIdCached vehicle=" <> vehicleNo)
          pure (vehicleNo, mapping)
      )
      vehicleNos
  let seatLayoutMappingByVehicleNo = Map.fromList seatLayoutMappingsByVehicleNo
      scheduleSeatLayoutIds = nub [mapping.seatLayoutId | detail <- busScheduleDetails, Just mapping <- [join (Map.lookup detail.vehicle_no seatLayoutMappingByVehicleNo)]]
  seatsBySeatLayoutId <- Map.fromList <$> mapConcurrently (\layoutId -> (layoutId,) <$> CQSeat.findAllByLayoutId layoutId) scheduleSeatLayoutIds
  let seatLayoutMappings = map snd seatLayoutMappingsByVehicleNo
      shouldRunSeatHoldReaper = any ((== Just DVSLM.AUTO_ASSIGNED) . (>>= (.seatSelectionType))) seatLayoutMappings
      -- Map of vehicleNo -> active tripId, derived from the schedule details' active trip
      -- (same logic as the single-vehicle path), so live vehicles can carry their currentTripId.
      activeTripIdByVehicleNo =
        Map.fromList $
          catMaybes $
            map
              ( \detail ->
                  if detail.is_active_trip == Just True
                    then do
                      waybill <- detail.waybill_no
                      tNum <- detail.trip_number
                      return (detail.vehicle_no, JMU.makeTripIdFromWaybillNoAndTripNo waybill tNum)
                    else Nothing
              )
              busScheduleDetails

  when shouldRunSeatHoldReaper $ do
    mRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = integratedBPPConfig.merchantOperatingCityId.getId}) Nothing
    let seatBookingCleanupTtl' = mRiderConfig >>= (.seatBookingCleanupTtl)
    shouldRun <- Hedis.setNxExpire "frfs:seat_hold_reaper_lock" (fromMaybe 120 seatBookingCleanupTtl') ("1" :: Text)
    when shouldRun $
      fork "frfs-seat-hold-reaper" SeatHold.seatHoldReaperImpl

  route <-
    JMU.measureLatency
      ( OTPRest.getRouteByRouteId integratedBPPConfig routeInfo.routeId
          >>= fromMaybeM
            (InvalidRequest $ "Route not found with id: " <> routeInfo.routeId)
      )
      ("buildRouteWithLiveVehicle: getRouteByRouteId routeId=" <> routeInfo.routeId)
  schedulesFork <-
    awaitableFork "getBusScheduleInfo" $
      getBusScheduleInfo busScheduleDetails integratedBPPConfig routeInfo.routeId fromStopCode toStopCode frfsTierMap seatLayoutMappingByVehicleNo seatsBySeatLayoutId
  liveVehiclesFork <-
    awaitableFork "getLiveVehicles" $
      getLiveVehicles mergedBuses integratedBPPConfig frfsTierMap mbSourceStopLatLong maxLiveVehicles seatLayoutMappingByVehicleNo activeTripIdByVehicleNo
  schedules <-
    L.await Nothing schedulesFork >>= \case
      Left err -> throwError $ InternalError $ "getBusScheduleInfo fork failed: " <> show err
      Right result -> pure result
  liveVehicles <-
    L.await Nothing liveVehiclesFork >>= \case
      Left err -> throwError $ InternalError $ "getLiveVehicles fork failed: " <> show err
      Right result -> pure result
  logDebug $
    "buildRouteWithLiveVehicle routeId="
      <> routeInfo.routeId
      <> ", scheduleCount="
      <> show (length schedules)
  logDebug $
    "buildRouteWithLiveVehicle routeId="
      <> routeInfo.routeId
      <> ", shortName="
      <> show route.shortName
  if null liveVehicles && null schedules
    then pure Nothing
    else
      pure $
        Just
          API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle
            { liveVehicles,
              schedules,
              routeCode = routeInfo.routeId,
              routeShortName = route.shortName,
              routeTag = route.routeTag,
              overrideSourceStopCode = mbOverrideSourceStopCode,
              overrideDestinationStopCode = mbOverrideDestinationStopCode
            }
  where
    getBusScheduleInfo busScheduleDetails' integratedBPPConfig' routeId' fromStopCode' toStopCode' frfsTierMap' seatLayoutMappingByVehicleNo' seatsBySeatLayoutId' = do
      -- Batch-fetch all live info in one Redis HMGET instead of N individual calls
      let vehicleNos = map (.vehicle_no) busScheduleDetails'
      liveInfoResults <-
        if null vehicleNos
          then do
            logDebug $ "getBusScheduleInfo: No vehicles found for routeId=" <> routeId' <> ", returning empty list"
            pure []
          else
            JMU.measureLatency
              (JLCF.getVehicleMetadata vehicleNos integratedBPPConfig')
              ("getBusScheduleInfo: getVehicleMetadata routeId=" <> routeId' <> " vehicles=" <> show (length vehicleNos))
      let busLiveInfoMap = zip vehicleNos liveInfoResults
      -- Hoist stop index lookup once (same cache key for all vehicles)
      mStopIndices <-
        JMU.measureLatency
          (JMU.getRouteStopIndices routeId' fromStopCode' toStopCode' integratedBPPConfig')
          ("getBusScheduleInfo: getRouteStopIndices routeId=" <> routeId')
      catMaybes
        <$> mapConcurrently
          ( \detail -> do
              let busLiveInfo = join $ lookup detail.vehicle_no busLiveInfoMap
              logDebug $ "getBusScheduleInfo: getBusLiveInfo vehicle=" <> detail.vehicle_no <> ", found=" <> show (isJust busLiveInfo) <> ", details=" <> show (fmap (\v -> (v.vehicle_number, v.latitude, v.longitude, v.timestamp, v.routes_info, v.bearing)) busLiveInfo)
              mbVehicleMetadata <-
                JMU.measureLatency
                  (JMU.getVehicleMetadataFromInMem [integratedBPPConfig'] detail.vehicle_no)
                  ("getBusScheduleInfo: getVehicleMetadataFromInMem vehicle=" <> detail.vehicle_no)
              let mbServiceTier = mbVehicleMetadata <&> (\(_, metadata) -> metadata.serviceType)
              case mbServiceTier of
                Just serviceTier -> do
                  let frfsServiceTier = lookup serviceTier frfsTierMap'
                  let mbServiceSubTypes = mbVehicleMetadata >>= (\(_, metadata) -> metadata.serviceSubTypes)
                      mbVehicleTagNumber = mbVehicleMetadata >>= (\(_, metadata) -> metadata.busTagNumber)
                      mbVehicleVariant = mbVehicleMetadata >>= (\(_, metadata) -> metadata.vehicleVariant)

                  let combinedTripId = do
                        waybill <- detail.waybill_no
                        tNum <- detail.trip_number
                        return $ waybill <> "-" <> show tNum
                  let mbSeatLayoutMapping = join (Map.lookup detail.vehicle_no seatLayoutMappingByVehicleNo')
                  let mbSeatLayoutId = (.seatLayoutId) <$> mbSeatLayoutMapping
                      seatSelType = mbSeatLayoutMapping >>= (.seatSelectionType)
                  (isAvailable, availableSeatsCount) <- case mbSeatLayoutId of
                    Just layoutId -> case combinedTripId of
                      Nothing -> return (False, Nothing)
                      Just tripId -> do
                        case mStopIndices of
                          Just (fromIdx, toIdx) -> do
                            avail <- SeatBooking.getAvailableSeatCount (Map.findWithDefault [] layoutId seatsBySeatLayoutId') tripId fromIdx toIdx
                            logInfo $ "seatAvailability routeId=" <> routeId' <> " tripId=" <> tripId <> " vehicle=" <> detail.vehicle_no <> " available=" <> show avail
                            return (avail > 0 || includeZeroAvailableSeats, Just avail)
                          _ -> return (True, Nothing)
                    Nothing -> return (True, Nothing)

                  if not isAvailable
                    then return Nothing
                    else do
                      logDebug $ "getBusScheduleInfo: vehicle=" <> detail.vehicle_no <> ", serviceTier=" <> show serviceTier <> ", frfsName=" <> show ((.shortName) <$> frfsServiceTier) <> ", hasLiveInfo=" <> show (isJust busLiveInfo) <> ", eta=" <> show detail.eta <> ", position=" <> show ((\bli -> LatLong bli.latitude bli.longitude) <$> busLiveInfo) <> ", timestamp=" <> show ((.timestamp) <$> busLiveInfo)
                      return . Just $
                        API.Types.UI.MultimodalConfirm.ScheduledVehicleInfo
                          { eta = Just detail.eta,
                            position = (\bli -> LatLong bli.latitude bli.longitude) <$> busLiveInfo,
                            locationUTCTimestamp = posixSecondsToUTCTime . fromIntegral . (.timestamp) <$> busLiveInfo,
                            serviceTierType = serviceTier,
                            serviceTierName = (.shortName) <$> frfsServiceTier,
                            vehicleNumber = detail.vehicle_no,
                            tripId = combinedTripId,
                            isActiveTrip = detail.is_active_trip,
                            serviceSubTypes = mbServiceSubTypes,
                            vehicleTagNumber = mbVehicleTagNumber,
                            vehicleVariant = mbVehicleVariant,
                            availableSeats = availableSeatsCount,
                            seatSelectionType = seatSelType,
                            vehicleTags = riderVehicleTagsOf (snd <$> mbVehicleMetadata)
                          }
                Nothing -> do
                  logError $ "Vehicle info not found for bus: " <> detail.vehicle_no
                  return Nothing
          )
          busScheduleDetails'

    getLiveVehicles busesData integratedBPPConfig' frfsTierMap' mbSourceLatLong maxLiveCount seatLayoutMappingByVehicleNo' activeTripIdByVehicleNo' = do
      allVehicles <-
        catMaybes
          <$> mapConcurrently
            ( \bus -> do
                mbVehicleMetadata <-
                  JMU.measureLatency
                    (JMU.getVehicleMetadataFromInMem [integratedBPPConfig'] bus.vehicleNumber)
                    ("getLiveVehicles: getVehicleMetadataFromInMem vehicle=" <> bus.vehicleNumber)
                let mbServiceTier = mbVehicleMetadata <&> (\(_, metadata) -> metadata.serviceType)
                case mbServiceTier of
                  Just serviceTier -> do
                    let frfsServiceTier = lookup serviceTier frfsTierMap'
                    let mbServiceSubTypes = mbVehicleMetadata >>= (\(_, metadata) -> metadata.serviceSubTypes)
                        mbVehicleTagNumber = mbVehicleMetadata >>= (\(_, metadata) -> metadata.busTagNumber)
                        mbVehicleVariant = mbVehicleMetadata >>= (\(_, metadata) -> metadata.vehicleVariant)

                    logDebug $ "getLiveVehicles: vehicle=" <> bus.vehicleNumber <> ", routeId=" <> bus.busData.route_id <> ", serviceTier=" <> show serviceTier <> ", frfsName=" <> show ((.shortName) <$> frfsServiceTier) <> ", position=(" <> show bus.busData.latitude <> "," <> show bus.busData.longitude <> ")" <> ", timestamp=" <> show bus.busData.timestamp <> ", eta=" <> show bus.busData.eta_data <> ", routeState=" <> show bus.busData.route_state <> ", routeNumber=" <> show bus.busData.route_number
                    enrichedEta <-
                      mapM
                        ( \etaBus ->
                            JMU.measureLatency
                              (enrichBusStopETA integratedBPPConfig' etaBus)
                              ("getLiveVehicles: enrichBusStopETA stopCode=" <> etaBus.stopCode)
                        )
                        (fromMaybe [] bus.busData.eta_data)
                    let mbSeatLayoutMapping = join (Map.lookup bus.vehicleNumber seatLayoutMappingByVehicleNo')
                    let seatSelType = mbSeatLayoutMapping >>= (.seatSelectionType)
                    return . Just $
                      API.Types.UI.MultimodalConfirm.LiveVehicleInfo
                        { bearing = round <$> bus.busData.bearing,
                          eta = Just enrichedEta,
                          number = bus.vehicleNumber,
                          position = LatLong bus.busData.latitude bus.busData.longitude,
                          locationUTCTimestamp = posixSecondsToUTCTime $ fromIntegral bus.busData.timestamp,
                          serviceTierType = serviceTier,
                          serviceTierName = (.shortName) <$> frfsServiceTier,
                          currentTripId = currentTripIdOf bus.busData (Map.lookup bus.vehicleNumber activeTripIdByVehicleNo'),
                          serviceSubTypes = mbServiceSubTypes,
                          vehicleTagNumber = mbVehicleTagNumber,
                          vehicleVariant = mbVehicleVariant,
                          seatSelectionType = seatSelType,
                          isUpcomingTrip = bus.busData.is_upcoming_trip,
                          previousRouteId = bus.busData.previous_route_id,
                          availableSeats = Nothing,
                          occupiedSeats = Nothing
                        }
                  Nothing -> do
                    logError $ "Vehicle info not found for bus: " <> bus.vehicleNumber
                    return Nothing
            )
            busesData
      -- Sort by Haversine distance to source stop (closest first) and take the top maxLiveCount live buses.
      -- Upcoming buses get their own limit, so one parked near the stop never pushes out a live bus.
      let sorted = case mbSourceLatLong of
            Just sourceLatLong ->
              sortOn (\v -> distanceBetweenInMeters sourceLatLong v.position) allVehicles
            Nothing -> allVehicles
          (upcoming, live) = partition ((== Just True) . (.isUpcomingTrip)) sorted
      pure $ take maxLiveCount live <> take maxLiveCount upcoming

enrichBusStopETA :: DIntegratedBPPConfig.IntegratedBPPConfig -> CQMMB.BusStopETA -> Flow CQMMB.BusStopETA
enrichBusStopETA integratedBPPConfig' eta =
  case eta.stopName of
    Just _ ->
      pure eta
    Nothing -> do
      mbStation <-
        OTPRest.getStationByGtfsIdAndStopCode
          eta.stopCode
          integratedBPPConfig'
      let fetchedName = fmap (.name) mbStation
      pure $ eta {CQMMB.stopName = fetchedName <|> eta.stopName}

riderVehicleTagsOf :: Maybe NandiTypes.VehicleMetadataResponse -> [Text]
riderVehicleTagsOf mbVehicleMetadata = FRFSUtils.riderVehicleTags (fromMaybe [] (mbVehicleMetadata >>= (.vehicleTags)))
