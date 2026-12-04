{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Reads the live buses and the schedule of a route and decides what the favourite-bus card shows for a stop.
-- The picking rules are in "SharedLogic.FavouriteBusCard"; this module only fetches the data.
module SharedLogic.FavouriteBusCardCompute
  ( computeCardState,
    computeCardStateCached,
    buildCardAttributes,
    defaultLiveEtaThresholdSecs,
    defaultScheduleEtaThresholdSecs,
  )
where

import Data.List (sortOn)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.Route as DRoute
import qualified Domain.Types.RouteStopMapping as DRouteStopMapping
import qualified Domain.Types.Station as DStation
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common (getCurrentTime)
import qualified Lib.JourneyModule.Utils as JMU
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import SharedLogic.FavouriteBusCard
import SharedLogic.FavouriteBusCardSender (FavouriteBusCardFlow)
import qualified Storage.CachedQueries.Merchant.MultiModalBus as CQMMB
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest

-- | Live buses further than an hour and a half from the stop, and trips more than five hours away, are not shown: the
-- app's liveEtaTimeThresholdSecs and scheduleEtaTimeThresholdSecs.
defaultLiveEtaThresholdSecs :: Int
defaultLiveEtaThresholdSecs = 5400

defaultScheduleEtaThresholdSecs :: Int
defaultScheduleEtaThresholdSecs = 18000

-- | The same as 'computeCardState', shared for 20 seconds by every rider waiting on the same route and stop on this pod,
-- so each running card does not repeat the work every tick.
computeCardStateCached :: FavouriteBusCardFlow m r => DIBC.IntegratedBPPConfig -> DRC.RiderConfig -> Text -> Text -> m CardState
computeCardStateCached integratedBPPConfig riderConfig routeCode stopCode =
  IM.withInMemCache ["FavouriteBusCard", integratedBPPConfig.id.getId, routeCode, stopCode] 20 $
    computeCardState integratedBPPConfig riderConfig routeCode stopCode

-- | The fixed part of the card: the route's short name and the stop's name. Falls back to the codes, so the card still shows.
buildCardAttributes :: FavouriteBusCardFlow m r => DIBC.IntegratedBPPConfig -> Text -> Text -> m CardAttributes
buildCardAttributes integratedBPPConfig routeCode stopCode = do
  mbRoute <- OTPRest.getRouteByRouteId integratedBPPConfig routeCode
  mbStation <- OTPRest.getStationByGtfsIdAndStopCode stopCode integratedBPPConfig
  pure CardAttributes {routeCode, routeShortName = maybe routeCode routeName mbRoute, stopCode, stopName = maybe stopCode stationName mbStation}
  where
    routeName :: DRoute.Route -> Text
    routeName r = r.shortName
    stationName :: DStation.Station -> Text
    stationName st = st.name

-- | What the card shows for this route and stop right now: live buses if there are any, else the schedule, else
-- nothing. Do it once per (route, stop) and send the result to every rider waiting on it.
computeCardState :: FavouriteBusCardFlow m r => DIBC.IntegratedBPPConfig -> DRC.RiderConfig -> Text -> Text -> m CardState
computeCardState integratedBPPConfig riderConfig routeCode stopCode = do
  nowUnix <- floor . utcTimeToPOSIXSeconds <$> getCurrentTime
  let liveThreshold = toInteger $ fromMaybe defaultLiveEtaThresholdSecs riderConfig.busCardLiveEtaThresholdSecs
      scheduleThreshold = toInteger $ fromMaybe defaultScheduleEtaThresholdSecs riderConfig.busCardScheduleEtaThresholdSecs
  routeStops <- stopCodesInOrder <$> OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig
  CQMMB.RouteWithBuses {CQMMB.buses = liveBuses} <- CQMMB.getRoutesBuses routeCode integratedBPPConfig
  mbStation <- OTPRest.getStationByGtfsIdAndStopCode stopCode integratedBPPConfig
  let stopPosition = mbStation >>= \station -> LatLong <$> station.lat <*> station.lon
      distanceToStop b = (`distanceBetweenInMeters` LatLong b.busData.latitude b.busData.longitude) <$> stopPosition
      toCandidate b = CandidateBus {vehicleNumber = b.vehicleNumber, isActiveTrip = False, stopEtas = map toStopEta (fromMaybe [] b.busData.eta_data)}
  knownLive <- onlyWithMetadata integratedBPPConfig (\(_, candidate) -> candidate.vehicleNumber) [(distanceToStop b, toCandidate b) | b <- liveBuses]
  let live = pickLiveBuses nowUnix stopCode liveThreshold routeStops $ nearestFirst riderConfig.maxLiveVehiclesPerRoute knownLive
  scheduled <-
    if null live
      then do
        trips <- OTPRest.getRouteBusSchedule routeCode Nothing integratedBPPConfig
        scheduleCandidates <-
          onlyWithMetadata integratedBPPConfig (.vehicleNumber) $
            map fromScheduledTrip trips
        pure $ pickScheduledBuses nowUnix stopCode scheduleThreshold routeStops scheduleCandidates
      else pure []
  pure $ mkCardState live scheduled

stopCodesInOrder :: [DRouteStopMapping.RouteStopMapping] -> [Text]
stopCodesInOrder = map (.stopCode) . sortOn (.sequenceNum)

fromScheduledTrip :: NandiTypes.BusScheduleDetail -> CandidateBus
fromScheduledTrip t = CandidateBus {vehicleNumber = t.vehicle_no, isActiveTrip = fromMaybe False t.is_active_trip, stopEtas = map toStopEta t.eta}

toStopEta :: CQMMB.BusStopETA -> StopEta
toStopEta e = StopEta {stopCode = e.stopCode, etaSeconds = e.etaSeconds, arrivalUnix = e.arrivalTimeUnix}

-- | The tracking screen hides a bus with no vehicle metadata, so the card does too: every bus on the card must also
-- be on the screen.
onlyWithMetadata :: FavouriteBusCardFlow m r => DIBC.IntegratedBPPConfig -> (a -> Text) -> [a] -> m [a]
onlyWithMetadata integratedBPPConfig vehicleNumberOf buses =
  catMaybes
    <$> mapM
      ( \bus -> do
          metadata <- JMU.getVehicleMetadataFromInMem [integratedBPPConfig] (vehicleNumberOf bus)
          pure $ bus <$ metadata
      )
      buses
