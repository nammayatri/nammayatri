{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.FavouriteBusCardCompute
  ( computeCardState,
    computeCardStateCached,
    RouteInputs (..),
    routeInputs,
    computeCardStateFrom,
    buildCardAttributes,
    defaultLiveEtaThresholdSecs,
    defaultScheduleEtaThresholdSecs,
  )
where

import BecknV2.FRFS.Enums (ServiceTierType)
import Data.List (sortOn)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Domain.Types.FRFSVehicleServiceTier (FRFSVehicleServiceTier (..))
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
import qualified Storage.CachedQueries.FRFSVehicleServiceTier as CQFRFSVehicleServiceTier
import qualified Storage.CachedQueries.Merchant.MultiModalBus as CQMMB
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest

-- | The same thresholds the app uses.
defaultLiveEtaThresholdSecs :: Int
defaultLiveEtaThresholdSecs = 5400

defaultScheduleEtaThresholdSecs :: Int
defaultScheduleEtaThresholdSecs = 18000

computeCardStateCached :: FavouriteBusCardFlow m r => DIBC.IntegratedBPPConfig -> DRC.RiderConfig -> Text -> Text -> m CardState
computeCardStateCached integratedBPPConfig riderConfig routeCode stopCode =
  IM.withInMemCache ["FavouriteBusCard", integratedBPPConfig.id.getId, routeCode, stopCode] 20 $
    computeCardState integratedBPPConfig riderConfig routeCode stopCode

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

computeCardState :: FavouriteBusCardFlow m r => DIBC.IntegratedBPPConfig -> DRC.RiderConfig -> Text -> Text -> m CardState
computeCardState integratedBPPConfig riderConfig routeCode stopCode = do
  CQMMB.RouteWithBuses {CQMMB.buses = liveBuses} <- CQMMB.getRoutesBuses routeCode integratedBPPConfig
  inputs <- routeInputs integratedBPPConfig riderConfig routeCode liveBuses
  computeCardStateFrom integratedBPPConfig riderConfig inputs stopCode

data RouteInputs = RouteInputs
  { routeCode :: Text,
    routeStops :: [Text],
    tierNames :: [(ServiceTierType, Text)],
    liveBuses :: [CQMMB.FullBusData]
  }

routeInputs :: FavouriteBusCardFlow m r => DIBC.IntegratedBPPConfig -> DRC.RiderConfig -> Text -> [CQMMB.FullBusData] -> m RouteInputs
routeInputs integratedBPPConfig riderConfig routeCode liveBuses = do
  routeStops <- stopCodesInOrder <$> OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig
  tierNames <- map (\t -> (t._type, t.shortName)) <$> CQFRFSVehicleServiceTier.findAllByMerchantOperatingCityIdAndIntegratedBPPConfigId riderConfig.merchantOperatingCityId integratedBPPConfig.id
  pure RouteInputs {routeCode, routeStops, tierNames, liveBuses}

computeCardStateFrom :: FavouriteBusCardFlow m r => DIBC.IntegratedBPPConfig -> DRC.RiderConfig -> RouteInputs -> Text -> m CardState
computeCardStateFrom integratedBPPConfig riderConfig RouteInputs {routeCode, routeStops, tierNames, liveBuses} stopCode = do
  nowUnix <- floor . utcTimeToPOSIXSeconds <$> getCurrentTime
  let liveThreshold = toInteger $ fromMaybe defaultLiveEtaThresholdSecs (riderConfig.favouriteBusConfig >>= (.liveEtaThresholdSecs))
      scheduleThreshold = toInteger $ fromMaybe defaultScheduleEtaThresholdSecs (riderConfig.favouriteBusConfig >>= (.scheduleEtaThresholdSecs))
  mbStation <- OTPRest.getStationByGtfsIdAndStopCode stopCode integratedBPPConfig
  let stopPosition = mbStation >>= \station -> LatLong <$> station.lat <*> station.lon
      distanceToStop b = (`distanceBetweenInMeters` LatLong b.busData.latitude b.busData.longitude) <$> stopPosition
      toCandidate b = CandidateBus {vehicleNumber = b.vehicleNumber, isActiveTrip = False, stopEtas = map toStopEta (fromMaybe [] b.busData.eta_data), serviceTierType = Nothing, serviceTierName = Nothing}
  knownLive <- withServiceTier integratedBPPConfig tierNames snd (\candidate (distance, _) -> (distance, candidate)) [(distanceToStop b, toCandidate b) | b <- liveBuses]
  let live = pickLiveBuses nowUnix stopCode liveThreshold routeStops $ nearestFirst riderConfig.maxLiveVehiclesPerRoute knownLive
  scheduled <-
    if null live
      then do
        trips <- OTPRest.getRouteBusSchedule routeCode Nothing integratedBPPConfig
        scheduleCandidates <-
          withServiceTier integratedBPPConfig tierNames identity const $
            map fromScheduledTrip trips
        pure $ pickScheduledBuses nowUnix stopCode scheduleThreshold routeStops scheduleCandidates
      else pure []
  pure $ mkCardState live scheduled

stopCodesInOrder :: [DRouteStopMapping.RouteStopMapping] -> [Text]
stopCodesInOrder = map (.stopCode) . sortOn (.sequenceNum)

fromScheduledTrip :: NandiTypes.BusScheduleDetail -> CandidateBus
fromScheduledTrip t = CandidateBus {vehicleNumber = t.vehicle_no, isActiveTrip = fromMaybe False t.is_active_trip, stopEtas = map toStopEta t.eta, serviceTierType = Nothing, serviceTierName = Nothing}

toStopEta :: CQMMB.BusStopETA -> StopEta
toStopEta e = StopEta {stopCode = e.stopCode, etaSeconds = e.etaSeconds, arrivalUnix = e.arrivalTimeUnix}

-- | Drops a bus with no vehicle metadata, as routeServiceability does, and fills in its service tier.
withServiceTier ::
  FavouriteBusCardFlow m r =>
  DIBC.IntegratedBPPConfig ->
  [(ServiceTierType, Text)] ->
  (a -> CandidateBus) ->
  (CandidateBus -> a -> a) ->
  [a] ->
  m [a]
withServiceTier integratedBPPConfig tierNames busOf setBus items =
  catMaybes
    <$> mapM
      ( \item -> do
          let bus = busOf item
          metadata <- JMU.getVehicleMetadataFromInMem [integratedBPPConfig] bus.vehicleNumber
          pure $
            metadata <&> \(_, vehicle) ->
              setBus
                CandidateBus
                  { vehicleNumber = bus.vehicleNumber,
                    isActiveTrip = bus.isActiveTrip,
                    stopEtas = bus.stopEtas,
                    serviceTierType = Just vehicle.serviceType,
                    serviceTierName = lookup vehicle.serviceType tierNames
                  }
                item
      )
      items
