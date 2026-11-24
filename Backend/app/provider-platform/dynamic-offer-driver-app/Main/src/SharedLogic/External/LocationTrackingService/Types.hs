{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.External.LocationTrackingService.Types where

import Control.Applicative ((<|>))
import Data.Aeson
import Domain.Types.Common (DriverMode)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import Domain.Types.VehicleVariant (VehicleVariant)
import Kernel.External.Maps.Types
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Types.Version (CloudType, localCloudType)
import Kernel.Utils.Common
import Kernel.Utils.Dhall (FromDhall)

data StartRideReq = StartRideReq
  { lat :: Double,
    lon :: Double,
    merchantId :: Id DM.Merchant,
    driverId :: Id DP.Person,
    rideInfo :: Maybe RideInfo
  }
  deriving (Generic, ToJSON, ToSchema)

data EndRideReq = EndRideReq
  { lat :: Double,
    lon :: Double,
    ts :: Maybe Int64,
    merchantId :: Id DM.Merchant,
    driverId :: Id DP.Person,
    nextRideId :: Maybe (Id DRide.Ride),
    rideInfo :: Maybe RideInfo
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

data NearByReq = NearByReq
  { lat :: Double,
    lon :: Double,
    onRide :: Maybe Bool,
    vehicleType :: Maybe [VehicleVariant],
    radius :: Int,
    merchantId :: Id DM.Merchant,
    groupId :: Maybe Text, -- fleetOwnerId
    groupId2 :: Maybe Text, -- operatorId
    searchTryId :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

-- | Request for GET /internal/drivers/nearby/tag — same shape as NearByReq but
-- scoped by an ops-assigned cohort tag (e.g. "MS" for Mahila Shakti) instead of
-- vehicle type, searching the dedicated per-tag GEO bucket the drainer populates.
data NearByTagReq = NearByTagReq
  { lat :: Double,
    lon :: Double,
    tag :: Text,
    radius :: Int,
    merchantId :: Id DM.Merchant
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

data LtsCloudCfg = LtsCloudCfg
  { cloud :: CloudType,
    url :: BaseUrl
  }
  deriving (Generic, FromJSON, ToJSON, Show, Eq, FromDhall)

newtype LocationTrackingeServiceConfig = LocationTrackingeServiceConfig
  { clouds :: [LtsCloudCfg]
  }
  deriving (Generic, FromJSON, ToJSON, Show, Eq, FromDhall)

localLtsCloud :: LocationTrackingeServiceConfig -> Maybe LtsCloudCfg
localLtsCloud cfg = case filter (\c -> Just c.cloud == localCloudType) cfg.clouds of
  c : _ -> Just c
  [] -> listToMaybe cfg.clouds

localUrl :: LocationTrackingeServiceConfig -> BaseUrl
localUrl cfg = maybe (error "ltsCfg.clouds is empty") (.url) (localLtsCloud cfg)

allUrls :: LocationTrackingeServiceConfig -> [(CloudType, BaseUrl)]
allUrls cfg = [(c.cloud, c.url) | c <- cfg.clouds]

urlForCloud :: LocationTrackingeServiceConfig -> Maybe CloudType -> BaseUrl
urlForCloud cfg mbCloud = maybe (localUrl cfg) snd (mbCloud >>= \cloud -> find ((== cloud) . fst) (allUrls cfg))

peerUrls :: LocationTrackingeServiceConfig -> [(CloudType, BaseUrl)]
peerUrls cfg =
  let localCloud = (.cloud) <$> localLtsCloud cfg
   in [(c.cloud, c.url) | c <- cfg.clouds, Just c.cloud /= localCloud]

data LocationUpdate = LocationUpdate
  { lat :: Double,
    lon :: Double,
    ts :: Maybe Int64,
    acc :: Maybe Double
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data EndRideRes = EndRideRes
  { rideId :: Id DRide.Ride,
    driverId :: Id DP.Person,
    loc :: NonEmpty LocationUpdate
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data DriverDetailsReq = DriverDetailsReq
  { driverId :: Id DP.Person,
    driverMode :: DriverMode
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data RideDetailsReq = RideDetailsReq
  { rideId :: Id DRide.Ride,
    rideStatus :: DRide.RideStatus,
    merchantId :: Id DM.Merchant,
    driverId :: Id DP.Person,
    isFutureRide :: Maybe Bool,
    lat :: Double,
    lon :: Double,
    rideInfo :: Maybe RideInfo
  }
  deriving (Generic, ToJSON, ToSchema, Show)

newtype DriversLocationReq = DriversLocationReq
  { driverIds :: [Id DP.Person]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data DriverLocationReq = DriverLocationReq
  { driverId :: Id DP.Person,
    merchantId :: Id DM.Merchant
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

newtype DriverLocationResp = DriverLocationResp
  { loc :: [LocationUpdate]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

type HasLocationService m r = (HasFlowEnv m r '["ltsCfg" ::: LocationTrackingeServiceConfig])

data DriverBlockTillReq = DriverBlockTillReq
  { merchantId :: Id DM.Merchant,
    driverId :: Id DP.Person,
    blockTill :: UTCTime
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

newtype SharedCabStandbyReq = SharedCabStandbyReq
  { vehicleNumber :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data BusRideInfo = BusRideInfo
  { routeCode :: Text,
    busNumber :: Text,
    source :: LatLong,
    destination :: LatLong,
    routeLongName :: Maybe Text,
    driverName :: Maybe Text,
    groupId :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToSchema)

data CarRideInfo = CarRideInfo
  { pickupLocation :: LatLong,
    minDistanceBetweenTwoPoints :: Maybe Int,
    rideStops :: Maybe [LatLong],
    dropLocation :: Maybe LatLong,
    isManualArrival :: Maybe Bool -- When True, LTS never auto-marks the driver as reached; the driver marks arrival in the app
  }
  deriving (Show, Eq, Generic, ToSchema)

data PilotRideInfo = PilotRideInfo
  { destination :: LatLong,
    driverName :: Maybe Text,
    dutyType :: Maybe Text,
    endAddress :: Maybe Text,
    groupId :: Maybe Text,
    pilotNumber :: Text,
    scheduledTripTime :: Maybe UTCTime,
    source :: LatLong,
    startAddress :: Maybe Text,
    vipName :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToSchema)

data RideInfo = Bus BusRideInfo | Car CarRideInfo | Pilot PilotRideInfo
  deriving (Show, Eq, Generic, ToSchema)

instance FromJSON RideInfo where
  parseJSON = withObject "RideInfo" $ \obj ->
    ( Bus
        <$> ( obj .: "bus" >>= \busObj ->
                BusRideInfo <$> busObj .: "routeCode"
                  <*> busObj .: "busNumber"
                  <*> busObj .: "source"
                  <*> busObj .: "destination"
                  <*> busObj .:? "routeLongName"
                  <*> busObj .:? "driverName"
                  <*> busObj .:? "groupId"
            )
    )
      <|> ( Car
              <$> ( obj .: "car" >>= \carObj ->
                      CarRideInfo <$> carObj .: "pickupLocation"
                        <*> carObj .:? "minDistanceBetweenTwoPoints"
                        <*> carObj .:? "rideStops"
                        <*> carObj .:? "dropLocation"
                        <*> carObj .:? "isManualArrival"
                  )
          )
      <|> ( Pilot
              <$> ( obj .: "pilot" >>= \pilotObj ->
                      PilotRideInfo <$> pilotObj .: "destination"
                        <*> pilotObj .:? "driverName"
                        <*> pilotObj .:? "dutyType"
                        <*> pilotObj .:? "endAddress"
                        <*> pilotObj .:? "groupId"
                        <*> pilotObj .: "pilotNumber"
                        <*> pilotObj .:? "scheduledTripTime"
                        <*> pilotObj .: "source"
                        <*> pilotObj .:? "startAddress"
                        <*> pilotObj .:? "vipName"
                  )
          )

instance ToJSON RideInfo where
  toJSON = \case
    Bus (BusRideInfo routeCode busNumber source destination routeLongName driverName groupId) ->
      object
        [ "bus"
            .= object
              [ "routeCode" .= routeCode,
                "busNumber" .= busNumber,
                "source" .= source,
                "destination" .= destination,
                "routeLongName" .= routeLongName,
                "driverName" .= driverName,
                "groupId" .= groupId
              ]
        ]
    Car (CarRideInfo pickupLocation minDistanceBetweenTwoPoints rideStops dropLocation isManualArrival) ->
      object
        [ "car"
            .= object
              [ "pickupLocation" .= pickupLocation,
                "minDistanceBetweenTwoPoints" .= minDistanceBetweenTwoPoints,
                "rideStops" .= rideStops,
                "dropLocation" .= dropLocation,
                "isManualArrival" .= isManualArrival
              ]
        ]
    Pilot (PilotRideInfo {..}) ->
      object
        [ "pilot"
            .= object
              [ "destination" .= destination,
                "driverName" .= driverName,
                "dutyType" .= dutyType,
                "endAddress" .= endAddress,
                "groupId" .= groupId,
                "pilotNumber" .= pilotNumber,
                "scheduledTripTime" .= scheduledTripTime,
                "source" .= source,
                "startAddress" .= startAddress,
                "vipName" .= vipName
              ]
        ]

data QueueDriverPositionResp = QueueDriverPositionResp
  { queuePositionRange :: Maybe (Int, Int),
    queueSize :: Int
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema, Show)

data QueueDriverEntry = QueueDriverEntry
  { driverId :: Id DP.Person,
    queuePosition :: Int,
    queueEntryTime :: Maybe UTCTime
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema, Show)

data QueueDriversResponse = QueueDriversResponse
  { drivers :: [QueueDriverEntry],
    queueSize :: Int
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema, Show)

data QueueTrackingState = QueueTrackingState
  { specialLocationId :: Text,
    vehicleType :: Text,
    consecutiveExitPings :: Int,
    lastRecordedRank :: Int
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema, Show)

data QueueEvent = QueueEvent
  { timestamp :: Double,
    value :: Text
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema, Show)

data DriverQueueHistoryResp = DriverQueueHistoryResp
  { trackingState :: Maybe QueueTrackingState,
    currentRank :: Maybe Int,
    events :: [QueueEvent]
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema, Show)
