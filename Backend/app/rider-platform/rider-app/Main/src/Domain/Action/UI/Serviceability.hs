{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Serviceability
  ( checkServiceability,
    checkServiceabilityWithConfig,
    checkDestinationServiceability,
    getNearestOperatingAndCurrentCity,
    ServiceabilityRes (..),
    NearestOperatingAndCurrentCity (..),
    CityState (..),
    getNearestOperatingCityHelper,
    enforceTollRouteRedisKey,
    enforceTollRouteRedisTtlSec,
  )
where

import API.Types.UI.NearestRoad (NearestRoadWaypoint)
import API.UI.HotSpot
import Data.List (sortBy)
import Data.Ord
import qualified Domain.Action.UI.Person as Fields
import qualified Domain.Types.Geometry as Fields
import qualified Domain.Types.HotSpot as DHotSpot
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as Fields
import qualified Domain.Types.MerchantState as Fields
import Domain.Types.Person as Person
import qualified Domain.Types.RiderConfig as Fields
import qualified Kernel.Beam.Functions as B
import Kernel.External.Maps.Types hiding (geometry)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Geofencing
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import qualified SharedLogic.FRFSUtils as FRFSUtils
import Storage.Beam.SpecialZone ()
import qualified Storage.CachedQueries.Merchant as QMerchant
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantState as QQMS
import qualified Storage.CachedQueries.Person as CQP
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import Storage.Queries.Geometry (findGeometriesContaining)
import Tools.Error

data RestrictedHours = RestrictedHours
  { startTime :: Maybe TimeOfDay,
    endTime :: Maybe TimeOfDay
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

data PTRestrictedHours = PTRestrictedHours
  { metro :: RestrictedHours,
    subway :: RestrictedHours
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

data ServiceabilityRes = ServiceabilityRes
  { serviceable :: Bool,
    city :: Maybe Context.City,
    cityName :: Maybe Text,
    currentCity :: Maybe Context.City,
    state :: Maybe Context.IndianState,
    specialLocation :: Maybe QSpecialLocation.SpecialLocationFull,
    geoJson :: Maybe Text,
    hotSpotInfo :: [DHotSpot.HotSpotInfo],
    blockRadius :: Maybe Int,
    isMetroServiceable :: Maybe Bool, -- deprecated
    isSubwayServiceable :: Maybe Bool, -- deprecated
    ptRestrictedHours :: Maybe PTRestrictedHours,
    enforceTollRoute :: Maybe Bool,
    -- | Nearest road points to the location; only when the origin request asks for them.
    waypoints :: Maybe [NearestRoadWaypoint]
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

checkServiceability ::
  ( CacheFlow m r,
    EsqDBReplicaFlow m r,
    MonadFlow m,
    EsqDBFlow m r
  ) =>
  (GeofencingConfig -> GeoRestriction) ->
  (Id Person.Person, Id Merchant.Merchant) ->
  LatLong ->
  Bool ->
  Bool ->
  m ServiceabilityRes
checkServiceability settingAccessor personAndMerchant location shouldUpdatePerson isOrigin =
  fst <$> checkServiceabilityWithConfig settingAccessor personAndMerchant location shouldUpdatePerson isOrigin

-- | 'checkServiceability', also returning the RiderConfig it read for the person's (updated) city,
-- when the location is serviceable.
checkServiceabilityWithConfig ::
  ( CacheFlow m r,
    EsqDBReplicaFlow m r,
    MonadFlow m,
    EsqDBFlow m r
  ) =>
  (GeofencingConfig -> GeoRestriction) ->
  (Id Person.Person, Id Merchant.Merchant) ->
  LatLong ->
  Bool ->
  Bool ->
  m (ServiceabilityRes, Maybe Fields.RiderConfig)
checkServiceabilityWithConfig settingAccessor (personId, merchantId) location shouldUpdatePerson isOrigin = do
  DHotSpot.HotSpotResponse {..} <- getHotspot location merchantId
  mbNearestOpAndCurrentCity <- getNearestOperatingAndCurrentCity' settingAccessor (personId, merchantId) shouldUpdatePerson location
  person <- CQP.findCityInfoById personId >>= fromMaybeM (PersonNotFound personId.getId)
  case mbNearestOpAndCurrentCity of
    Just (NearestOperatingAndCurrentCity {nearestOperatingCity, currentCity}) -> do
      let city = Just nearestOperatingCity.city
          (Context.City cityNameText) = nearestOperatingCity.city
          cityName = Just cityNameText
      specialLocationBody <- QSpecialLocation.findSpecialLocationByLatLongFull location
      let filteredSpecialLocationBody = QSpecialLocation.filterGates specialLocationBody isOrigin
      let mbEnforceFlag = filteredSpecialLocationBody >>= (.enforceTollRoute)
      when isOrigin $ case mbEnforceFlag of
        Just True -> Redis.setExp (enforceTollRouteRedisKey personId) True enforceTollRouteRedisTtlSec
        _ -> Redis.del (enforceTollRouteRedisKey personId)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
      now <- getCurrentTime
      let isOutsideMetroBusinessHours = FRFSUtils.isOutsideBusinessHours riderConfig.qrTicketRestrictionStartTime riderConfig.qrTicketRestrictionEndTime now riderConfig.timeDiffFromUtc
      let isOutsideSubwayBusinessHours = FRFSUtils.isOutsideBusinessHours riderConfig.subwayRestrictionStartTime riderConfig.subwayRestrictionEndTime now riderConfig.timeDiffFromUtc
      let ptRestrictedHours =
            PTRestrictedHours
              { metro =
                  RestrictedHours
                    { startTime = riderConfig.qrTicketRestrictionStartTime,
                      endTime = riderConfig.qrTicketRestrictionEndTime
                    },
                subway =
                  RestrictedHours
                    { startTime = riderConfig.subwayRestrictionStartTime,
                      endTime = riderConfig.subwayRestrictionEndTime
                    }
              }
      return
        ( ServiceabilityRes
            { serviceable = True,
              currentCity = Just currentCity.city,
              state = Just currentCity.state,
              specialLocation = filteredSpecialLocationBody,
              geoJson = (.geoJson) =<< filteredSpecialLocationBody,
              isMetroServiceable = Just (not isOutsideMetroBusinessHours),
              isSubwayServiceable = Just (not isOutsideSubwayBusinessHours),
              ptRestrictedHours = Just ptRestrictedHours,
              enforceTollRoute = if isOrigin then filteredSpecialLocationBody >>= (.enforceTollRoute) else Nothing,
              waypoints = Nothing,
              ..
            },
          Just riderConfig
        )
    Nothing ->
      return
        ( ServiceabilityRes
            { city = Nothing,
              cityName = Nothing,
              currentCity = Nothing,
              state = Nothing,
              serviceable = False,
              specialLocation = Nothing,
              geoJson = Nothing,
              isMetroServiceable = Nothing,
              isSubwayServiceable = Nothing,
              ptRestrictedHours = Nothing,
              enforceTollRoute = Nothing,
              waypoints = Nothing,
              ..
            },
          Nothing
        )

checkDestinationServiceability ::
  ( CacheFlow m r,
    EsqDBReplicaFlow m r,
    MonadFlow m,
    EsqDBFlow m r
  ) =>
  (GeofencingConfig -> GeoRestriction) ->
  (Id Person.Person, Id Merchant.Merchant) ->
  LatLong ->
  Maybe LatLong ->
  Maybe Context.City ->
  Maybe Context.IndianState ->
  Bool ->
  m ServiceabilityRes
checkDestinationServiceability settingAccessor (personId, merchantId) destLocation mbOriginLocation _mbOriginCity mbOriginState shouldUpdatePerson = do
  destResult <- checkServiceability settingAccessor (personId, merchantId) destLocation shouldUpdatePerson False
  isDestinationAllowedFromOrigin <- case (mbOriginState, destResult.state) of
    (Just originState, Just destState) -> do
      mbMerchantState <- QQMS.findByMerchantIdAndState merchantId originState
      let allowedStates = maybe [originState] (.allowedDestinationStates) mbMerchantState
      return $ destState `elem` allowedStates
    _ -> case mbOriginLocation of
      Nothing -> return True
      Just originLocation -> do
        mbOriginCityState <- getNearestOperatingAndCurrentCity' (.origin) (personId, merchantId) False originLocation
        case mbOriginCityState of
          Nothing -> return False
          Just originCity -> do
            case destResult.state of
              Nothing -> return False
              Just destState -> do
                mbMerchantState <- QQMS.findByMerchantIdAndState merchantId originCity.currentCity.state
                let allowedStates = maybe [originCity.currentCity.state] (.allowedDestinationStates) mbMerchantState
                return $ destState `elem` allowedStates
  return destResult {serviceable = destResult.serviceable && isDestinationAllowedFromOrigin}

data NearestOperatingAndCurrentCity = NearestOperatingAndCurrentCity
  { nearestOperatingCity :: CityState,
    currentCity :: CityState
  }
  deriving (Eq, Show)

data CityState = CityState
  { city :: Context.City,
    state :: Context.IndianState
  }
  deriving (Eq, Show)

getNearestOperatingAndCurrentCity ::
  ( CacheFlow m r,
    EsqDBReplicaFlow m r,
    MonadFlow m,
    EsqDBFlow m r
  ) =>
  (GeofencingConfig -> GeoRestriction) ->
  (Id Person.Person, Id Merchant.Merchant) ->
  Bool ->
  LatLong ->
  m NearestOperatingAndCurrentCity
getNearestOperatingAndCurrentCity settingAccessor (personId, merchantId) shouldUpdatePerson latLong = do
  mbNearestOpAndCurrentCity <- getNearestOperatingAndCurrentCity' settingAccessor (personId, merchantId) shouldUpdatePerson latLong
  case mbNearestOpAndCurrentCity of
    Just a -> return a
    Nothing -> throwError RideNotServiceable

getNearestOperatingAndCurrentCity' ::
  ( CacheFlow m r,
    EsqDBReplicaFlow m r,
    MonadFlow m,
    EsqDBFlow m r
  ) =>
  (GeofencingConfig -> GeoRestriction) ->
  (Id Person.Person, Id Merchant.Merchant) ->
  Bool ->
  LatLong ->
  m (Maybe NearestOperatingAndCurrentCity)
getNearestOperatingAndCurrentCity' settingAccessor (personId, merchantId) shouldUpdatePerson latLong = do
  merchant <- QMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  let geoRestriction = settingAccessor (merchant.geofencingConfig)
  let merchantCityState = CityState {city = merchant.defaultCity, state = merchant.defaultState}
  mbNearestOpAndCurrentCity <- getNearestOperatingCityHelper merchant geoRestriction latLong merchantCityState
  whenJust mbNearestOpAndCurrentCity $ \NearestOperatingAndCurrentCity {nearestOperatingCity} -> do
    upsertPersonCityInformation personId merchantId shouldUpdatePerson (Just nearestOperatingCity.city)
  return mbNearestOpAndCurrentCity

getNearestOperatingCityHelper :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Merchant.Merchant -> GeoRestriction -> LatLong -> CityState -> m (Maybe NearestOperatingAndCurrentCity)
getNearestOperatingCityHelper merchant geoRestriction latLong merchantCityState = do
  case geoRestriction of
    Unrestricted -> do
      return $ Just $ NearestOperatingAndCurrentCity {nearestOperatingCity = merchantCityState, currentCity = merchantCityState}
    Regions regions -> do
      {-
        Below logic is to find the nearest operating city for the pickup location.
        If the pickup location is in the operating city, then return the city.
        If the pickup location is not in the city, then return the nearest city for that state else the merchant default city.
      -}
      geoms <- B.runInReplica $ findGeometriesContaining latLong regions
      case filter (\geom -> geom.city /= Context.City "AnyCity") geoms of
        [] ->
          find (\geom -> geom.city == Context.City "AnyCity") geoms & \case
            Just anyCityGeom -> do
              cities <- CQMOC.findAllByMerchantIdAndState merchant.id anyCityGeom.state >>= mapM (\m -> return (distanceBetweenInMeters latLong (LatLong m.lat m.long), m.city))
              let nearestOperatingCity = maybe merchantCityState (\p -> CityState {city = snd p, state = anyCityGeom.state}) (listToMaybe $ sortBy (comparing fst) cities)
              return $ Just $ NearestOperatingAndCurrentCity {currentCity = CityState {city = anyCityGeom.city, state = anyCityGeom.state}, nearestOperatingCity}
            Nothing -> do
              logError $ "No geometry found for latLong: " <> show latLong <> " for regions: " <> show regions
              return Nothing
        (g : _) -> do
          -- Nearest operating city and source city are same
          let operatingCityState = CityState {city = g.city, state = g.state}
          return $ Just $ NearestOperatingAndCurrentCity {nearestOperatingCity = operatingCityState, currentCity = operatingCityState}

upsertPersonCityInformation :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person.Person -> Id Merchant.Merchant -> Bool -> Maybe Context.City -> m ()
upsertPersonCityInformation personId merchantId shouldUpdatePerson mbCity = when shouldUpdatePerson $
  whenJust mbCity $ \city' -> do
    personCityInfo <- CQP.findCityInfoById personId >>= fromMaybeM (PersonCityInformationDoesNotExist $ "personId:- " <> personId.getId)
    when (personCityInfo.currentCity /= city') $ do
      merchantOperatingCity <-
        CQMOC.findByMerchantIdAndCity merchantId city'
          >>= fromMaybeM
            ( MerchantOperatingCityNotFound $
                "merchantId:- " <> merchantId.getId <> " ,city:- " <> show city'
            )
      CQP.updateCityInfoById personId merchantId city' merchantOperatingCity.id

enforceTollRouteRedisKey :: Id Person.Person -> Text
enforceTollRouteRedisKey personId = "EnforceTollRoute:Person:" <> personId.getId

enforceTollRouteRedisTtlSec :: Int
enforceTollRouteRedisTtlSec = 300
