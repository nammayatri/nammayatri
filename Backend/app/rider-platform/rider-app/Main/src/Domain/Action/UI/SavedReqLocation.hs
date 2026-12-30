{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.SavedReqLocation
  ( CreateSavedReqLocationReq (..),
    SavedReqLocationsListRes (..),
    createSavedReqLocation,
    getSavedReqLocations,
    deleteSavedReqLocation,
    maxFavouriteRoutesOf,
  )
where

import Data.Text (isPrefixOf, pack)
import qualified Data.Text as T
import Domain.Action.UI.FavouriteBus (defaultMaxFavouriteBusRoutes, findBusConfig)
import qualified Domain.Types.Person as Person
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.RouteStopMapping as RSM
import Domain.Types.SavedReqLocation
import qualified Domain.Types.SavedReqLocation as SavedReqLocation
import qualified Domain.Types.ServiceTierType as ServiceTierType
import Kernel.Beam.Functions
import qualified Kernel.External.Maps.Types as Maps
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Error
import Kernel.Types.Id (Id, getId)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.ConfigPilot.Config.RiderConfig as SCRC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import Tools.Error (RiderError (RiderConfigDoesNotExist))

makeSavedReqLocationAPIEntity :: SavedReqLocation -> SavedReqLocationAPIEntity
makeSavedReqLocationAPIEntity SavedReqLocation {..} =
  SavedReqLocationAPIEntity
    { ..
    }

data CreateSavedReqLocationReq = CreateSavedReqLocationReq
  { lat :: Maybe Double,
    lon :: Maybe Double,
    street :: Maybe Text,
    door :: Maybe Text,
    city :: Maybe Text,
    state :: Maybe Text,
    country :: Maybe Text,
    building :: Maybe Text,
    areaCode :: Maybe Text,
    area :: Maybe Text,
    tag :: Maybe Text,
    placeId :: Maybe Text,
    ward :: Maybe Text,
    isMoved :: Maybe Bool,
    locationName :: Maybe Text,
    preferredServiceTierType :: Maybe ServiceTierType.ServiceTierType,
    kind :: Maybe SavedReqLocationKind,
    routeCode :: Maybe Text,
    fromStopCode :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

newtype SavedReqLocationsListRes = SavedReqLocationsListRes
  { list :: [SavedReqLocation.SavedReqLocationAPIEntity]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

createSavedReqLocation :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, CoreMetrics m, HasShortDurationRetryCfg r c) => Id Person.Person -> CreateSavedReqLocationReq -> m APISuccess.APISuccess
createSavedReqLocation riderId sreq = case fromMaybe PLACE sreq.kind of
  PLACE -> do
    placeTag <- fromMaybeM (InvalidRequest "Location tag is required") sreq.tag
    placeLat <- fromMaybeM (InvalidRequest "lat is required") sreq.lat
    placeLon <- fromMaybeM (InvalidRequest "lon is required") sreq.lon
    tagAlreadyUsed <- QSavedReqLocation.existsByRiderIdAndTag riderId placeTag
    when (placeTag == pack "") $ throwError $ InvalidRequest "Location tag cannot be empty"
    when (pack "BUS_" `isPrefixOf` placeTag) $ throwError $ InvalidRequest "Location tag cannot start with BUS_"
    when (pack "FAV_" `isPrefixOf` placeTag) $ throwError $ InvalidRequest "Location tag cannot start with FAV_"
    when tagAlreadyUsed $ throwError $ InvalidRequest "Location with this tag already exists"
    now <- getCurrentTime
    location <- buildSavedReqLocation sreq placeLat placeLon placeTag PLACE Nothing Nothing now riderId
    _ <- QSavedReqLocation.create location
    return APISuccess.Success
  FAVOURITE_BUS -> do
    favRouteCode <- fromMaybeM (InvalidRequest "routeCode is required") (mfilter (not . T.null) (T.strip <$> sreq.routeCode))
    let favTag = favouriteRouteTag favRouteCode
    existing <- QSavedReqLocation.findAllByRiderIdAndTag riderId favTag
    person <- QPerson.findById riderId >>= fromMaybeM (PersonNotFound (getId riderId))
    mbStopPoint <- forM sreq.fromStopCode $ \stopCode -> do
      integratedBPPConfig <- findBusConfig person.merchantOperatingCityId
      stop <- OTPRest.getRouteStopMappingByStopCodeAndRouteCode stopCode favRouteCode integratedBPPConfig <&> listToMaybe >>= fromMaybeM (InvalidRequest "fromStopCode is not on this route")
      pure (stopCode, (stop :: RSM.RouteStopMapping).stopPoint)
    case filter ((== Just FAVOURITE_BUS) . (.kind)) existing of
      (row : _) -> do
        whenJust mbStopPoint $ \(stopCode, Maps.LatLong stopLat stopLon) -> getCurrentTime >>= QSavedReqLocation.updateFromStopCode row.id stopCode stopLat stopLon
        return APISuccess.Success
      [] -> do
        unless (null existing) $ throwError $ InvalidRequest "Location with this tag already exists"
        riderConfig <- getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
        existingCount <- QSavedReqLocation.countFavouriteBusByRiderId riderId
        when (existingCount >= maxFavouriteRoutesOf riderConfig) $
          throwError $ InvalidRequest "Favourite bus limit reached"
        now <- getCurrentTime
        location <- buildSavedReqLocation sreq (maybe 0 (\(_, Maps.LatLong stopLat _) -> stopLat) mbStopPoint) (maybe 0 (\(_, Maps.LatLong _ stopLon) -> stopLon) mbStopPoint) favTag FAVOURITE_BUS (Just favRouteCode) (fst <$> mbStopPoint) now riderId
        _ <- QSavedReqLocation.create location
        return APISuccess.Success
  BUS_ROUTE -> throwError $ InvalidRequest "Use /favouriteBus to save a bus reminder"

maxFavouriteRoutesOf :: DRC.RiderConfig -> Int
maxFavouriteRoutesOf cfg = fromMaybe defaultMaxFavouriteBusRoutes (cfg.favouriteBusConfig >>= (.maxFavouriteRoutes))

favouriteRouteTag :: Text -> Text
favouriteRouteTag code = "FAV_" <> code

getSavedReqLocations :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Id Person.Person -> Maybe SavedReqLocationKind -> m SavedReqLocationsListRes
getSavedReqLocations riderId mbKind = do
  savedLocations <- case fromMaybe PLACE mbKind of
    PLACE -> runInReplica $ QSavedReqLocation.findAllByRiderId riderId
    FAVOURITE_BUS -> runInReplica $ QSavedReqLocation.findAllFavouriteBusByRiderId riderId
    BUS_ROUTE -> throwError $ InvalidRequest "Use /favouriteBus/list for bus reminders"
  return $ SavedReqLocationsListRes $ makeSavedReqLocationAPIEntity <$> savedLocations

deleteSavedReqLocation :: EsqDBFlow m r => Id Person.Person -> Text -> Maybe SavedReqLocationKind -> m APISuccess.APISuccess
deleteSavedReqLocation riderId tag mbKind = do
  case fromMaybe PLACE mbKind of
    PLACE -> void $ QSavedReqLocation.deleteByRiderIdAndTag riderId tag
    FAVOURITE_BUS -> void $ QSavedReqLocation.deleteFavouriteBusByRiderIdAndTag riderId tag
    BUS_ROUTE -> throwError $ InvalidRequest "Use /favouriteBus/delete for bus reminders"
  return APISuccess.Success

buildSavedReqLocation :: MonadFlow m => CreateSavedReqLocationReq -> Double -> Double -> Text -> SavedReqLocationKind -> Maybe Text -> Maybe Text -> UTCTime -> Id Person.Person -> m SavedReqLocation.SavedReqLocation
buildSavedReqLocation CreateSavedReqLocationReq {..} lat' lon' tag' kind' routeCode' fromStopCode' now riderId = do
  locId <- generateGUID
  return
    SavedReqLocation.SavedReqLocation
      { id = locId,
        lat = lat',
        lon = lon',
        tag = tag',
        createdAt = now,
        updatedAt = now,
        kind = Just kind',
        routeCode = routeCode',
        fromStopCode = fromStopCode',
        reminderTime = Nothing,
        recurrenceRuleDays = Nothing,
        riderGeoHash = Nothing,
        merchantId = Nothing,
        merchantOperatingCityId = Nothing,
        activityPushToken = Nothing,
        activityStartedAt = Nothing,
        reminderScheduleVersion = Nothing,
        reminderWindowMins = Nothing,
        notifyOnce = Nothing,
        notifyOnceDate = Nothing,
        liveShard = Nothing,
        reminderServiceTiers = Nothing,
        ..
      }
