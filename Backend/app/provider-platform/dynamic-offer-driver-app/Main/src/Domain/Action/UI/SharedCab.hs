{-
 Copyright 2022-23, Juspay India Pvt Ltd
 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.SharedCab
  ( getPublicTransportData,
    getSharedCabRoutesSuggested,
    sharedCabFeedVersion,
    sharedCabRoutePreferenceTag,
    sharedCabStandPreferenceTag,
    validateRoutePreference,
    validateStandPreference,
    preferenceTagCodes,
    preferenceCodes,
  )
where

import API.Types.UI.SharedCab
import qualified Data.List as DL
import Data.List.Split (chunksOf)
import qualified Data.Text as T
import qualified Domain.Types.Common as DCommon
import Domain.Types.IntegratedBPPConfig (PlatformType (..))
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person as SP
import Domain.Types.SharedCabSession
import qualified Domain.Types.Vehicle as DVehicle
import Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Maps.Types as Fields
import qualified Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.GtfsDataServer.Domain.Types.RouteStopMapping as Fields
import qualified Lib.GtfsDataServer.Types as Fields
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.IntegratedBPPConfig (findIntegratedBPPConfig)
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVehicle
import Tools.Error

type DriverAuthInfo = (Id SP.Person, Id Merchant, Id MerchantOperatingCity)

type TokenAuthInfo = (Maybe (Id SP.Person), Id Merchant, Id MerchantOperatingCity)

getPublicTransportData :: TokenAuthInfo -> Flow SharedCabRouteDataResp
getPublicTransportData auth = requireDriver auth >>= routeData

getSharedCabRoutesSuggested :: TokenAuthInfo -> Maybe Int -> Flow SharedCabSuggestedRoutesResp
getSharedCabRoutesSuggested auth _ = do
  (personId, _, _) <- requireDriver auth
  _ <- validateDriver personId
  pure SharedCabSuggestedRoutesResp {routes = []}

requireDriver :: TokenAuthInfo -> Flow DriverAuthInfo
requireDriver (mbPersonId, merchantId, merchantOpCityId) = do
  personId <- fromMaybeM (PersonNotFound "No person found") mbPersonId
  pure (personId, merchantId, merchantOpCityId)

sharedCabVehicleCategory :: Text
sharedCabVehicleCategory = "SHARED_CAB"

validateDriver :: (EsqDBFlow m r, CacheFlow m r, MonadFlow m) => Id SP.Person -> m SP.Person
validateDriver personId = do
  driver <- QPerson.findById personId >>= fromMaybeM (DriverNotFound personId.getId)
  unless (driver.role == SP.DRIVER) $ throwError (InvalidRequest ("Person " <> personId.getId <> " is not a driver"))
  pure driver

validateSharedCabDriver :: Id SP.Person -> Flow DVehicle.Vehicle
validateSharedCabDriver personId = do
  _ <- validateDriver personId
  vehicle <- QVehicle.findById personId >>= fromMaybeM (DriverWithoutVehicle personId.getId)
  unless (DCommon.SHARED_CAB `elem` vehicle.selectedServiceTiers) $
    throwError $
      InvalidRequest ("Vehicle variant " <> show vehicle.variant <> " has no shared-cab tier")
  pure vehicle

sharedCabBPPConfig :: Id MerchantOperatingCity -> Flow DIBC.IntegratedBPPConfig
sharedCabBPPConfig merchantOpCityId =
  findIntegratedBPPConfig Nothing merchantOpCityId sharedCabVehicleCategory APPLICATION

sharedCabRoutePreferenceTag :: Text
sharedCabRoutePreferenceTag = "SharedCabRoutePreference"

sharedCabStandPreferenceTag :: Text
sharedCabStandPreferenceTag = "SharedCabStandPreference"

validateRoutePreference :: Id SP.Person -> Id MerchantOperatingCity -> Text -> Flow [Text]
validateRoutePreference personId merchantOpCityId value = do
  _ <- validateSharedCabDriver personId
  let codes = preferenceCodes value
  when (null codes) $ throwError (InvalidRequest (sharedCabRoutePreferenceTag <> " needs at least one route code"))
  feedRoutes <- sharedCabBPPConfig merchantOpCityId >>= OTPRest.getRoutesByFeed
  let unknown = filter (`notElem` map (.id) feedRoutes) codes
  unless (null unknown) $ throwError (InvalidRequest ("Unknown shared-cab route codes: " <> T.intercalate ", " unknown))
  pure codes

validateStandPreference :: Id SP.Person -> Id MerchantOperatingCity -> Text -> Flow [Text]
validateStandPreference personId merchantOpCityId value = do
  _ <- validateSharedCabDriver personId
  let codes = preferenceCodes value
  when (null codes) $ throwError (InvalidRequest (sharedCabStandPreferenceTag <> " needs at least one stand code"))
  feedStops <- sharedCabBPPConfig merchantOpCityId >>= OTPRest.getStopsByFeed
  let unknown = filter (`notElem` map (bareStopCode . (.stopCode)) feedStops) codes
  unless (null unknown) $ throwError (InvalidRequest ("Unknown shared-cab stand codes: " <> T.intercalate ", " unknown))
  pure codes

preferenceTagCodes :: Text -> Maybe [LYT.TagNameValueExpiry] -> [Text]
preferenceTagCodes name mbTags =
  DL.nub
    [ code
      | LYT.TagNameValueExpiry raw <- fromMaybe [] mbTags,
        tagName : tagValue : _ <- [T.splitOn "#" raw],
        tagName == name,
        code <- T.splitOn "&" tagValue,
        not (T.null code)
    ]

preferenceCodes :: Text -> [Text]
preferenceCodes = DL.nub . filter (not . T.null) . map T.strip . T.splitOn ","

bareStopCode :: Text -> Text
bareStopCode code = fromMaybe code (Kernel.Prelude.listToMaybe (reverse (T.splitOn ":" code)))

routeData :: DriverAuthInfo -> Flow SharedCabRouteDataResp
routeData (personId, _merchantId, merchantOpCityId) = do
  _ <- validateSharedCabDriver personId
  integratedBPPConfig <- sharedCabBPPConfig merchantOpCityId
  stopsFork <- awaitableFork "sharedCab:routeData:stops" $ OTPRest.getStopsByFeed integratedBPPConfig
  versionFork <- awaitableFork "sharedCab:routeData:feedVersion" $ OTPRest.getFeedVersion integratedBPPConfig
  feedRoutes <- OTPRest.getRoutesByFeed integratedBPPConfig
  mappingResults <- fmap concat . forM (chunksOf routeStopsBatchSize feedRoutes) $ \batch -> do
    routeForks <- forM batch $ \feedRoute -> (feedRoute,) <$> awaitableFork "sharedCab:routeData:routeStops" (OTPRest.getRouteStopMappingByRouteCode feedRoute.id integratedBPPConfig)
    forM routeForks $ \(feedRoute, routeStopsFork) ->
      L.await Nothing routeStopsFork >>= \case
        Left err -> logError ("sharedCab routeData: route stops failed for " <> feedRoute.id <> ": " <> show err) >> pure Nothing
        Right mappings -> pure (Just (feedRoute, DL.sortOn (.sequenceNum) mappings))
  routesWithStops <- fromMaybeM (InternalError "sharedCab routeData: route stops unavailable") (sequence mappingResults)
  feedStops <-
    L.await Nothing stopsFork >>= \case
      Left err -> logError ("sharedCab routeData: feed stops failed: " <> show err) >> throwError (InternalError "sharedCab routeData: feed stops unavailable")
      Right stopList -> pure stopList
  publicTransportVersion <- either (const Nothing) Just <$> L.await Nothing versionFork
  let lastName = maybe "" (.stopName) . Kernel.Prelude.listToMaybe . reverse
      toSessionStop mapping = SessionStop {code = mapping.stopCode, name = mapping.stopName, lat = mapping.stopPoint.lat, lon = mapping.stopPoint.lon}
      toRoute (feedRoute, mappings) =
        SharedCabRoute
          { code = feedRoute.id,
            name = fromMaybe "" feedRoute.longName,
            direction = lastName mappings,
            fromStop = maybe "" (.stopName) (Kernel.Prelude.listToMaybe mappings),
            toStop = lastName mappings,
            stops = map toSessionStop mappings,
            shapePolyline = feedRoute.encodedPolyline
          }
      toStop feedStop = SharedCabStop {code = bareStopCode feedStop.stopCode, name = feedStop.stopName, lat = feedStop.stopPoint.lat, lon = feedStop.stopPoint.lon, address = Nothing}
  pure
    SharedCabRouteDataResp
      { publicTransportVersion,
        routes = map toRoute routesWithStops,
        stops = map toStop feedStops
      }

routeStopsBatchSize :: Int
routeStopsBatchSize = 10

sharedCabFeedVersion :: Id MerchantOperatingCity -> Bool -> Flow (Maybe Text)
sharedCabFeedVersion merchantOpCityId isSharedCab
  | not isSharedCab = pure Nothing
  | otherwise =
    either (const Nothing) Just
      <$> withTryCatch
        "sharedCabFeedVersion"
        (sharedCabBPPConfig merchantOpCityId >>= OTPRest.getFeedVersion)
