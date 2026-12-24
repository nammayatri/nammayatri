{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.Serviceability
  ( API,
    handler,
    OriginServiceabilityReq (..),
    DestinationServiceabilityReq (..),
    DServiceability.ServiceabilityRes (..),
  )
where

import qualified Domain.Action.UI.NearestRoad as DNearestRoad
import qualified Domain.Action.UI.Person as Fields
import qualified Domain.Action.UI.Serviceability as DServiceability
import qualified Domain.Types.Merchant as Merchant
import Domain.Types.Person as Person
import qualified Domain.Types.RiderConfig as Fields
import Environment
import qualified EulerHS.Language as L
import EulerHS.Types (AwaitingError (..), Microseconds (..))
import Kernel.External.Maps.Types
import Kernel.Prelude
import Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Geofencing
import Kernel.Types.Id
import Kernel.Utils.Common hiding (Microseconds)
import Servant hiding (throwError)
import qualified SharedLogic.CallBPPInternal as BPPInternal
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Person as CQP
import Tools.Auth
import qualified Tools.EventTracking as ET
import Tools.FlowHandling (withFlowHandlerAPIPersonId)

-------- Serviceability----------
type API =
  "serviceability"
    :> TokenAuth
    :> ( "origin"
           :> QueryParam "nearestWaypoints" Int
           :> ReqBody '[JSON] OriginServiceabilityReq
           :> Post '[JSON] DServiceability.ServiceabilityRes
           :<|> "destination"
             :> ReqBody '[JSON] DestinationServiceabilityReq
             :> Post '[JSON] DServiceability.ServiceabilityRes
           :<|> "isInterCity"
             :> ReqBody '[JSON] BPPInternal.IsIntercityReq
             :> Post '[JSON] BPPInternal.IsIntercityResp
       )

newtype OriginServiceabilityReq = OriginServiceabilityReq
  { location :: LatLong
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data DestinationServiceabilityReq = DestinationServiceabilityReq
  { location :: LatLong,
    originLocation :: Maybe LatLong,
    originCity :: Maybe Context.City,
    originState :: Maybe Context.IndianState
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

handler :: FlowServer API
handler regToken =
  checkOrignServiceability origin regToken
    :<|> checkDestinationServiceability destination regToken
    :<|> checkForIsInterCity regToken

checkOrignServiceability ::
  (GeofencingConfig -> GeoRestriction) ->
  (Id Person.Person, Id Merchant.Merchant) ->
  Maybe Int ->
  OriginServiceabilityReq ->
  FlowHandler DServiceability.ServiceabilityRes
checkOrignServiceability settingAccessor (personId, merchantId) mbNearestWaypoints OriginServiceabilityReq {..} = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ do
  DNearestRoad.validateWaypointsCount mbNearestWaypoints
  -- Started before checkServiceability so the OSRM call runs alongside it. Nothing is forked when
  -- the app doesn't ask, so the plain origin call is unchanged. The city is read here, before
  -- checkServiceability may change it, so the fork never reads the person's city cache: a fork
  -- that missed the cache could otherwise write the old city back after the update cleared it.
  -- The lookup uses that city's OSRM config; after a city change it is the previous city's, once.
  -- Whether the location is serviceable is only known once checkServiceability is done, so the
  -- fork also runs for a location that isn't, and its result is then discarded.
  mbWaypointsFork <- forM mbNearestWaypoints $ \number -> do
    personCityInfo <- CQP.findCityInfoById personId >>= fromMaybeM (PersonCityInformationNotFound personId.getId)
    awaitableFork "serviceability: origin nearest waypoints" $
      DNearestRoad.getNearestWaypoints personId merchantId personCityInfo.merchantOperatingCityId location (Just number)
  (res, mbRiderConfig) <- DServiceability.checkServiceabilityWithConfig settingAccessor (personId, merchantId) location True True
  whenJust res.city $ \city ->
    fork "event_tracking: user_onboarded_city" $
      ET.trackOnboardedCityIfPending merchantId personId city
  waypoints <- case (mbWaypointsFork, mbRiderConfig) of
    (Just waypointsFork, Just riderConfig) | res.serviceable -> awaitWaypoints (nearestWaypointsWaitMs riderConfig) waypointsFork
    _ -> pure Nothing
  pure res {DServiceability.waypoints = waypoints}
  where
    -- The serviceability answer matters more than the road points: a slow or failed OSRM
    -- call only drops them. On timeout the fork keeps running and its result is discarded.
    awaitWaypoints waitMs waypointsFork =
      L.await (Just (Microseconds (fromIntegral waitMs * 1000))) waypointsFork >>= \case
        Right points -> pure (Just points)
        Left AwaitingTimeout -> do
          logInfo $ "Nearest waypoints not ready within " <> show waitMs <> " ms after origin serviceability; returning none"
          pure Nothing
        Left (ForkedFlowError err) -> do
          logError $ "Nearest waypoints failed in origin serviceability: " <> err
          pure Nothing

    -- From the RiderConfig checkServiceability read for the person's updated city, so no extra
    -- read happens before the wait. Never negative: a negative timeout would mean no limit.
    nearestWaypointsWaitMs riderConfig = max 0 (fromMaybe defaultNearestWaypointsWaitMs riderConfig.nearestWaypointsWaitMs)

-- | Wait for the nearest waypoints when the city's RiderConfig doesn't set nearestWaypointsWaitMs.
defaultNearestWaypointsWaitMs :: Int
defaultNearestWaypointsWaitMs = 200

checkDestinationServiceability ::
  (GeofencingConfig -> GeoRestriction) ->
  (Id Person.Person, Id Merchant.Merchant) ->
  DestinationServiceabilityReq ->
  FlowHandler DServiceability.ServiceabilityRes
checkDestinationServiceability settingAccessor (personId, merchantId) DestinationServiceabilityReq {..} = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ do
  DServiceability.checkDestinationServiceability settingAccessor (personId, merchantId) location originLocation originCity originState True

checkForIsInterCity ::
  (Id Person.Person, Id Merchant.Merchant) ->
  BPPInternal.IsIntercityReq ->
  FlowHandler BPPInternal.IsIntercityResp
checkForIsInterCity (personId, merchantId) req = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ do
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  eitherResp <- try @_ @SomeException (BPPInternal.getIsInterCity merchant req)
  case eitherResp of
    Left err -> do
      -- BPP geo-restriction is expected; a real BPP outage still surfaces via the
      -- ~25 sibling BPP_INTERNAL_API_ERROR call sites, so quiet handling is safe here.
      logInfo $ "isInterCity unavailable, treating ride as non-serviceable: " <> show err
      throwError RideNotServiceable
    Right resp -> return resp
