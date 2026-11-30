{-
 Copyright 2022-23, Juspay India Pvt Ltd
 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Shared-cab driver-facing actions: a pass-through that rejects unless the vehicle has the SHARED_CAB tier and forwards to rider-app, which
-- checks under the plate lock that the driver owns the cab's live session and (for booking actions) that the booking is on that plate.
module Domain.Action.UI.SharedCab
  ( getPublicTransportData,
    postSharedCabBookingCall,
    getSharedCabCallStatus,
    tripTargets,
    getSharedCabRoutesSuggested,
    sharedCabTripActive,
    sharedCabFeedVersion,
  )
where

import API.Types.UI.SharedCab
import qualified Data.Aeson as DA
import qualified Data.Map.Strict as Map
import qualified Domain.Action.UI.Call as DCall
import qualified Domain.Types.CallStatus as SCS
import qualified Domain.Types.Common as DCommon
import Domain.Types.IntegratedBPPConfig (PlatformType (..))
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person as SP
import Domain.Types.SharedCabSession
import qualified Domain.Types.Vehicle as DVehicle
import qualified Domain.Types.VehicleTrip as DVT
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Encryption (decrypt)
import qualified Kernel.Prelude
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.CallBAPInternal (AppBackendBapInternal)
import qualified SharedLogic.CallBAPInternal as Fields
import SharedLogic.IntegratedBPPConfig (findIntegratedBPPConfig)
import qualified SharedLogic.SharedCab.RiderClient as SharedCabBAP
import qualified Storage.Queries.CallStatus as QCallStatus
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleTrip as QVT
import qualified Tools.Call as TCall
import Tools.Error

type DriverAuthInfo = (Id SP.Person, Id Merchant, Id MerchantOperatingCity)

type TokenAuthInfo = (Maybe (Id SP.Person), Id Merchant, Id MerchantOperatingCity)

getPublicTransportData :: TokenAuthInfo -> Flow SharedCabRouteDataResp
getPublicTransportData auth = requireDriver auth >>= routeData

postSharedCabBookingCall :: TokenAuthInfo -> Text -> Flow DCall.CallRes
postSharedCabBookingCall auth bookingId = requireDriver auth >>= (`callRider` bookingId)

getSharedCabCallStatus :: TokenAuthInfo -> Id SCS.CallStatus -> Flow DCall.GetCallStatusRes
getSharedCabCallStatus _ = DCall.getCallStatus

defaultDailyTripTarget :: Int
defaultDailyTripTarget = 10

defaultTripEarningsTarget :: HighPrecMoney
defaultTripEarningsTarget = 100

tripTargets :: DA.Value -> Maybe Int -> Maybe HighPrecMoney -> (Int, HighPrecMoney)
tripTargets tags cityTripTarget cityEarningsTarget =
  ( fromMaybe defaultDailyTripTarget $ (round <$> tagTarget "SharedCabDailyTripTarget") <|> cityTripTarget,
    fromMaybe defaultTripEarningsTarget $ (realToFrac <$> tagTarget "SharedCabTripEarningsTarget") <|> cityEarningsTarget
  )
  where
    tagTarget name = mfilter (> 0) $ Yudhishthira.accessTagKey (LYT.TagName name) tags >>= tagNumber
    tagNumber = \case
      DA.String s -> Kernel.Prelude.readMaybe (toString s)
      value -> case DA.fromJSON value of
        DA.Success (n :: Double) -> Just n
        _ -> Nothing

getSharedCabRoutesSuggested :: TokenAuthInfo -> Maybe Int -> Flow SharedCabSuggestedRoutesResp
getSharedCabRoutesSuggested auth mbDays = requireDriver auth >>= (`suggestedRoutes` mbDays)

defaultSuggestedRouteDays :: Int
defaultSuggestedRouteDays = 7

suggestedRoutes :: DriverAuthInfo -> Maybe Int -> Flow SharedCabSuggestedRoutesResp
suggestedRoutes (personId, _merchantId, _merchantOpCityId) mbDays = do
  _ <- validateDriver personId
  now <- getCurrentTime
  let days = max 1 (min 30 (fromMaybe defaultSuggestedRouteDays mbDays))
      from = addUTCTime (negate (fromIntegral days * 86400)) now
  trips <- QVT.findAllByDriverIdStartedBetween (Just 500) Nothing personId from now
  let counts = Map.fromListWith (+) [(trip.routeCode, 1 :: Int) | trip <- trips, trip.status == DVT.COMPLETED, trip.endReason /= Just DVT.ROUTE_CHANGED]
  pure
    SharedCabSuggestedRoutesResp
      { routes = [SharedCabSuggestedRoute {routeCode, tripCount} | (routeCode, tripCount) <- sortOn (\(c, n) -> (Down n, c)) (Map.toList counts)]
      }

sharedCabTripActive :: Id SP.Person -> Bool -> Maybe DVehicle.VehicleAPIEntity -> Flow (Maybe Bool)
sharedCabTripActive personId isSharedCab = \case
  Just vehicle
    | isSharedCab ->
      either (const Nothing) (Just . maybe False ((== personId) . (.driverId)))
        <$> withTryCatch "sharedCabTripActive" (QVT.findActiveByVehicleNumber vehicle.registrationNo)
  _ -> pure Nothing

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

bapInternal :: Flow AppBackendBapInternal
bapInternal = asks (.appBackendBapInternal)

routeData :: DriverAuthInfo -> Flow SharedCabRouteDataResp
routeData (personId, _merchantId, merchantOpCityId) = do
  _ <- validateSharedCabDriver personId
  integratedBPPConfig <- sharedCabBPPConfig merchantOpCityId
  bap <- bapInternal
  SharedCabBAP.getSharedCabRouteData bap.apiKey bap.url integratedBPPConfig.agencyKey

-- | Rider-app owns the feed, so a demand read with no routes fetches its version. A failure only leaves the app on its cached routes.
sharedCabFeedVersion :: Id MerchantOperatingCity -> Bool -> Flow (Maybe Text)
sharedCabFeedVersion merchantOpCityId isSharedCab
  | not isSharedCab = pure Nothing
  | otherwise =
    either (const Nothing) identity
      <$> withTryCatch
        "sharedCabFeedVersion"
        ( do
            integratedBPPConfig <- sharedCabBPPConfig merchantOpCityId
            bap <- bapInternal
            IM.withInMemCache ["SharedCabFeedVersion", integratedBPPConfig.agencyKey] 300 $
              (.publicTransportVersion)
                <$> SharedCabBAP.postSharedCabRoutesDemand bap.apiKey bap.url SharedCabBAP.BAPDemandReq {SharedCabBAP.agencyId = integratedBPPConfig.agencyKey, SharedCabBAP.routeCodes = []}
        )

-- | Driver calls the rider of a shared-cab booking through Exotel, so each side sees only the ExoPhone. Same shape as
-- Domain.Action.UI.Call.initiateCallToCustomer, but keyed by the FRFS booking id: rider-app owns the booking and the rider's phone,
-- and decides whether the booking is inside the call window.
callRider :: DriverAuthInfo -> Text -> Flow DCall.CallRes
callRider (personId, merchantId, merchantOpCityId) bookingId = do
  vehicle <- validateSharedCabDriver personId
  bap <- bapInternal
  rider <- SharedCabBAP.getRiderCallNumber bap.apiKey bap.url bookingId personId.getId vehicle.registrationNo
  driverPhone <- getDriverPhone personId
  callStatusId <- generateGUID
  let entityId = DCall.sharedCabCallEntity bookingId
  exotelResponse <- TCall.initiateCall merchantId merchantOpCityId (DCall.driverCallReq driverPhone rider.riderNumber callStatusId entityId)
  logTagInfo ("BookingId: " <> bookingId) "Call initiated from shared-cab driver to rider."
  QCallStatus.create =<< DCall.buildDriverCallStatus callStatusId entityId merchantId merchantOpCityId exotelResponse
  pure $ DCall.CallRes callStatusId

getDriverPhone :: Id SP.Person -> Flow Text
getDriverPhone personId = do
  driver <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  decrypted <- mapM decrypt driver.mobileNumber
  fromMaybeM (InternalError "Driver has no phone number.") $ (<>) <$> driver.mobileCountryCode <*> decrypted
