{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Internal.BetterDriverSearch
  ( BetterDriverSearchReq (..),
    betterDriverSearch,
  )
where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.DriverQuote as DDQ
import qualified Domain.Types.Ride as DRide
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Maps (HasCoordinates (getCoordinates))
import Kernel.External.Maps.Types
import Kernel.Types.APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified SharedLogic.BetterDriverSearch as SBDS
import SharedLogic.CallBAP (betterDriverCutoffRadius)
import qualified SharedLogic.External.LocationTrackingService.Flow as LTSF
import qualified SharedLogic.External.LocationTrackingService.Types as Fields
import Storage.CachedQueries.Merchant as QMerchant
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverQuote as QDQ
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchTry as QST
import qualified Tools.Fields as Fields

newtype BetterDriverSearchReq = BetterDriverSearchReq
  { bookingId :: Id DRB.Booking
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

betterDriverSearch :: BetterDriverSearchReq -> Flow APISuccess
betterDriverSearch req = do
  booking <- QRB.findById req.bookingId >>= fromMaybeM (BookingDoesNotExist req.bookingId.getId)
  unless (booking.status == DRB.TRIP_ASSIGNED) $ throwError (BookingInvalidStatus $ show booking.status)
  ride <- QRide.findActiveByRBId booking.id >>= fromMaybeM (RideNotFound $ "no active ride for booking: " <> booking.id.getId)
  unless (ride.status == DRide.UPCOMING || ride.status == DRide.NEW) $ throwError (RideInvalidStatus $ show ride.status)
  -- One attempt per booking: a double-tap must not start two concurrent searches.
  driverQuote <- QDQ.findById (Id booking.quoteId) >>= fromMaybeM (QuoteNotFound booking.quoteId)
  mbActiveBetterDriverSearchTry <- QST.findActiveBetterDriverSearch driverQuote.requestId booking.id.getId
  whenJust mbActiveBetterDriverSearchTry $ \_ ->
    throwError (InvalidRequest "A better-driver search is already running for this booking")
  merchant <- QMerchant.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  whenJust transporterConfig.betterDriverSearchMaxRadiusMeters $ \searchRadius -> do
    cutoffRadius <- betterDriverCutoffRadius searchRadius transporterConfig.betterDriverProximityAbortRadiusMeters booking ride.driverId
    -- Pre-pickup driver: pings are in LTS's on_pickup bucket, not on_ride.
    driverLocationResp <- LTSF.pickupDriverLocation ride.id merchant.id ride.driverId
    whenJust (lastMaybe driverLocationResp.loc) $ \latest -> do
      let pickupLoc = getCoordinates booking.fromLocation
          distance = distanceBetweenInMeters (LatLong latest.lat latest.lon) pickupLoc
      when (distance < cutoffRadius) $ throwError (InvalidRequest "Driver is already close to pickup; not eligible for a better-driver search")
  SBDS.startBetterDriverSearch merchant booking ride
  pure Success
  where
    lastMaybe [] = Nothing
    lastMaybe [x] = Just x
    lastMaybe (_ : xs) = lastMaybe xs
