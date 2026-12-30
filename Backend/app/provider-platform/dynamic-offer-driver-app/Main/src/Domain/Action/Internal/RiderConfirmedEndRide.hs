{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Internal.RiderConfirmedEndRide where

import qualified Domain.Action.UI.Ride.EndRide as EHandler
import qualified Domain.Types.Booking as DBooking (Booking (..))
import qualified Domain.Types.Merchant as DMerchant (MerchantD (..))
import qualified Domain.Types.Ride as DRide
import Environment
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Ride as QRide
import Tools.Error

-- | Ends a ride the driver did not end, after the rider confirmed in the app that it is over. Called by the rider
-- app backend with the BPP internal api key. Ends at the booked drop on estimated values, like the cron job end.
riderConfirmedEndRide :: Id DRide.Ride -> Maybe Text -> Flow APISuccess
riderConfirmedEndRide rideId apiKey = do
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  merchant <- QM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  case ride.status of
    DRide.COMPLETED -> do
      logInfo $ "Rider confirmed end for already completed ride " <> ride.id.getId
      pure Success
    DRide.INPROGRESS -> do
      shandle <- EHandler.buildEndRideHandle merchant.id ride.merchantOperatingCityId (Just ride.id) False
      EHandler.cronJobEndRide shandle ride.id (EHandler.CronJobEndRideReq {point = Nothing, merchantId = merchant.id})
    _ -> throwError $ RideInvalidStatus ("Ride " <> ride.id.getId <> " is not in progress")
