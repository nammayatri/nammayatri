{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Internal.ReportACIssue where

import Domain.Types.Ride
import Environment
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.AcUpgrade as AcUpgrade
import qualified SharedLogic.BehaviourManagement.RecordOffence as RecordOffence
import SharedLogic.BehaviourManagement.RideFacts (mkRideFacts)
import SharedLogic.DriverOnboarding
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields

reportACIssue :: Id Ride -> Maybe Text -> Flow APISuccess
reportACIssue rideId apiKey = do
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  booking <- runInReplica $ QBookingLite.findByIdLite ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  merchant <- QM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  -- Forked and never throws, like the same call in reportIssue; the key in the helper stops a second
  -- '1' when support falls back here after reportIssue already counted the complaint.
  fork "RF record offence" $ RecordOffence.recordOffence LYT.AC_RESTRICTION_BEHAVIOR (mkRideFacts ride booking.vehicleServiceTier)

  -- An AC complaint on a non-AC ride (the rider didn't pay for AC) doesn't count against the driver's AC score
  -- where riders can ask for AC; elsewhere the complaint counts as it always did.
  notAcRide <- if ride.isAirConditioned == Just False then AcUpgrade.acUpgradeEnabledFor ride.merchantOperatingCityId booking.vehicleServiceTier else pure False
  unless notAcRide $ do
    cityVehicleServiceTiers <- CQVST.findAllByMerchantOpCityId ride.merchantOperatingCityId Nothing
    incrementDriverAcUsageRestrictionCount cityVehicleServiceTiers ride.merchantOperatingCityId ride.driverId
  return Success
