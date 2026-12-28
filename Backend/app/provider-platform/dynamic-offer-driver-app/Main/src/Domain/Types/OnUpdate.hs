{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Types.OnUpdate
  ( module Domain.Types.OnUpdate,
    module Reexport,
  )
where

import qualified Domain.Types as DVST
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.Estimate as DEst
import qualified Domain.Types.FareParameters as DFParams
import qualified Domain.Types.Location as DL
import Kernel.External.Maps.Types as Maps
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Id
import SharedLogic.Beckn.Common as Reexport

data OnUpdateBuildReq
  = ScheduledRideAssignedBuildReq DRideAssignedReq
  | RideAssignedBuildReq DRideAssignedReq
  | RideStartedBuildReq DRideStartedReq
  | RideCompletedBuildReq DRideCompletedReq
  | BookingCancelledBuildReq DBookingCancelledReq
  | DriverArrivedBuildReq DDriverArrivedReq
  | EstimateRepetitionBuildReq DEstimateRepetitionReq
  | QuoteRepetitionBuildReq DQuoteRepetitionReq
  | RideBookingReallocationBuildReq DBookingReallocationReq
  | NewMessageBuildReq DNewMessageReq
  | SafetyAlertBuildReq DSafetyAlertReq
  | PhoneCallRequestBuildReq DPhoneCallRequestReq
  | PhoneCallCompletedBuildReq DPhoneCallCompletedReq
  | StopArrivedBuildReq DStopArrivedBuildReq
  | StopsUpdatedBuildReq DStopsUpdatedBuildReq
  | EditDestinationUpdate DEditDestinationUpdateReq
  | TollCrossedBuildReq DTollCrossedBuildReq
  | DriverReachedDestinationBuildReq DDriverReachedDestinationReq
  | RideFareUpdatedBuildReq DRideFareUpdatedReq
  | DriverNearPickupBuildReq DDriverNearPickupReq
  | ReturnTripStartedBuildReq DReturnTripStartedReq
  | RideEstimatedEndTimeRangeBuildReq DRideEstimatedEndTimeRangeReq
  | ParcelImageUploadedBuildReq DParcelImageUploadedReq
  | ChangeServiceTierBuildReq DChangeServiceTierReq
  | AddBaggageBuildReq DAddBaggageReq
  | AcUpgradeBuildReq DAcUpgradeReq

data DErrorObject = DErrorObject
  { errorCode :: Text,
    errorMessage :: Text
  }

newtype DParcelImageUploadedReq = DParcelImageUploadedReq
  { bookingDetails :: BookingDetails
  }

newtype DStopArrivedBuildReq = DStopArrivedBuildReq
  { bookingDetails :: BookingDetails
  }

data DStopsUpdatedBuildReq = DStopsUpdatedBuildReq
  { bookingDetails :: BookingDetails,
    stopsVersion :: Int,
    stops :: [RentalStop]
  }

data RentalStop = RentalStop
  { order :: Int,
    location :: DL.Location,
    reachedAt :: Maybe UTCTime
  }

data DEstimateRepetitionReq = DEstimateRepetitionReq
  { bookingDetails :: BookingDetails,
    estimateId :: Id DEst.Estimate,
    cancellationSource :: SBCR.CancellationSource
  }

data DQuoteRepetitionReq = DQuoteRepetitionReq
  { bookingDetails :: BookingDetails,
    newBookingId :: Id DRB.Booking,
    cancellationSource :: SBCR.CancellationSource
  }

data DBookingReallocationReq = DBookingReallocationReq
  { bookingDetails :: BookingDetails,
    cancellationSource :: SBCR.CancellationSource
  }

data DNewMessageReq = DNewMessageReq
  { bookingDetails :: BookingDetails,
    message :: Text
  }

newtype DPhoneCallRequestReq = DPhoneCallRequestReq
  { bookingDetails :: BookingDetails
  }

newtype DPhoneCallCompletedReq = DPhoneCallCompletedReq
  { bookingDetails :: BookingDetails
  }

data DSafetyAlertReq = DSafetyAlertReq
  { bookingDetails :: BookingDetails,
    reason :: Text
  }

data DEditDestinationUpdateReq = DEditDestinationUpdateReq
  { bookingDetails :: Maybe BookingDetails,
    bookingUpdateReqDetails :: DBUR.BookingUpdateRequest,
    newDestination :: Maybe DL.Location,
    currentLocation :: Maybe Maps.LatLong,
    updateType :: UpdateType
  }

newtype DTollCrossedBuildReq = DTollCrossedBuildReq
  { bookingDetails :: BookingDetails
  }

data DChangeServiceTierReq = DChangeServiceTierReq
  { bookingId :: Id DRB.Booking,
    newVehicleServiceTier :: DVST.ServiceTierType,
    newEstimatedFare :: HighPrecMoney,
    bppQuoteId :: Text,
    fareParams :: DFParams.FareParameters,
    discountAmount :: Maybe HighPrecMoney
  }

data DAddBaggageReq = DAddBaggageReq
  { bookingId :: Id DRB.Booking,
    numberOfLuggages :: Int,
    newEstimatedFare :: HighPrecMoney,
    fareParams :: DFParams.FareParameters
  }

-- | A rider's AC upgrade: at SOFT_UPDATE the fee and the fare it would make; at CONFIRM_UPDATE the fee and fare
-- applied once the driver accepted.
data DAcUpgradeReq = DAcUpgradeReq
  { booking :: DRB.Booking,
    rideId :: Text,
    bookingUpdateReq :: DBUR.BookingUpdateRequest,
    fareParams :: DFParams.FareParameters,
    acUpgradeCharge :: HighPrecMoney,
    updateType :: UpdateType
  }

data UpdateType = SOFT_UPDATE | CONFIRM_UPDATE
  deriving (Show)

-- | Collect-payment: the fare the rider would pay if the ride ended now. Sent while the ride is
-- still in progress; the ride is not ended. The BAP shows it in place of the estimate.
data DRideFareUpdatedReq = DRideFareUpdatedReq
  { bookingDetails :: BookingDetails,
    -- | Must equal the fare sent as quote.price (it is put on bookingDetails.ride.fare for the quote builder only, never persisted).
    fareParams :: DFParams.FareParameters,
    -- | When the fare was computed; the BAP drops an update older than the one it already has.
    computedAt :: UTCTime,
    tollPendingConfirmation :: Bool,
    -- | Offer discount on the fare (quote.price stays the fare before it). Nothing: no discount.
    discountAmount :: Maybe HighPrecMoney
  }

data DDriverReachedDestinationReq = DDriverReachedDestinationReq
  { bookingDetails :: BookingDetails,
    destinationArrivalTime :: Maybe UTCTime
  }

newtype DDriverNearPickupReq = DDriverNearPickupReq
  { bookingDetails :: BookingDetails
  }

data DReturnTripStartedReq = DReturnTripStartedReq
  { bookingDetails :: BookingDetails,
    returnStartedAt :: Maybe UTCTime
  }

newtype DRideEstimatedEndTimeRangeReq = DRideEstimatedEndTimeRangeReq
  { bookingDetails :: BookingDetails
  }
