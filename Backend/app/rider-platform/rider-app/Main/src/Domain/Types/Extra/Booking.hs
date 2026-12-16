{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Domain.Types.Extra.Booking
  ( module Domain.Types.Extra.Booking,
    PaymentStatus (..),
  )
where

import BecknV2.OnDemand.Enums (PaymentStatus (..))
import Data.Aeson
import Domain.Types.BookingStatus
import Domain.Types.LocationAddress (LocationAddress (..))
import Domain.Types.Trip (TripCategory, hasSharedRouteTrip)
import Kernel.Prelude
import Kernel.Utils.TH (mkHttpInstancesForEnum)
import Tools.Beam.UtilsTH

--The rider's original pickup and drop, snapshotted at confirm time so rebooking preserves the intended trip (A → B) rather than the adjusted walk-and-save endpoints (A' → B').
data ParentSearchRequestLocationInfo = ParentSearchRequestLocationInfo
  { sourceLat :: Double,
    sourceLon :: Double,
    sourceAddress :: LocationAddress,
    destLat :: Double,
    destLon :: Double,
    destAddress :: LocationAddress
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

activeBookingStatus :: [BookingStatus]
activeBookingStatus = [NEW, CONFIRMED, AWAITING_REASSIGNMENT, TRIP_ASSIGNED]

-- | A booking another booking took over: a reallocation, or a rider reschedule to another time.
replacedBookingStatuses :: [BookingStatus]
replacedBookingStatuses = [REALLOCATED, RESCHEDULED]

terminalBookingStatus :: [BookingStatus]
terminalBookingStatus = [COMPLETED, CANCELLED] <> replacedBookingStatuses

activeScheduledBookingStatus :: [BookingStatus]
activeScheduledBookingStatus = [AWAITING_REASSIGNMENT, TRIP_ASSIGNED]

deriving instance Ord PaymentStatus

$(mkBeamInstancesForEnum ''PaymentStatus)

$(mkHttpInstancesForEnum ''PaymentStatus)

-- | The stops a one-way booking maps as its own (under its id, and its rides'). A shared-route seat maps none: its stops
-- are the run's, kept once under the run's key (SharedLogic.SharedRoute.Seats.runStops); it maps its own pickup and
-- drop only.
ownStops :: Maybe TripCategory -> [stop] -> [stop]
ownStops tripCategory stops = if hasSharedRouteTrip tripCategory then [] else stops
