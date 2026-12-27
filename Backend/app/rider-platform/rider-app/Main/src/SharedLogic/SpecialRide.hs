-- | Rides whose support tickets a city may send to a separate Xyne channel.
module SharedLogic.SpecialRide
  ( bookingTripCategory,
    isSpecialRide,
  )
where

import qualified Domain.Types.Booking as DRB
import Domain.Types.FareProductType (getTripCategory)
import qualified Domain.Types.Trip as Trip
import Kernel.Prelude
import Storage.Queries.Transformers.Booking (getFareProductType)

-- | Older bookings have no trip category stored; theirs follows from the
-- booking details.
bookingTripCategory :: DRB.Booking -> Trip.TripCategory
bookingTripCategory booking = getTripCategory booking.tripCategory (getFareProductType booking.bookingDetails)

-- | Intercity, rental, airport (pickup or drop) or scheduled.
isSpecialRide :: Trip.TripCategory -> Maybe Text -> Bool -> Bool
isSpecialRide tripCategory mbAirportType isScheduled =
  isScheduled || isJust mbAirportType || isSpecialTrip
  where
    -- No wildcard: a new trip category has to be placed on one side here.
    isSpecialTrip = case tripCategory of
      Trip.Rental _ -> True
      Trip.IntercityRental _ _ -> True
      Trip.InterCity _ _ -> True
      Trip.CrossCity _ _ -> True
      Trip.OneWay _ -> False
      Trip.RideShare _ -> False
      Trip.Ambulance _ -> False
      Trip.Delivery _ -> False
      Trip.EasyBooking _ -> False
      Trip.SharedRoute _ -> False
