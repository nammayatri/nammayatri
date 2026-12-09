module SharedLogic.Booking where

import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingStatus as DBooking
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.Journey as DJourney
import qualified Domain.Types.JourneyLeg as Fields
import qualified Domain.Types.Ride as DRide
import Kernel.Beam.Functions (runInReplica)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import qualified SharedLogic.Type as SLT
import qualified Storage.Queries.FareBreakup as QFareBreakup
import qualified Storage.Queries.JourneyLeg as QJL

getJourneyIdFromBooking ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m
  ) =>
  DBooking.Booking ->
  m (Maybe (Id DJourney.Journey))
getJourneyIdFromBooking booking = do
  mbJourneyLeg <- QJL.findByLegSearchId (Just booking.transactionId)
  return $ mbJourneyLeg <&> (.journeyId)

getfareBreakups :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, EncFlow m r, MonadFlow m) => DBooking.Booking -> Maybe DRide.Ride -> m ([DFareBreakup.FareBreakup], [DFareBreakup.FareBreakup])
getfareBreakups booking mRide = do
  case mRide of
    Just ride ->
      if booking.status `elem` [DBooking.COMPLETED, DBooking.CANCELLED]
        then do
          updatedFareBreakups <- SFareBreakupInfo.getFareBreakupsWithFallback ride.id.getId DFareBreakup.RIDE (runInReplica $ QFareBreakup.findAllByEntityIdAndEntityType ride.id.getId DFareBreakup.RIDE)
          estimatedFareBreakups <- SFareBreakupInfo.getFareBreakupsWithFallback booking.id.getId DFareBreakup.BOOKING (runInReplica $ QFareBreakup.findAllByEntityIdAndEntityType booking.id.getId DFareBreakup.BOOKING)
          let fareBreakups = if null updatedFareBreakups then estimatedFareBreakups else updatedFareBreakups
          pure (fareBreakups, estimatedFareBreakups)
        else do
          --------- Need to remove it after fixing the status api polling in frontend ---------
          estimatedFareBreakups <- SFareBreakupInfo.getFareBreakupsWithFallback booking.id.getId DFareBreakup.BOOKING (runInReplica $ QFareBreakup.findAllByEntityIdAndEntityTypeInKV booking.id.getId DFareBreakup.BOOKING)
          pure ([], estimatedFareBreakups)
    Nothing -> do
      estimatedFareBreakups <- SFareBreakupInfo.getFareBreakupsWithFallback booking.id.getId DFareBreakup.BOOKING (runInReplica $ QFareBreakup.findAllByEntityIdAndEntityTypeInKV booking.id.getId DFareBreakup.BOOKING)
      pure ([], estimatedFareBreakups)

-- | Extract ride type from booking details
getRideTypeFromBookingDetails :: DBooking.BookingDetails -> SLT.RideType
getRideTypeFromBookingDetails = \case
  DBooking.OneWayDetails _ -> SLT.NORMAL
  DBooking.RentalDetails _ -> SLT.RENTAL
  DBooking.InterCityDetails _ -> SLT.INTERCITY
  DBooking.AmbulanceDetails _ -> SLT.AMBULANCE
  DBooking.DeliveryDetails _ -> SLT.DELIVERY
  DBooking.MeterRideDetails _ -> SLT.METER_RIDE
  DBooking.DriverOfferDetails _ -> SLT.NORMAL
  DBooking.OneWaySpecialZoneDetails _ -> SLT.NORMAL
  -- RideType is a closed enum with no EasyBooking value; reuse RENTAL since
  -- EasyBooking is structurally the same shape (destination-less, quote-based)
  -- as Rental, consistent with every other closed-enum site in this change.
  DBooking.EasyBookingDetails _ -> SLT.RENTAL
  -- a seat on a shared-route run is a one-way leg for the rider
  DBooking.SharedRouteDetails _ -> SLT.NORMAL

-- | Check if booking matches any of the specified ride types
matchesRideType :: [SLT.RideType] -> DBooking.Booking -> Bool
matchesRideType types booking =
  let bookingRideType = getRideTypeFromBookingDetails booking.bookingDetails
   in bookingRideType `elem` types

-- | Check if booking matches any of the specified billing categories
matchesBillingCategory :: [SLT.BillingCategory] -> DBooking.Booking -> Bool
matchesBillingCategory categories booking =
  let bookingCategory = booking.billingCategory
   in bookingCategory `elem` categories
