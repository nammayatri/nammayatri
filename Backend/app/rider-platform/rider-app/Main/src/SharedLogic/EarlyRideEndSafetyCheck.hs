-- | Early ride end safety check. A ride that ends far from its drop may have left the rider short
-- of where they were going, so the rider is asked whether they reached and are safe: the push
-- 'Notification.EARLY_RIDE_END_SAFETY_CHECK', on which the app opens its safety popup. What the
-- rider does from that popup (calling the helpline, raising an SOS) goes through the SOS APIs.
module SharedLogic.EarlyRideEndSafetyCheck
  ( notifyIfRideEndedEarly,
  )
where

import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RiderConfig as DRC
import Domain.Types.Trip (hasSharedRouteTrip)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified Storage.Queries.Transformers.Booking as TBooking
import qualified Tools.Fields as Fields
import qualified Tools.Maps as Maps
import qualified Tools.Notifications as Notify

notifyIfRideEndedEarly ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  DRC.RiderConfig ->
  DPerson.Person ->
  DRB.Booking ->
  DRide.Ride ->
  Maybe LatLong ->
  m ()
notifyIfRideEndedEarly riderConfig person booking ride mbTripEndLocation =
  whenJust mbCheckInputs $ \(threshold, tripEndLocation, dropLocation) -> do
    distanceFromDrop <- getDistanceFromDrop booking tripEndLocation dropLocation
    when (isRideEndedEarly threshold distanceFromDrop) $ do
      logInfo $ "Early ride end safety check: ride " <> ride.id.getId <> " ended " <> show distanceFromDrop.getMeters <> "m from its drop (threshold " <> show threshold.getMeters <> "m), asking the rider"
      Notify.notifyOnEarlyRideEndSafetyCheck person booking ride
  where
    mbCheckInputs = (,,) <$> riderConfig.earlyRideEndSafetyCheckThreshold <*> mbTripEndLocation <*> getExpectedDropLocation booking

getExpectedDropLocation :: DRB.Booking -> Maybe LatLong
getExpectedDropLocation booking
  -- a shared-route seat ends where the run drops it, at its own stop
  | isRoundTrip || not isEligibleForEarlyRideEndCheck || hasSharedRouteTrip booking.tripCategory = Nothing
  | otherwise = TBooking.getToLocation booking.bookingDetails <&> \dropLocation -> LatLong {lat = dropLocation.lat, lon = dropLocation.lon}
  where
    isRoundTrip = booking.roundTrip == Just True
    isEligibleForEarlyRideEndCheck = case booking.bookingDetails of
      DRB.OneWayDetails _ -> True
      DRB.DriverOfferDetails _ -> True
      DRB.OneWaySpecialZoneDetails _ -> True
      DRB.InterCityDetails _ -> True
      DRB.AmbulanceDetails _ -> False
      DRB.MeterRideDetails _ -> True
      DRB.RentalDetails _ -> False
      DRB.EasyBookingDetails _ -> False
      DRB.DeliveryDetails _ -> False

isRideEndedEarly ::
  Meters ->
  Meters ->
  Bool
isRideEndedEarly threshold distanceFromDrop = distanceFromDrop > threshold

getDistanceFromDrop :: ServiceFlow m r => DRB.Booking -> LatLong -> LatLong -> m Meters
getDistanceFromDrop booking tripEndLocation dropLocation = do
  let straightLineDistance = highPrecMetersToMeters $ distanceBetweenInMeters tripEndLocation dropLocation
  roadDistance <-
    withTryCatch "earlyRideEndSafetyCheck:getDistanceViaOSRM" $
      Maps.getDistanceViaOSRM booking.merchantId booking.merchantOperatingCityId (Just booking.id.getId) $
        Maps.GetDistanceReq
          { origin = tripEndLocation,
            destination = dropLocation,
            travelMode = Just Maps.CAR,
            sourceDestinationMapping = Nothing,
            distanceUnit = Meter
          }
  case roadDistance of
    Right response -> pure $ min response.distance straightLineDistance
    Left err -> do
      logError $ "Early ride end safety check: OSRM distance failed for booking " <> booking.id.getId <> ", using the straight-line distance: " <> show err
      pure straightLineDistance
