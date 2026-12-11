{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Rescheduling a scheduled ride to a new pickup time.
--
-- The app reschedules through the normal search -> confirm calls (static quotes only), marking the
-- search with the booking it replaces ('DSearchReq.rescheduledFromBookingId'):
--
--   * search      -> 'withRescheduledBookingTrip' (the trip is the booking's; only the time is the
--                    app's), then 'validateRescheduleSearch' (fail early, before showing a price)
--   * confirm     -> 'validateRescheduleAccept' and 'acquireRescheduleLock'; the new booking goes
--                    through the active-booking check as a replacement and takes the old booking's
--                    deposit amount ('forReplacementOf')
--   * on_confirm  -> 'completeRescheduleOnConfirm': the old booking is retired the way a reallocation
--                    retires one ('SharedLogic.BookingDeposit.retireReplacedBooking'), ending RESCHEDULED. No cancel goes
--                    to the BPP: it closes its copy of the old booking itself at its confirm.
--
-- Until the replacement is confirmed the old booking is untouched, so backing out at any point
-- before that leaves the rider's ride as it was.
module SharedLogic.Reschedule
  ( findActiveRescheduleSource,
    isRescheduleOf,
    withRescheduledBookingTrip,
    validateRescheduleSearch,
    validateRescheduleAccept,
    acquireRescheduleLock,
    releaseRescheduleLock,
    ensureNotBeingRescheduled,
    forReplacementOf,
    completeRescheduleOnConfirm,
  )
where

import Control.Applicative ((<|>))
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingStatus as DBS
import qualified Domain.Types.Location as Fields
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as Fields
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.SearchRequest as DSearchReq
import qualified Domain.Types.ServiceTierType as DST
import qualified Domain.Types.Trip as Trip
import Environment
import Kernel.External.Maps (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.BookingDeposit as BookingDeposit
import qualified SharedLogic.Payment as SPayment
import SharedLogic.Search (InterCitySearchReq (..), OneWaySearchReq (..), RentalSearchReq (..), SearchReq (..), SearchReqLocation (..))
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequest as QSearchRequest
import Tools.Error

-- | Held for the old booking (the reschedule search's id is the value) from confirm until the
-- replacement is confirmed or fails, so two reschedules of the same booking cannot run at once.
rescheduleLockKey :: Id DRB.Booking -> Text
rescheduleLockKey bookingId = "Customer:Reschedule:BookingId-" <> bookingId.getId

rescheduleLockExpirySeconds :: Int
rescheduleLockExpirySeconds = 60

-- | Set by a reschedule's confirm, keyed by its search (the new booking's transactionId): the
-- booking it replaces. on_confirm reads only this, so other bookings pay one Redis read and no DB
-- read; a failed confirm frees the lock through it.
replacementKey :: Id DSearchReq.SearchRequest -> Text
replacementKey searchRequestId = "Customer:Reschedule:Replaces:SearchId-" <> searchRequestId.getId

-- | The booking this search reschedules, while it is still live.
findActiveRescheduleSource ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  DSearchReq.SearchRequest ->
  m (Maybe DRB.Booking)
findActiveRescheduleSource searchRequest =
  case searchRequest.rescheduledFromBookingId of
    Nothing -> pure Nothing
    Just oldBookingId -> do
      mbOldBooking <- QRB.findById (Id oldBookingId)
      pure $ mfilter (\b -> b.status `notElem` DRB.terminalBookingStatus) mbOldBooking

-- | Whether this search reschedules that booking: the search's active-booking check must let
-- it through (confirm passes the old booking as a replacement instead).
isRescheduleOf :: DSearchReq.SearchRequest -> DRB.Booking -> Bool
isRescheduleOf searchRequest booking = searchRequest.rescheduledFromBookingId == Just booking.id.getId

-- | A reschedule moves only the pickup time: the search's trip is replaced by the rider's own
-- booking's (pickup, stops, drop, rental package, round trip with its return moved by as much as
-- the pickup), whatever the app sent, and that booking is returned with it. Any other search is
-- returned unchanged.
withRescheduledBookingTrip ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DP.Person ->
  SearchReq ->
  m (SearchReq, Maybe DRB.Booking)
withRescheduledBookingTrip personId req = case req of
  OneWaySearch OneWaySearchReq {..} | Just oldBookingId <- rescheduledFromBookingId -> do
    oldBooking <- findRidersBooking oldBookingId
    -- A cross-city booking loads as DriverOfferDetails; whether it may move is eligibility's call.
    let oneWay details =
          pure . (,Just oldBooking) $
            OneWaySearch
              OneWaySearchReq
                { origin = toSearchLocation oldBooking.fromLocation,
                  destination = Just (toSearchLocation details.toLocation),
                  stops = Just (toSearchLocation <$> details.stops),
                  ..
                }
    case oldBooking.bookingDetails of
      DRB.OneWayDetails details -> oneWay details
      DRB.DriverOfferDetails details -> oneWay details
      _ -> throwError $ RescheduleTripMismatch "trip type"
  RentalSearch RentalSearchReq {..} | Just oldBookingId <- rescheduledFromBookingId -> do
    oldBooking <- findRidersBooking oldBookingId
    case oldBooking.bookingDetails of
      DRB.RentalDetails details ->
        pure . (,Just oldBooking) $
          RentalSearch
            RentalSearchReq
              { origin = toSearchLocation oldBooking.fromLocation,
                stops = Just (toSearchLocation <$> (details.stops <> maybeToList details.stopLocation)),
                estimatedRentalDuration = fromMaybe estimatedRentalDuration oldBooking.estimatedDuration,
                estimatedRentalDistance = maybe estimatedRentalDistance distanceToMeters oldBooking.estimatedDistance,
                ..
              }
      _ -> throwError $ RescheduleTripMismatch "trip type"
  InterCitySearch InterCitySearchReq {..} | Just oldBookingId <- rescheduledFromBookingId -> do
    oldBooking <- findRidersBooking oldBookingId
    case oldBooking.bookingDetails of
      DRB.InterCityDetails details ->
        -- The search's stops end with its drop.
        pure . (,Just oldBooking) $
          InterCitySearch
            InterCitySearchReq
              { origin = toSearchLocation oldBooking.fromLocation,
                stops = Just (toSearchLocation <$> (details.stops <> [details.toLocation])),
                roundTrip = fromMaybe False oldBooking.roundTrip,
                returnTime = addUTCTime (diffUTCTime startTime oldBooking.startTime) <$> oldBooking.returnTime,
                ..
              }
      _ -> throwError $ RescheduleTripMismatch "trip type"
  _ -> pure (req, Nothing)
  where
    findRidersBooking oldBookingId = do
      oldBooking <- QRB.findById oldBookingId >>= fromMaybeM (RescheduleBookingNotFound oldBookingId.getId)
      unless (oldBooking.riderId == personId) $ throwError (RescheduleBookingNotFound oldBookingId.getId)
      pure oldBooking
    toSearchLocation :: Fields.Location -> SearchReqLocation
    toSearchLocation loc = SearchReqLocation {gps = LatLong loc.lat loc.lon, address = loc.address}

-- | At search: fail before any price is shown if the booking cannot move to this time. Returns the
-- old booking's BPP booking id, sent on search so the BPP can retire its copy at confirm.
validateRescheduleSearch ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DP.Person ->
  DM.Merchant ->
  DRB.Booking ->
  UTCTime ->
  m (Maybe Text)
validateRescheduleSearch personId merchant oldBooking newStartTime = do
  validateEligibility personId merchant oldBooking newStartTime
  pure $ (.getId) <$> oldBooking.bppBookingId

-- | At accept time (confirm): the authoritative check, since the rider may have waited on the
-- price screen. Validation only; the lock is 'acquireRescheduleLock'.
validateRescheduleAccept ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DP.Person ->
  DM.Merchant ->
  DSearchReq.SearchRequest ->
  DRB.Booking ->
  Text ->
  DST.ServiceTierType ->
  Maybe Trip.TripCategory ->
  m ()
validateRescheduleAccept personId merchant searchRequest oldBooking newProviderId newServiceTier mbNewTripCategory = do
  -- The caller, not the search's rider: confirm re-points a search to whoever confirms it.
  validateEligibility personId merchant oldBooking searchRequest.startTime
  unless (newProviderId == oldBooking.providerId) $
    throwError $ RescheduleTripMismatch "provider"
  unless (newServiceTier == oldBooking.vehicleServiceTierType) $
    throwError $ RescheduleTripMismatch "vehicle tier"
  unless (maybe False (isSameReschedulableTrip oldBooking) mbNewTripCategory) $
    throwError $ RescheduleTripMismatch "trip type"

-- | Take the old booking for this reschedule search, until its replacement is confirmed or fails.
acquireRescheduleLock :: (MonadFlow m, CacheFlow m r) => DSearchReq.SearchRequest -> DRB.Booking -> m ()
acquireRescheduleLock searchRequest oldBooking = do
  acquired <- Redis.setNxExpire (rescheduleLockKey oldBooking.id) rescheduleLockExpirySeconds searchRequest.id.getId
  unless acquired $ do
    -- The same search confirming again (a retried confirm) keeps its own lock.
    holder <- Redis.safeGet @Text (rescheduleLockKey oldBooking.id)
    unless (holder == Just searchRequest.id.getId) $ throwError RescheduleInProgress
  -- Kept until the old pickup at most: on_confirm normally arrives within seconds.
  now <- getCurrentTime
  let ttl = max 3600 (ceiling (diffUTCTime oldBooking.startTime now)) :: Int
  Redis.setExp (replacementKey searchRequest.id) oldBooking.id.getId ttl

-- | Free the old booking for another reschedule after this search's confirm failed. Redis only.
releaseRescheduleLock :: (MonadFlow m, CacheFlow m r) => Id DSearchReq.SearchRequest -> m ()
releaseRescheduleLock searchRequestId = do
  mbOldBookingId <- Redis.safeGet @Text (replacementKey searchRequestId)
  whenJust mbOldBookingId $ \oldBookingId -> do
    let key = rescheduleLockKey (Id oldBookingId)
    holder <- Redis.safeGet @Text key
    when (holder == Just searchRequestId.getId) $ Redis.del key
    Redis.del (replacementKey searchRequestId)

-- | The rider cannot cancel a scheduled booking while its reschedule is being confirmed (from the
-- new booking's confirm until its on_confirm, a few seconds): it is about to be retired and its
-- deposit moved to the replacement. One Redis read, for scheduled bookings only.
ensureNotBeingRescheduled :: (MonadFlow m, CacheFlow m r) => DRB.Booking -> m ()
ensureNotBeingRescheduled booking =
  when booking.isScheduled $ do
    holder <- Redis.safeGet @Text (rescheduleLockKey booking.id)
    when (isJust holder) $ throwError RescheduleInProgress

-- | The replacement booking, as confirm built it: it keeps the old booking's deposit amount (moved
-- with its hold at on_confirm, never collected again) and, unless the rider picked another, its offer.
forReplacementOf :: DRB.Booking -> DRB.Booking -> DRB.Booking
forReplacementOf oldBooking newBooking =
  newBooking
    { DRB.bookingDepositAmount = oldBooking.bookingDepositAmount,
      DRB.selectedOfferId = newBooking.selectedOfferId <|> oldBooking.selectedOfferId
    }

-- | On the new booking's on_confirm: retire the booking it replaces as RESCHEDULED, moving its
-- deposit. Only a booking a reschedule confirm marked does any work (one Redis read otherwise).
-- The old booking is never cancelled, so the rider gets no cancellation push. A failure is retried;
-- if it keeps failing the old booking is left live and flagged for a manual fix.
completeRescheduleOnConfirm :: DRB.Booking -> Flow ()
completeRescheduleOnConfirm newBooking = do
  let searchRequestId = Id newBooking.transactionId
  mbOldBookingId <- Redis.safeGet @Text (replacementKey searchRequestId)
  whenJust mbOldBookingId $ \oldBookingIdText -> do
    res <- retrying (3 :: Int) $ do
      oldBooking <- QRB.findById (Id oldBookingIdText) >>= fromMaybeM (BookingDoesNotExist oldBookingIdText)
      -- Safe to run again: an old booking already retired is left as it is.
      unless (oldBooking.status `elem` DRB.terminalBookingStatus) $ do
        mbRide <- QRide.findActiveByRBId oldBooking.id
        QBPL.makeAllInactiveByBookingId oldBooking.id
        BookingDeposit.retireReplacedBooking BookingDeposit.DepositMustMove DBS.RESCHEDULED oldBooking newBooking ((.id) <$> mbRide)
        whenJust mbRide $ \ride ->
          fork "reschedule: cancel old ride's payment intent" $
            void $ SPayment.cancelPaymentIntent oldBooking.merchantId oldBooking.merchantOperatingCityId oldBooking.paymentMode ride.id
        logInfo $ "Reschedule: booking " <> oldBooking.id.getId <> " replaced by " <> newBooking.id.getId
    case res of
      Right () -> releaseRescheduleLock searchRequestId
      Left err ->
        -- The BPP already closed its copy: keep the marker and lock so nothing reschedules it again.
        logError $ "RESCHEDULE_CLOSE_FAILED: booking " <> oldBookingIdText <> " could not be retired for its replacement " <> newBooking.id.getId <> ": " <> show err
  where
    retrying :: Int -> Flow () -> Flow (Either SomeException ())
    retrying attemptsLeft action = do
      res <- withTryCatch "reschedule:completeRescheduleOnConfirm" action
      case res of
        Left _ | attemptsLeft > 1 -> threadDelay 2000000 >> retrying (attemptsLeft - 1) action
        _ -> pure res

-- | Rules shared by search and accept. The checks on the booking itself come first; the ones that
-- read the cache or the DB last.
--
--   * own, scheduled, live booking of a reschedulable ride type
--   * the old pickup is more than scheduleRideBufferTime away
--   * the new pickup is still a scheduled ride: more than scheduleRideBufferTime away
--     (same strict rule Confirm uses to mark a booking scheduled)
--   * on a value-add BPP (the BPP closes its copy of the old booking when the replacement is
--     confirmed), not a RESERVE search, and the ride has not started (with or without a driver)
validateEligibility ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DP.Person ->
  DM.Merchant ->
  DRB.Booking ->
  UTCTime ->
  m ()
validateEligibility personId merchant oldBooking newStartTime = do
  -- Someone else's booking answers exactly like a missing one.
  unless (oldBooking.riderId == personId) $ throwError (RescheduleBookingNotFound oldBooking.id.getId)
  unless oldBooking.isScheduled $ throwError RescheduleNotScheduledBooking
  unless (oldBooking.status `elem` [DBS.NEW, DBS.CONFIRMED, DBS.AWAITING_REASSIGNMENT, DBS.TRIP_ASSIGNED]) $
    throwError $ RescheduleBookingNotActive (show oldBooking.status)
  unless (isReschedulableBooking oldBooking) $ throwError RescheduleNotSupportedForTripType
  now <- getCurrentTime
  let buffer = merchant.scheduleRideBufferTime
  unless (now < addUTCTime (negate buffer) oldBooking.startTime) $ throwError RescheduleNotAllowedInWindow
  unless (addUTCTime buffer now < newStartTime) $ throwError RescheduleTimeTooSoon
  isValueAddNP <- CQVAN.isValueAddNP oldBooking.providerId
  unless isValueAddNP $ throwError RescheduleNotSupportedForTripType
  -- NY Regular subscription rides are booked through RESERVE searches; they are out of scope.
  mbOldSearchRequest <- QSearchRequest.findById (Id oldBooking.transactionId)
  when ((mbOldSearchRequest >>= (.searchMode)) == Just DSearchReq.RESERVE) $
    throwError RescheduleNotSupportedForTripType
  mbRide <- QRide.findActiveByRBId oldBooking.id
  whenJust mbRide $ \ride ->
    unless (ride.status `elem` [DRide.NEW, DRide.UPCOMING]) $
      throwError $ RescheduleBookingNotActive (show ride.status)

-- | The ride types a reschedule can move, all as static quotes: one-way (the BPP offers
-- OneWayOnDemandStaticOffer for scheduled one-way searches), rental, intercity, intercity rental
-- and fixed-price cross city. Driver offers are out: their select would have to give the old
-- booking up before a replacement exists.
isReschedulable :: Trip.TripCategory -> Bool
isReschedulable = \case
  Trip.OneWay Trip.OneWayOnDemandStaticOffer -> True
  Trip.Rental _ -> True
  Trip.InterCity _ _ -> True
  Trip.IntercityRental _ _ -> True
  crossCity@(Trip.CrossCity _ _) -> not (Trip.isDynamicOfferTrip crossCity)
  _ -> False

-- | A booking from before trip categories is judged by its details.
isReschedulableBooking :: DRB.Booking -> Bool
isReschedulableBooking booking = case booking.tripCategory of
  Just tripCategory -> isReschedulable tripCategory
  Nothing -> case booking.bookingDetails of
    DRB.RentalDetails _ -> True
    DRB.InterCityDetails _ -> True
    DRB.OneWayDetails _ -> True
    _ -> False

-- | The new quote is the same reschedulable ride type as the old booking.
isSameReschedulableTrip :: DRB.Booking -> Trip.TripCategory -> Bool
isSameReschedulableTrip oldBooking newTripCategory =
  isReschedulable newTripCategory && case oldBooking.tripCategory of
    Just oldTripCategory -> isReschedulable oldTripCategory && sameType oldTripCategory newTripCategory
    Nothing -> case (oldBooking.bookingDetails, newTripCategory) of
      (DRB.RentalDetails _, Trip.Rental _) -> True
      (DRB.InterCityDetails _, Trip.InterCity _ _) -> True
      (DRB.OneWayDetails _, Trip.OneWay _) -> True
      _ -> False
  where
    sameType old new = case (old, new) of
      (Trip.OneWay _, Trip.OneWay _) -> True
      (Trip.Rental _, Trip.Rental _) -> True
      (Trip.InterCity _ _, Trip.InterCity _ _) -> True
      (Trip.IntercityRental _ _, Trip.IntercityRental _ _) -> True
      (Trip.CrossCity _ _, Trip.CrossCity _ _) -> True
      _ -> False
