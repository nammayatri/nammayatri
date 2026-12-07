{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | What a shared ride-hailing run does with its passengers (see "SharedLogic.RideRun"): attaching them after the driver
-- accepts, applying the run's BPP events to the passengers they concern, and a passenger leaving before boarding.
-- The anchor itself always goes through the normal handlers; everything here runs after them and only on passengers.
module SharedLogic.RideRun.Flow
  ( attachPassengers,
    listPassengers,
    passengerPhone,
    passengerLeave,
    confirmPickup,
    onRunActivated,
    onRunStarted,
    onRunCompleted,
    onRunCancelled,
    onRunDriverArrivedAtPickup,
    onRunNewMessage,
    onRunSafetyAlert,
    onRunStopArrived,
    onRunStopDeparted,
    safely,
  )
where

import qualified API.Types.UI.RideRunInternal as API
import qualified Beckn.ACL.Cancel as CancelACL
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import Control.Applicative ((<|>))
import qualified Data.Text as T
import qualified Domain.Action.Beckn.Common as Common
import qualified Domain.Action.UI.Cancel as DCancel
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.CancellationReason as DCR
import qualified Domain.Types.Location as DL
import Domain.Types.LocationAddress (LocationAddress (..))
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import Environment
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import SharedLogic.RideRun
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideExtra as QERide
import qualified Tools.Notifications as Notify

-- | A passenger fan-out must never fail the anchor's own processing (or the driver's stop call that triggered it).
safely :: Text -> Flow () -> Flow ()
safely tag action =
  withTryCatch ("rideRun:" <> tag) action >>= \case
    Left err -> logError $ "Ride run " <> tag <> " failed: " <> show err
    Right () -> pure ()

------------------------------------------------------------------------------------------------------------------------
-- Attaching passengers

-- | Gives each passenger their own booking + ride on the anchor's run. The run must have a driver already (the anchor's
-- booking is TRIP_ASSIGNED). A passenger already on the run is not attached twice.
attachPassengers :: Id DRB.Booking -> API.AttachRunPassengersReq -> Flow API.AttachRunPassengersRes
attachPassengers anchorBookingId req = do
  anchorBooking <- QRB.findById anchorBookingId >>= fromMaybeM (BookingDoesNotExist anchorBookingId.getId)
  when (isNothing anchorBooking.bppBookingId) $ throwError (InvalidRequest "The anchor booking has no BPP booking yet")
  unless (anchorBooking.status == DRB.TRIP_ASSIGNED) $ throwError (BookingInvalidStatus $ "The run needs a driver first: " <> show anchorBooking.status)
  anchorRide <- QRide.findActiveByRBId anchorBooking.id >>= fromMaybeM (RideDoesNotExist $ "bookingId: " <> anchorBooking.id.getId)
  -- a scheduled run can take its passengers as soon as the driver accepts (anchor ride UPCOMING), before activation
  unless (anchorRide.status `elem` [DRide.NEW, DRide.INPROGRESS] || (anchorBooking.isScheduled && anchorRide.status == DRide.UPCOMING)) $
    throwError (RideInvalidStatus $ show anchorRide.status)
  when (null req.passengers) $ throwError (InvalidRequest "No passengers to attach")
  existing <- maybe [] activePassengers <$> loadRun anchorRide.bppRideId
  let alreadyOn = map (.booking.riderId.getId) existing
      fareShare = splitFare anchorBooking.estimatedFare (length existing + length req.passengers)
  bookingIds <- forM req.passengers $ \p ->
    if p.personId `elem` alreadyOn
      then do
        logInfo $ "Ride run " <> anchorRide.bppRideId.getId <> ": passenger " <> p.personId <> " is already on it"
        pure Nothing
      else Just <$> attachOne anchorBooking anchorRide fareShare p
  pushPassengers anchorRide.bppRideId
  pure API.AttachRunPassengersRes {bookingIds = map (.getId) (catMaybes bookingIds), bppRideId = anchorRide.bppRideId.getId}

-- | Each passenger is shown an equal share of the run's fare (payment is out of scope for now).
splitFare :: Price -> Int -> Price
splitFare price n
  | n <= 1 = price
  | otherwise = let share = price.amount / fromIntegral n in price {amount = share, amountInt = round share}

attachOne :: DRB.Booking -> DRide.Ride -> Price -> API.AttachRunPassenger -> Flow (Id DRB.Booking)
attachOne anchorBooking anchorRide fareShare p = do
  person <- QP.findById (Id p.personId) >>= fromMaybeM (PersonDoesNotExist p.personId)
  unless (person.merchantId == anchorBooking.merchantId) $ throwError (InvalidRequest $ "Person " <> p.personId <> " belongs to another merchant")
  now <- getCurrentTime
  pickup <- buildLocation anchorBooking now p.pickup
  dropLoc <- buildLocation anchorBooking now p.drop
  bookingId <- generateGUID
  transactionId <- generateGUID
  rideId <- generateGUID
  rideShortId <- generateShortId
  let distance = convertHighPrecMetersToDistance anchorBooking.distanceUnit $ distanceBetweenInMeters (LatLong pickup.lat pickup.lon) (LatLong dropLoc.lat dropLoc.lon)
      booking =
        anchorBooking
          { DRB.id = bookingId,
            DRB.riderId = person.id,
            -- the anchor alone holds the BPP booking id: Beckn messages for the run must land on one booking
            DRB.bppBookingId = Nothing,
            -- findByTransactionId (ride assignment, status fallbacks) must keep finding the anchor
            DRB.transactionId = transactionId,
            DRB.fromLocation = pickup,
            DRB.initialPickupLocation = pickup,
            DRB.bookingDetails = DRB.OneWayDetails DRB.OneWayBookingDetails {distance, isUpgradedToCab = Nothing, stops = [], toLocation = dropLoc},
            DRB.estimatedDistance = Just distance,
            DRB.estimatedFare = fareShare,
            DRB.estimatedTotalFare = fareShare,
            DRB.hasStops = Just False,
            DRB.status = DRB.TRIP_ASSIGNED,
            DRB.numberOfPassengers = Just 1,
            DRB.recentLocationId = Nothing,
            DRB.paymentStatus = Nothing,
            DRB.supersededByBookingId = Nothing,
            -- a passenger follows the anchor: on a scheduled run they hold a scheduled booking for the same time
            DRB.isScheduled = anchorBooking.isScheduled,
            -- their own pickup time when the run says it (a corporate employee's stop_time), else the run's
            DRB.startTime = fromMaybe anchorBooking.startTime p.pickupTime,
            DRB.createdAt = now,
            DRB.updatedAt = now
          }
      ride =
        anchorRide
          { DRide.id = rideId,
            DRide.bookingId = bookingId,
            DRide.shortId = rideShortId,
            DRide.fromLocation = pickup,
            DRide.toLocation = Just dropLoc,
            DRide.stops = [],
            DRide.hasStops = Just False,
            -- the driver starts the run without anyone's OTP; this also keeps the OTP off the passenger's screen
            DRide.enableOtpLessRide = Just True,
            -- boarding is per passenger: at the run start for those picked up there, at their stop for the others
            -- UPCOMING until the driver activates the scheduled run (onRunActivated), NEW otherwise
            DRide.status = passengerStatus,
            DRide.rideStartTime = Nothing,
            DRide.rideEndTime = Nothing,
            DRide.driverArrivalTime = Nothing,
            DRide.driverArrivalStatus = Nothing,
            DRide.fare = Nothing,
            DRide.totalFare = Nothing,
            DRide.rideRating = Nothing,
            DRide.sosId = Nothing,
            DRide.createdAt = now,
            DRide.updatedAt = now
          }
  QRB.createBooking booking
  QRide.createRide ride
  QRB.addActiveBookingAvailableInCache person.id booking.id
  QPFS.clearCache person.id
  logInfo $ "Ride run " <> anchorRide.bppRideId.getId <> ": attached passenger " <> person.id.getId <> " as booking " <> bookingId.getId
  safely "notify assigned" $
    if passengerStatus == DRide.UPCOMING
      then Notify.notifyOnScheduledRideAccepted booking ride
      else Notify.notifyOnRideAssigned booking ride
  pure bookingId
  where
    passengerStatus = if anchorRide.status == DRide.UPCOMING then DRide.UPCOMING else DRide.NEW

buildLocation :: DRB.Booking -> UTCTime -> API.RideRunPoint -> Flow DL.Location
buildLocation anchorBooking now point = do
  locId <- generateGUID
  pure
    DL.Location
      { id = locId,
        lat = point.lat,
        lon = point.lon,
        address = emptyAddress {area = Just point.address, title = Just point.address},
        createdAt = now,
        updatedAt = now,
        merchantId = Just anchorBooking.merchantId,
        merchantOperatingCityId = Just anchorBooking.merchantOperatingCityId
      }
  where
    emptyAddress = LocationAddress Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

------------------------------------------------------------------------------------------------------------------------
-- Reading the run

-- | Every passenger of the run (dropped and cancelled ones included, so the driver sees who left), never the anchor.
listPassengers :: Id DRide.BPPRide -> Flow [API.RideRunPassenger]
listPassengers bppRideId = loadRun bppRideId >>= maybe (pure []) passengerEntries

-- | Sends the run's passengers as they are now to the BPP, which keeps them for the driver's ride screen (so the
-- driver's polls never call back here). Called after every change to a passenger: attached, activated, boarded,
-- dropped, left. Read fresh, after the change. A failed push is logged and never fails the change itself.
pushPassengers :: Id DRide.BPPRide -> Flow ()
pushPassengers bppRideId = safely "push passengers" $ do
  asOf <- getCurrentTime
  loadRun bppRideId >>= \case
    Nothing -> pure ()
    Just run -> do
      passengers <- passengerEntries run
      let merchantId = run.anchor.booking.merchantId
      merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
      void . withShortRetry $
        CallBPPInternal.rideRunPushPassengers merchant.driverOfferApiKey merchant.driverOfferBaseUrl bppRideId.getId CallBPPInternal.RideRunPassengersPush {asOf, passengers}

passengerEntries :: Run -> Flow [API.RideRunPassenger]
passengerEntries run =
  forM run.passengers $ \m -> do
    mbPerson <- QP.findById m.booking.riderId
    mbMobileNumber <- join <$> forM mbPerson (\person -> mapM decrypt person.mobileNumber)
    let dropLoc = m.ride.toLocation
    pure
      API.RideRunPassenger
        { bookingId = m.booking.id.getId,
          rideId = m.ride.id.getId,
          personId = m.booking.riderId.getId,
          name = maybe "Passenger" personName mbPerson,
          bookingStatus = m.booking.status,
          rideStatus = m.ride.status,
          pickupLat = m.booking.fromLocation.lat,
          pickupLon = m.booking.fromLocation.lon,
          pickupAddress = addressText m.booking.fromLocation,
          dropLat = maybe 0 (.lat) dropLoc,
          dropLon = maybe 0 (.lon) dropLoc,
          dropAddress = maybe "" addressText dropLoc,
          maskedMobileNumber = maskMobileNumber <$> mbMobileNumber
        }

-- | A run passenger's number, for the driver platform to bridge the driver's call to them. Only someone riding this
-- run can be called, and not once they have left it.
passengerPhone :: Id DRide.BPPRide -> Id DRB.Booking -> Flow API.RideRunPassengerPhone
passengerPhone bppRideId bookingId = do
  run <- loadRun bppRideId >>= fromMaybeM (RideDoesNotExist bppRideId.getId)
  member <- find (\m -> m.booking.id == bookingId) run.passengers & fromMaybeM (InvalidRequest $ "Booking " <> bookingId.getId <> " is not a passenger of this run")
  when (member.booking.status == DRB.CANCELLED || member.ride.status == DRide.CANCELLED) $
    throwError (BookingInvalidStatus $ show member.booking.status)
  person <- QP.findById member.booking.riderId >>= fromMaybeM (PersonNotFound member.booking.riderId.getId)
  mobileNumber <- mapM decrypt person.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
  pure API.RideRunPassengerPhone {mobileNumber, mobileCountryCode = fromMaybe "+91" person.mobileCountryCode}

-- | All but the last 4 digits hidden: "9876504321" -> "******4321".
maskMobileNumber :: Text -> Text
maskMobileNumber number = T.replicate (T.length number - 4) "*" <> T.takeEnd 4 number

personName :: DP.Person -> Text
personName person = case catMaybes [person.firstName, person.lastName] of
  [] -> "Passenger"
  parts -> T.unwords parts

addressText :: DL.Location -> Text
addressText loc = fromMaybe "" $ loc.address.title <|> loc.address.area <|> loc.address.street <|> loc.address.building

------------------------------------------------------------------------------------------------------------------------
-- A passenger leaving

-- | A passenger leaves before boarding: their booking + ride are cancelled here only (a Beckn cancel would carry the
-- anchor's BPP booking and cancel the run for everyone). The BPP skips the stops nobody else needs; when the last
-- passenger leaves, the run itself is cancelled with a real Beckn cancel on the anchor.
passengerLeave :: DRB.Booking -> DBCR.CancellationSource -> Flow ()
passengerLeave booking source = leaveRun booking source >>= pushPassengers

-- | 'passengerLeave' without telling the BPP the new list: the caller does, once for all its changes. Gives the run.
leaveRun :: DRB.Booking -> DBCR.CancellationSource -> Flow (Id DRide.BPPRide)
leaveRun booking source = do
  run <- loadRunForBooking booking >>= fromMaybeM (InvalidRequest $ "Booking " <> booking.id.getId <> " is not a passenger of a ride run")
  member <- find (\m -> m.booking.id == booking.id) run.passengers & fromMaybeM (InvalidRequest "The anchor booking cannot leave its own run")
  when (member.booking.status `elem` [DRB.CANCELLED, DRB.COMPLETED]) $ throwError (BookingInvalidStatus $ show member.booking.status)
  -- an early drop-off after boarding is not designed yet
  when (member.ride.status == DRide.INPROGRESS) $ throwError (RideInvalidStatus "The passenger has already boarded")
  Common.cancellationTransaction member.booking (Just member.ride) source Nothing Nothing Nothing Nothing Nothing False False (PaymentCharge.settlementFromTags Nothing)
  let remaining = filter (\m -> m.booking.id /= booking.id) (activePassengers run)
      bppRideId = run.anchor.ride.bppRideId
  bppRideId
    <$ if null remaining
      then do
        logInfo $ "Ride run " <> bppRideId.getId <> ": the last passenger left, cancelling the run"
        cancelRun run
      else do
        let unused point = not (any (\m -> boardsAt point m || alightsAt point m) remaining)
            points = filter unused (passengerPickup member : maybeToList (passengerDrop member))
        unless (null points) $ do
          merchant <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantNotFound booking.merchantId.getId)
          void $ CallBPPInternal.rideRunSkipStops merchant.driverOfferApiKey merchant.driverOfferBaseUrl bppRideId.getId (CallBPPInternal.RideRunSkipStopsReq points)

-- | The driver confirmed a pickup (at the run's start or when departing a stop). Ticked passengers go on board now
-- instead of waiting for the start/depart rule to guess it; unticked ones did not show up and leave the run as
-- cancelled by the driver, which also skips their now-unused stops (or cancels the run if nobody is left). The app
-- sends this before the start/depart call, so the automatic boarding on start/depart only catches anyone not listed.
confirmPickup :: Id DRide.BPPRide -> [Text] -> [Text] -> Flow ()
confirmPickup bppRideId boardedIds noShowIds = do
  run <- loadRun bppRideId >>= fromMaybeM (InvalidRequest $ "Ride " <> bppRideId.getId <> " is not a ride run")
  let waiting ids = filter (\m -> m.booking.id.getId `elem` ids && m.ride.status == DRide.NEW) (activePassengers run)
  forM_ (waiting boardedIds) $ \m -> safely "confirm board" (markBoarded m)
  forM_ (waiting noShowIds) $ \m -> do
    logInfo $ "Ride run " <> bppRideId.getId <> ": passenger " <> m.booking.riderId.getId <> " did not show up"
    safely "no show" (void $ leaveRun m.booking DBCR.ByDriver)
  pushPassengers bppRideId

-- | A real Beckn cancel on the anchor: the BPP cancels the run, and its on_cancel comes back to the anchor.
cancelRun :: Run -> Flow ()
cancelRun run = do
  let anchor = run.anchor
  dCancelRes <- DCancel.cancel anchor.booking (Just anchor.ride) cancelReq DBCR.ByUser
  void . withShortRetry $ CallBPP.cancelV2 anchor.booking.merchantId dCancelRes.bppUrl =<< CancelACL.buildCancelReqV2 dCancelRes Nothing
  where
    cancelReq =
      DCancel.CancelReq
        { reasonCode = DCR.CancellationReasonCode "ALL_PASSENGERS_LEFT",
          reasonStage = DCR.OnAssign,
          additionalInfo = Just "Every passenger of the shared run left",
          reallocate = Just False,
          blockOnCancellationRate = Nothing,
          abortPaytmEdc = Nothing
        }

------------------------------------------------------------------------------------------------------------------------
-- The run's BPP events, applied to its passengers

runOf :: Id DRide.BPPRide -> (Run -> Flow ()) -> Flow ()
runOf bppRideId f = loadRun bppRideId >>= maybe (pure ()) f

-- | 'runOf' for an event that changes passengers the driver sees (their ride status): the BPP gets the new list after.
-- A ride that is not a run is read once, as with 'runOf'.
runOfThenPush :: Id DRide.BPPRide -> (Run -> Flow ()) -> Flow ()
runOfThenPush bppRideId f = loadRun bppRideId >>= maybe (pure ()) (\run -> f run >> pushPassengers bppRideId)

runPickup :: Run -> LatLong
runPickup run = passengerPickup run.anchor

-- | The driver activated a scheduled run at its pickup: the anchor went UPCOMING -> NEW in the normal handler, so every
-- passenger still waiting for the run does the same and gets the "driver assigned" push. A no-op for any ride that is
-- not a run, and for passengers already NEW (a non-scheduled run, or a replayed activation).
onRunActivated :: Id DRide.BPPRide -> Flow ()
onRunActivated bppRideId = runOfThenPush bppRideId $ \run ->
  forM_ (filter (\m -> m.ride.status == DRide.UPCOMING) (activePassengers run)) $ \m -> safely "activate" $ do
    QERide.updateStatus m.ride.id DRide.NEW
    QPFS.clearCache m.booking.riderId
    safely "notify activated" $ Notify.notifyOnRideAssigned m.booking m.ride {DRide.status = DRide.NEW}

-- | The run started at its pickup: whoever boards there is now on board.
onRunStarted :: Id DRide.BPPRide -> Flow ()
onRunStarted bppRideId = runOfThenPush bppRideId $ \run ->
  forM_ (filter (boardsAt (runPickup run)) (activePassengers run)) markBoarded

-- | The run ended: everyone still on it is dropped.
onRunCompleted :: Id DRide.BPPRide -> Flow ()
onRunCompleted bppRideId = runOf bppRideId $ \run ->
  forM_ (activePassengers run) $ \m -> safely "complete" (completePassenger m)

-- | The BPP (or the driver) cancelled the run: every passenger still on it is cancelled with the same source.
onRunCancelled :: Id DRide.BPPRide -> DBCR.CancellationSource -> Flow ()
onRunCancelled bppRideId source = runOf bppRideId $ \run ->
  forM_ (activePassengers run) $ \m ->
    safely "cancel" $ Common.cancellationTransaction m.booking (Just m.ride) source Nothing Nothing Nothing Nothing Nothing False False (PaymentCharge.settlementFromTags Nothing)

-- | The driver is reaching / has reached the run's pickup: tell those boarding there.
onRunDriverArrivedAtPickup :: Id DRide.BPPRide -> DRide.DriverArrivalStatus -> Flow ()
onRunDriverArrivedAtPickup bppRideId status = runOf bppRideId $ \run ->
  forM_ (filter (\m -> m.ride.status == DRide.NEW && boardsAt (runPickup run) m) (activePassengers run)) $ \m ->
    safely "arrival" $ notifyArrival m status

-- | The driver's chat cannot say which passenger it is for: everyone still on the run gets it.
onRunNewMessage :: Id DRide.BPPRide -> Text -> Flow ()
onRunNewMessage bppRideId message = runOf bppRideId $ \run ->
  forM_ (activePassengers run) $ \m -> safely "message" (Notify.notifyOnNewMessage m.booking message)

onRunSafetyAlert :: Id DRide.BPPRide -> Text -> Flow ()
onRunSafetyAlert bppRideId code = runOf bppRideId $ \run ->
  forM_ (filter ((== DRide.INPROGRESS) . (.ride.status)) (activePassengers run)) $ \m ->
    safely "safety alert" (Notify.notifySafetyAlert m.booking code)

-- | The driver arrived at an intermediate stop: those boarding there see the driver has arrived, those alighting
-- there are told their stop is reached.
onRunStopArrived :: Id DRide.BPPRide -> LatLong -> Flow ()
onRunStopArrived bppRideId point = runOf bppRideId $ \run ->
  forM_ (activePassengers run) $ \m -> do
    when (m.ride.status == DRide.NEW && boardsAt point m) $ safely "stop arrival" $ notifyArrival m DRide.DRIVER_REACHED
    when (m.ride.status == DRide.INPROGRESS && alightsAt point m) $ safely "stop reached" $ Notify.notifyOnStopReached m.booking m.ride

-- | The driver left an intermediate stop: those boarding there are on board, those alighting there are dropped.
onRunStopDeparted :: Id DRide.BPPRide -> LatLong -> Flow ()
onRunStopDeparted bppRideId point = runOfThenPush bppRideId $ \run ->
  forM_ (activePassengers run) $ \m ->
    if m.ride.status == DRide.INPROGRESS && alightsAt point m
      then safely "drop" (completePassenger m)
      else when (m.ride.status == DRide.NEW && boardsAt point m) $ safely "board" (markBoarded m)

notifyArrival :: RunMember -> DRide.DriverArrivalStatus -> Flow ()
notifyArrival m status = do
  when (status == DRide.DRIVER_REACHED && isNothing m.ride.driverArrivalTime) $ do
    now <- getCurrentTime
    QRide.updateDriverArrival m.ride.id (Just now)
  QPFS.clearCache m.booking.riderId
  Common.updateAndNotifyDriverArrivalStatus m.booking m.ride status

markBoarded :: RunMember -> Flow ()
markBoarded m = do
  now <- getCurrentTime
  let ride = m.ride {DRide.status = DRide.INPROGRESS, DRide.rideStartTime = Just now}
  QRide.updateMultiple ride.id ride
  QPFS.clearCache m.booking.riderId
  safely "notify started" $ Notify.notifyOnRideStarted m.booking ride

completePassenger :: RunMember -> Flow ()
completePassenger m = do
  now <- getCurrentTime
  let ride = m.ride {DRide.status = DRide.COMPLETED, DRide.rideStartTime = m.ride.rideStartTime <|> Just now, DRide.rideEndTime = Just now}
  QRide.updateMultiple ride.id ride
  QRB.updateStatus m.booking.riderId m.booking.id DRB.COMPLETED
  QPFS.clearCache m.booking.riderId
  safely "notify completed" $ Notify.notifyOnRideCompleted m.booking ride [] 0
