{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Internal.StopEvents where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationMapping as Fields
import qualified Domain.Types.Person as Fields
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.StopInformation as DSI
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions as B
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common hiding (id)
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified Storage.CachedQueries.Merchant as QMerc
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.StopInformation as QSI
import qualified Tools.Notifications as Notify

data StopEventsReq = StopEventsReq
  { action :: StopAction,
    rideId :: Id DRide.BPPRide, ----------bppRideId
    stopOrder :: Int,
    waitingTimeStart :: UTCTime,
    waitingTimeEnd :: Maybe UTCTime,
    -- | a shared-route run leaving a stop: the seats (booking ids) whose rider was not there; they are cancelled by
    -- the driver as the others waiting there board
    noShowBookingIds :: Maybe [Text]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data StopAction = Depart | Arrive
  deriving (Generic, ToJSON, FromJSON, ToSchema)

-- | The answer: on a shared-route run's arrival at a stop, how many seats board and alight there, so the driver platform
-- can leave a stop nobody uses at once; nothing on a plain ride. @result@ keeps the shape of an APISuccess for a driver
-- platform that reads it as one.
data StopEventsResp = StopEventsResp
  { result :: Text,
    boardsHere :: Maybe Int,
    alightsHere :: Maybe Int
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

stopEventsDone :: Maybe Int -> Maybe Int -> StopEventsResp
stopEventsDone boardsHere alightsHere = StopEventsResp {result = "Success", boardsHere, alightsHere}

stopEvents ::
  Maybe Text ->
  StopEventsReq ->
  Flow StopEventsResp
stopEvents apiKey StopEventsReq {..} = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  ride <- B.runInReplica $ QRide.findByBPPRideId rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  fullBooking <- B.runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  if Seats.isSeat fullBooking
    then runStopEvent fullBooking ride
    else rideStopEvent ride
  where
    -- a shared-route run: the stop is one of the run's (kept once under the run's key; the event's order names it,
    -- Seats.runStopOfOrder), its progress is kept once under the BPP ride, and the seats boarding or alighting there
    -- move with it: told on arrival, on board or dropped on departure
    runStopEvent seat ride = do
      stops <- Seats.runStops seat
      mbStop <- Seats.runStopOfOrder seat stopOrder
      stop <- mbStop & fromMaybeM (InvalidRequest $ "Stop " <> show stopOrder <> " is not a stop of run " <> Seats.runKey seat)
      -- under the run's BPP booking id, not its BPP ride id: that is the driver platform's ride, with its own stop progress
      let runRideId = cast (Seats.runBookingId seat)
      seats <- Seats.fellowSeats seat
      case action of
        Depart -> do
          QSI.updateByStopOrderAndRideId waitingTimeEnd runRideId stopOrder
          -- a no-show's seat is cancelled with the customer at fault, as ops mark one, whether it was still waiting
          -- (the rider was not at their stop) or counted as on board (the driver ticked them by mistake and unticks
          -- them at a later stop or the end of the run)
          let noShows = fromMaybe [] noShowBookingIds
              isNoShow s seatRide = getId (DRB.id s) `elem` noShows && (Seats.seatWaiting seatRide || seatRide.status == DRide.INPROGRESS)
          Seats.forSeatsOn "stop departed" rideId seats $ \s seatRide ->
            if isNoShow s seatRide
              then Seats.noShowSeat s (Just seatRide) DBCR.ByDriver
              else
                if seatRide.status == DRide.INPROGRESS && Seats.seatAlightsAt stop s
                  then Seats.dropSeat s seatRide
                  else when (Seats.seatWaiting seatRide && Seats.seatBoardsAt stop s) $ Seats.boardSeat s seatRide
          -- the run is on its way to the next stop: its riders see the driver coming, as on any ride
          whenJust (find (\next -> any (Seats.seatBoardsAt next) seats) (drop 1 (dropWhile ((/= stop.id) . (.id)) stops))) $ \nextStop ->
            Seats.forSeatsOn "next stop on the way" rideId (filter (Seats.seatBoardsAt nextStop) seats) $ \s seatRide ->
              when (Seats.seatWaiting seatRide) $ Seats.notifySeatArrival s seatRide DRide.DRIVER_ON_THE_WAY
          pure (stopEventsDone Nothing Nothing)
        Arrive -> do
          id <- generateGUID
          now <- getCurrentTime
          QSI.create
            DSI.StopInformation
              { stopId = stop.id,
                stopOrder = stopOrder,
                waitingTimeStart = waitingTimeStart,
                waitingTimeEnd = Nothing,
                rideId = runRideId,
                createdAt = now,
                updatedAt = now,
                id,
                merchantOperatingCityId = ride.merchantOperatingCityId,
                merchantId = ride.merchantId
              }
          -- who is at this stop: the seats boarding (waiting for the run) and alighting (on board), told to the driver
          -- platform so a stop nobody uses is left at once
          seatRides <- catMaybes <$> forM seats (\s -> fmap (s,) <$> Seats.seatRide s rideId)
          let boarding = [s | (s, seatRide) <- seatRides, Seats.seatWaiting seatRide, Seats.seatBoardsAt stop s]
              alighting = [s | (s, seatRide) <- seatRides, seatRide.status == DRide.INPROGRESS, Seats.seatAlightsAt stop s]
          Seats.forSeatsOn "stop arrived" rideId seats $ \s seatRide -> do
            when (Seats.seatWaiting seatRide && Seats.seatBoardsAt stop s) $ Seats.notifySeatArrival s seatRide DRide.DRIVER_REACHED
            when (seatRide.status == DRide.INPROGRESS && Seats.seatAlightsAt stop s) $ Notify.notifyOnStopReached s seatRide
          pure (stopEventsDone (Just (length boarding)) (Just (length alighting)))

    rideStopEvent ride = do
      booking <- B.runInReplica $ QBookingLite.findByIdLite ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
      person <- B.runInReplica $ QP.findById booking.riderId >>= fromMaybeM (PersonDoesNotExist booking.riderId.getId)
      _merchant <- QMerc.findById person.merchantId >>= fromMaybeM (MerchantNotFound person.merchantId.getId)
      void $ validateRequest ride
      stopsLM <- QLM.getLatestStopsByEntityId ride.id.getId
      stopLM <- find (\lm -> lm.order == stopOrder) stopsLM & fromMaybeM (InvalidRequest $ "Stop LM for order " <> show stopOrder <> "doesn't exist for ride " <> ride.id.getId)
      case action of
        Depart -> do
          QSI.updateByStopOrderAndRideId waitingTimeEnd ride.id stopOrder
          pure (stopEventsDone Nothing Nothing)
        Arrive -> do
          id <- generateGUID
          now <- getCurrentTime
          let stopInfo =
                DSI.StopInformation
                  { stopId = stopLM.locationId,
                    stopOrder = stopOrder,
                    waitingTimeStart = waitingTimeStart,
                    waitingTimeEnd = Nothing,
                    rideId = ride.id,
                    createdAt = now,
                    updatedAt = now,
                    id,
                    merchantOperatingCityId = ride.merchantOperatingCityId,
                    merchantId = ride.merchantId
                  }
          QSI.create stopInfo
          pure (stopEventsDone Nothing Nothing)

validateRequest :: (MonadFlow m) => DRide.Ride -> m ()
validateRequest ride = do
  -- unless (ratingValue `elem` [1 .. 5]) $ throwError InvalidRatingValue
  unless (ride.status == DRide.INPROGRESS) $ throwError (RideInvalidStatus ("Stop Events available only for inprogress rides. RideId : " <> ride.id.getId))
