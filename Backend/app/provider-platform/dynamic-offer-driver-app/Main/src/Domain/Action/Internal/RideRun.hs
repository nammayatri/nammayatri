module Domain.Action.Internal.RideRun
  ( SkipStopsReq (..),
    skipStops,
    isSkippedStop,
    rideRunConfirmOtpLessKey,
    rememberConfirmOtpLess,
    RideRunPassengersPush (..),
    storePassengers,
    rideRunPassengers,
  )
where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.StopInformation as DSI
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.Queries.Location as QLoc
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.StopInformation as QSI

newtype SkipStopsReq = SkipStopsReq
  { points :: [LatLong]
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

-- | A stop marked done without the driver going there: arrival and departure at the same instant. A real stop is
-- arrived at and departed in two separate driver calls, so it never has equal times.
isSkippedStop :: DSI.StopInformation -> Bool
isSkippedStop info = info.waitingTimeEnd == Just info.waitingTimeStart

-- | Marks the ride's unreached stops at the given points as done (the run's pickup and final drop are not stops and
-- stay). The driver app moves on to the next stop that is not done, and the stop arrival check ignores skipped stops.
skipStops :: Id DRide.Ride -> Maybe Text -> SkipStopsReq -> Flow APISuccess
skipStops rideId apiKey req = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  merchantId <- ride.merchantId & fromMaybeM (InternalError $ "Ride " <> rideId.getId <> " has no merchant")
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  unless (ride.status `elem` [DRide.NEW, DRide.INPROGRESS]) $
    throwError $ RideInvalidStatus ("Stops can only be skipped on an active ride: " <> show ride.status)
  stopsLM <- QLM.getLatestStopsByEntityId rideId.getId
  stopsInfo <- QSI.findAllByRideIdFromKVAndDB rideId
  now <- getCurrentTime
  forM_ stopsLM $ \lm -> do
    let alreadyTouched = any (\info -> info.stopLocId == lm.locationId) stopsInfo
    unless alreadyTouched $ do
      mbLoc <- QLoc.findById lm.locationId
      whenJust mbLoc $ \loc -> do
        let point = LatLong loc.lat loc.lon
        when (any (\p -> getHighPrecMeters (distanceBetweenInMeters p point) <= 30) req.points) $ do
          infoId <- generateGUID
          QSI.create
            DSI.StopInformation
              { id = infoId,
                rideId = rideId,
                stopLocId = lm.locationId,
                stopOrder = lm.order,
                waitingTimeStart = now,
                waitingTimeEnd = Just now,
                stopStartLatLng = point,
                stopEndLatLng = Just point,
                createdAt = now,
                updatedAt = now,
                merchantId = ride.merchantId,
                merchantOperatingCityId = Just ride.merchantOperatingCityId
              }
          logInfo $ "Ride run " <> rideId.getId <> ": skipped stop " <> show lm.order <> " (a passenger left)"
  pure Success

-- | The rider's OTP-less choice sent with confirm, kept for a scheduled booking. Confirm applies it only when a driver is
-- already known; a scheduled booking gets its driver later and its ride is created without it. For a ride run the
-- anchor's choice is put back on the ride at activation ('Domain.Action.UI.Ride.Common.applyRideRunOtpLessAtActivation'),
-- so a run follows whatever the ops account had set when it booked: OTP-less now, OTP if that setting is turned off.
rideRunConfirmOtpLessKey :: Id DRB.Booking -> Text
rideRunConfirmOtpLessKey bookingId = "RideRun:ConfirmOtpLess:" <> bookingId.getId

-- | Kept until a day past the pickup time (at least a day from now), which outlives any activation of the booking.
rememberConfirmOtpLess :: DRB.Booking -> Bool -> Flow ()
rememberConfirmOtpLess booking enableOtpLess = do
  now <- getCurrentTime
  let ttl = max 0 (round (diffUTCTime booking.startTime now)) + 86400 :: Int
  Redis.setExp (rideRunConfirmOtpLessKey booking.id) enableOtpLess ttl

------------------------------------------------------------------------------------------------------------------------
-- The run's passengers, kept here for the driver's ride screen

-- | The run's passengers as the BAP last sent them (it sends them on every change: attached, boarded, dropped, left).
data RideRunPassengersPush = RideRunPassengersPush
  { asOf :: UTCTime,
    passengers :: [CallBAPInternal.RideRunPassenger]
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

-- | What is kept per ride. asOf is the BAP's time for a pushed list; Nothing for a list this side read itself when it
-- had none, which any push replaces.
data StoredRunPassengers = StoredRunPassengers
  { asOf :: Maybe UTCTime,
    passengers :: [CallBAPInternal.RideRunPassenger]
  }
  deriving (Generic, Show, ToJSON, FromJSON)

rideRunPassengersKey :: Id DRide.Ride -> Text
rideRunPassengersKey rideId = "RideRun:Passengers:" <> rideId.getId

-- | Outlives any ride, a scheduled run's wait before activation included; every push renews it.
pushedPassengersTtl :: Int
pushedPassengersTtl = 7 * 86400

-- | A list read here when none was kept: an empty one for every ride that is not a run, kept for the ride's life.
pulledPassengersTtl :: Int
pulledPassengersTtl = 86400

-- | The BAP sends the run's passengers after a change. Two pushes can arrive out of order: an older list never replaces
-- a newer one.
storePassengers :: Id DRide.Ride -> Maybe Text -> RideRunPassengersPush -> Flow APISuccess
storePassengers rideId apiKey req = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  merchantId <- ride.merchantId & fromMaybeM (InternalError $ "Ride " <> rideId.getId <> " has no merchant")
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  let key = rideRunPassengersKey rideId
  kept :: Maybe StoredRunPassengers <- Redis.safeGet key
  if maybe False (\k -> maybe False (> req.asOf) k.asOf) kept
    then logInfo $ "Ride run " <> rideId.getId <> ": kept the newer passenger list, ignored one as of " <> show req.asOf
    else Redis.setExp key (StoredRunPassengers {asOf = Just req.asOf, passengers = req.passengers}) pushedPassengersTtl
  pure Success

-- | The run's passengers for the driver's screen: the list the BAP pushed, with no call to the BAP. Only when nothing
-- is kept (a ride never seen before, so for nearly every ride just once) the BAP is asked, and its answer kept unless a
-- push landed meanwhile. A failed ask keeps nothing and gives no passengers, so the next read asks again.
rideRunPassengers :: Id DRide.Ride -> Flow [CallBAPInternal.RideRunPassenger]
rideRunPassengers rideId = do
  let key = rideRunPassengersKey rideId
  Redis.safeGet key >>= \case
    Just (kept :: StoredRunPassengers) -> pure kept.passengers
    Nothing -> do
      bap <- asks (.appBackendBapInternal)
      withTryCatch "rideRunPassengers" (CallBAPInternal.getRideRunPassengers bap.apiKey bap.url rideId.getId) >>= \case
        Left err -> do
          logError $ "Ride run passengers failed for ride " <> rideId.getId <> ": " <> show err
          pure []
        Right passengers -> do
          void $ Redis.setNxExpire key pulledPassengersTtl (StoredRunPassengers {asOf = Nothing, passengers})
          pure passengers
