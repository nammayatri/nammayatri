{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | What a ride end reads, as a record: 'readInPlace' does each read when the ride end asks for it, 'withRideLoadedOnce'
-- starts them all at the beginning, side by side, and hands out what they gave.
module Domain.Action.UI.Ride.EndRide.Reads
  ( RideEndReads (..),
    readInPlace,
    withRideLoadedOnce,
    dailyExtraKmsKey,
    weeklyExtraKmsKey,
  )
where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Time (Day, utctDay)
import Domain.Action.UI.DriverGoHomeRequest (CachedGoHomeRequest)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.FarePolicy as DFP
import Domain.Types.GoHomeConfig (GoHomeConfig)
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideDetails as DRD
import qualified Domain.Types.RiderDetails as RD
import qualified Domain.Types.TransporterConfig as DTConf
import qualified EulerHS.Language as L
import Kernel.Beam.Functions (runInMasterDbAndRedis)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Types.SlidingWindowCounters (PeriodType (Days), SlidingWindowOptions (..))
import Kernel.Utils.Common hiding (Days)
import qualified Kernel.Utils.SlidingWindowCounters as SWC
import qualified Lib.LocationUpdates as LocUpd
import qualified Lib.Yudhishthira.Event as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified Lib.Yudhishthira.Types.NammaTagV2 as DNT
import qualified SharedLogic.FarePolicy as FarePolicy
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.Driver.GoHomeRequest as CQDGR
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRD
import qualified Storage.Queries.RiderDetails as QRiderDetails
import qualified Storage.Queries.RiderDriverCorrelation as QRiderDriverCorrelation
import Tools.Error

type ReadFlow m r = (MonadFlow m, CacheFlow m r, EsqDBFlow m r, Redis.HedisLTSFlowEnv r)

data RideEndReads m = RideEndReads
  { findRide :: QRide.RideRow -> m (Maybe DRide.Ride),
    findBooking :: Id DRB.Booking -> m (Maybe DRB.Booking),
    findGoHomeInfo :: Id DP.Driver -> Id DMOC.MerchantOperatingCity -> GoHomeConfig -> m CachedGoHomeRequest,
    findAdvanceRide :: Id DP.Person -> m (Maybe DRide.Ride),
    -- | What the distance calculation need not read again; Nothing lets it read for itself.
    rideForTracking :: m (Maybe (LocUpd.LoadedRide m)),
    -- | The ride once its distance and tolls are final.
    findRideAfterTracking :: Id DRide.Ride -> m (Maybe DRide.Ride),
    -- | The booking's cached fare policy, if it was loaded and there is one; Nothing leaves the lookup to the caller.
    loadedFarePolicy :: m (Maybe DFP.FullFarePolicy),
    findRideDetails :: Id DRide.Ride -> m (Maybe DRD.RideDetails),
    findDriver :: Id DP.Person -> m (Maybe DP.Person),
    findRiderDetails :: Id RD.RiderDetails -> m (Maybe RD.RiderDetails),
    isRiderFlaggedForCoinZero :: Maybe (Id RD.RiderDetails) -> m Bool,
    countRecentRidesOfPair :: Id DP.Person -> Maybe (Id RD.RiderDetails) -> Id DRide.Ride -> Day -> Int -> m Int,
    isFavouritePair :: Id DP.Person -> Maybe (Id RD.RiderDetails) -> m Bool,
    -- | Asked only for a favourite pair.
    countTodaysRidesOfPair :: Id DP.Person -> Maybe (Id RD.RiderDetails) -> Id DRide.Ride -> Day -> m Int,
    -- | The driver's extra km before this ride adds its own.
    previousDailyExtraKms :: Id DP.Person -> m (Maybe HighPrecMeters),
    previousWeeklyExtraKms :: Id DP.Person -> m Integer,
    findRideEndTags :: Id DMOC.MerchantOperatingCity -> m [DNT.NammaTagV2]
  }

dailyExtraKmsKey :: Id DP.Person -> Text
dailyExtraKmsKey driverId = "DailyExtraKms:PersonId-" <> driverId.getId

weeklyExtraKmsKey :: Id DP.Person -> Text
weeklyExtraKmsKey driverId = "WeeklyExtraKms:PersonId-" <> driverId.getId

readInPlace :: ReadFlow m r => RideEndReads m
readInPlace =
  RideEndReads
    { findRide = runInMasterDbAndRedis . QRide.rideFromRow,
      findBooking = QRB.findById,
      findGoHomeInfo = \driverId merchantOpCityId goHomeConfig -> CQDGR.getDriverGoHomeRequestInfo driverId merchantOpCityId (Just goHomeConfig),
      findAdvanceRide = runInMasterDbAndRedis . QRide.getActiveAdvancedRideByDriverId,
      rideForTracking = pure Nothing,
      findRideAfterTracking = runInMasterDbAndRedis . QRide.findById,
      loadedFarePolicy = pure Nothing,
      findRideDetails = QRD.findById,
      findDriver = QP.findById,
      findRiderDetails = QRiderDetails.findById,
      isRiderFlaggedForCoinZero = QRiderDetails.isRiderFlaggedForCoinZero,
      countRecentRidesOfPair = QRide.countPriorCompletedRidesWithSameCustomer,
      isFavouritePair = \driverId mbRiderDetailsId -> case mbRiderDetailsId of
        Nothing -> pure False
        Just riderDetailsId -> isJust <$> QRiderDriverCorrelation.checkRiderFavDriver riderDetailsId driverId True,
      countTodaysRidesOfPair = \driverId mbRiderDetailsId rideId localDay -> QRide.countPriorCompletedRidesWithSameCustomer driverId mbRiderDetailsId rideId localDay 1,
      previousDailyExtraKms = Redis.get . dailyExtraKmsKey,
      previousWeeklyExtraKms = \driverId -> SWC.getCurrentWindowCount (weeklyExtraKmsKey driverId) SlidingWindowOptions {period = 7, periodType = Days},
      findRideEndTags = \merchantOpCityId -> Yudhishthira.findNammaTags (cast merchantOpCityId) (LYT.Application LYT.RideEnd)
    }

-- | Runs a ride end on reads started together: nine need only the ride's row, the other four wait for the booking first,
-- so that one ride end does not take more than about ten connections of the shared Redis pool.
--
-- A read that fails fails the ride end only where its value is used, with its own exception. So a bad request gets the
-- same error as with 'readInPlace', and a read that this ride did not need cannot fail it.
withRideLoadedOnce :: (ReadFlow m r, MonadMask m) => m (Maybe DTConf.TransporterConfig) -> Id DMOC.MerchantOperatingCity -> QRide.RideRow -> (RideEndReads m -> m b) -> m b
withRideLoadedOnce findConfig rideMerchantOpCityId rideRow endRideWith =
  withReadThreads
    ( \start -> do
        let rideId = QRide.rowId rideRow
            driverId = QRide.rowDriverId rideRow
        ride <- start "ride" $ readInPlace.findRide rideRow
        booking <- start "booking" $ readInPlace.findBooking (QRide.rowBookingId rideRow)
        -- Only the read is early: when the cached info has expired, replacing it writes, and has to wait for the checks on the request.
        usableGoHomeInfo <- start "goHomeInfo" $ CQDGR.findUsableGoHomeRequestInfo driverId rideMerchantOpCityId
        advanceRide <- start "advanceRide" $ readInPlace.findAdvanceRide driverId
        rideDetails <- start "rideDetails" $ readInPlace.findRideDetails rideId
        driver <- start "driver" $ readInPlace.findDriver driverId
        dailyExtraKms <- start "dailyExtraKms" $ readInPlace.previousDailyExtraKms driverId
        weeklyExtraKms <- start "weeklyExtraKms" $ readInPlace.previousWeeklyExtraKms driverId
        tags <- start "tags" $ readInPlace.findRideEndTags rideMerchantOpCityId

        let riderDetailsId = (>>= (.riderId)) <$> booking
        riderDetails <- start "riderDetails" $ riderDetailsId >>= maybe (pure Nothing) readInPlace.findRiderDetails
        farePolicy <- start "farePolicy" $ booking >>= maybe (pure Nothing) (FarePolicy.getFarePolicyByEstOrQuoteIdWithoutFallback . (.quoteId))
        recentRidesOfPair <- start "recentRidesOfPair" $ do
          mbRiderDetailsId <- riderDetailsId
          config <- findConfig >>= fromMaybeM (InternalError "TransportConfigNotFound")
          today <- utctDay <$> getCurrentTime
          readInPlace.countRecentRidesOfPair driverId mbRiderDetailsId rideId today config.sameRiderDriverRideCountLookbackDays
        favouritePair <- start "favouritePair" $ do
          mbRiderDetailsId <- riderDetailsId
          isFavourite <- readInPlace.isFavouritePair driverId mbRiderDetailsId
          today <- utctDay <$> getCurrentTime
          todaysRides <- if isFavourite then readInPlace.countTodaysRidesOfPair driverId mbRiderDetailsId rideId today else pure 0
          pure (isFavourite, todaysRides)

        endRideWith
          RideEndReads
            { findRide = \_ -> ride,
              findBooking = \_ -> booking,
              findGoHomeInfo = \driverId' merchantOpCityId goHomeConfig ->
                usableGoHomeInfo >>= maybe (readInPlace.findGoHomeInfo driverId' merchantOpCityId goHomeConfig) pure,
              findAdvanceRide = \_ -> advanceRide,
              rideForTracking = do
                mbRide <- ride
                mbBooking <- booking
                pure $ do
                  loadedRide <- mbRide
                  loadedBooking <- mbBooking
                  Just LocUpd.LoadedRide {loadedRide, loadedBooking, rereadRide = QRide.findRowById rideId >>= maybe (pure Nothing) (rideOfLatestRow rideRow loadedRide)},
              findRideAfterTracking = \_ -> ride >>= maybe (pure Nothing) (rereadRideAndLocations rideRow),
              loadedFarePolicy = farePolicy,
              findRideDetails = \_ -> rideDetails,
              findDriver = \_ -> driver,
              findRiderDetails = \_ -> riderDetails,
              isRiderFlaggedForCoinZero = \_ -> maybe False (.riderFlaggedForDriverIncentives) <$> riderDetails,
              countRecentRidesOfPair = \_ _ _ _ _ -> recentRidesOfPair,
              isFavouritePair = \_ _ -> fst <$> favouritePair,
              countTodaysRidesOfPair = \_ _ _ _ -> snd <$> favouritePair,
              previousDailyExtraKms = \_ -> dailyExtraKms,
              previousWeeklyExtraKms = \_ -> weeklyExtraKms,
              findRideEndTags = \_ -> tags
            }
    )

-- | The ride as its latest row has it. Its locations are the loaded ones unless the row changed in a way that needs a
-- full load; an edited pickup or drop does not show in the row, so a caller that uses them needs 'rereadRideAndLocations'.
rideOfLatestRow :: ReadFlow m r => QRide.RideRow -> DRide.Ride -> QRide.RideRow -> m (Maybe DRide.Ride)
rideOfLatestRow loadedRow loadedRide latestRow =
  maybe (QRide.rideFromRow latestRow) (pure . Just) $ QRide.applyTrackingChanges loadedRow latestRow loadedRide

-- | The same ride as loading it again in full, without reading its locations again when they are the loaded ones.
rereadRideAndLocations :: (ReadFlow m r, MonadMask m) => QRide.RideRow -> DRide.Ride -> m (Maybe DRide.Ride)
rereadRideAndLocations loadedRow loadedRide =
  withReadThreads
    ( \start -> do
        latestRow <- start "latestRideRow" $ runInMasterDbAndRedis $ QRide.findRowById loadedRide.id
        sameLocations <- runInMasterDbAndRedis hasLoadedLocations
        latestRow >>= \case
          Nothing -> pure Nothing
          Just row -> runInMasterDbAndRedis $ if sameLocations then rideOfLatestRow loadedRow loadedRide row else QRide.rideFromRow row
    )
  where
    hasLoadedLocations
      | loadedRide.hasStops == Just True = pure False
      | otherwise = do
        mappings <- QLM.findByEntityId loadedRide.id.getId
        if null mappings
          then pure False
          else do
            mbPickup <- QLM.latestStartFromMappings loadedRide.id.getId mappings
            mbDrop <- QLM.latestEndFromMappings loadedRide.id.getId mappings
            pure $ ((.locationId) <$> mbPickup) == Just loadedRide.fromLocation.id && ((.locationId) <$> mbDrop) == ((.id) <$> loadedRide.toLocation)

-- | Gives the action a way to start reads in their own threads: starting one returns the action that waits for its
-- value. Every started read has finished when this returns or throws, so none outlives the ride end's locks.
--
-- A thread does not inherit 'runInMasterDbAndRedis': a read that needs the master asks for it inside.
withReadThreads :: (MonadFlow m, MonadMask m) => ((forall a. Text -> m a -> m (m a)) -> m b) -> m b
withReadThreads useReads = do
  waits <- liftIO $ newIORef []
  useReads (startRead waits) `finally` (liftIO (readIORef waits) >>= sequence_)
  where
    startRead waits name readValue = do
      -- The thread itself would turn an exception into text, so it is caught before that to keep its type.
      thread <- awaitableFork ("endRide->" <> name) $ try readValue
      liftIO $ modifyIORef' waits (void (L.await Nothing thread) :)
      pure $
        L.await Nothing thread >>= \case
          Left err -> throwError $ InternalError ("Reading " <> name <> " at ride end did not finish: " <> show err)
          Right (Left (err :: SomeException)) -> throwM err
          Right (Right value) -> pure value
