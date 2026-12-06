module Domain.Action.Dashboard.Management.SharedRun
  ( getSharedRunList,
    getSharedRunDetail,
    getSharedRunJobs,
  )
where

import qualified API.Types.ProviderPlatform.Management.SharedRun as Common
import Data.List (nub, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.DriverPoolConfig as Fields
import qualified Domain.Types.DriverStopPickupCount as Fields
import qualified Domain.Types.Location as Fields
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as Fields
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchTry as DST
import Environment
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import SharedLogic.DriverPool.Config (getDriverPoolConfig)
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.SharedRun.Assign as SharedRunAssign
import qualified SharedLogic.SharedRun.Materialise as Materialise
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverStopPickupCount as QDSPC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.SearchTry as QST
import Tools.Error

getSharedRunList :: ShortId DM.Merchant -> Context.City -> Maybe UTCTime -> Maybe Int -> Maybe Int -> Maybe UTCTime -> Flow Common.SharedRunListRes
getSharedRunList merchantShortId opCity mbFrom mbLimit mbOffset mbTo = do
  moc <- findCity merchantShortId opCity
  now <- getCurrentTime
  let from = fromMaybe (addUTCTime (-6 * 3600) now) mbFrom
      to = fromMaybe (addUTCTime (2 * 86400) now) mbTo
      limit = max 1 (min 200 (fromMaybe 50 mbLimit))
      offset = max 0 (fromMaybe 0 mbOffset)
  bookings <- QRB.findAllByBapIdAndStartTimeWindow moc.id Materialise.sharedRunBapId from to
  runs <- mapM (fmap fst . buildRun now) (take limit (drop offset bookings))
  pure Common.SharedRunListRes {totalItems = length bookings, runs}

getSharedRunDetail :: ShortId DM.Merchant -> Context.City -> Text -> Flow Common.SharedRunDetailRes
getSharedRunDetail merchantShortId opCity bookingId = do
  moc <- findCity merchantShortId opCity
  booking <- QRB.findById (Id bookingId) >>= fromMaybeM (BookingNotFound bookingId)
  unless (booking.merchantOperatingCityId == moc.id && booking.bapId == Materialise.sharedRunBapId) $
    throwError (InvalidRequest "Not a shared run of this city")
  now <- getCurrentTime
  (run, mbSearch) <- buildRun now booking
  (searchTries, upcomingRounds) <- case mbSearch of
    Nothing -> pure ([], [])
    Just (searchReq, tries) -> do
      rounds <-
        if booking.status /= DRB.NEW
          then pure []
          else do
            poolConfig <- getDriverPoolConfig moc.id booking.vehicleServiceTier booking.tripCategory (fromMaybe SL.Default searchReq.area) searchReq.estimatedDistance DST.INITIAL 0 searchReq
            pure . sort . nub $ filter (> now) [addUTCTime (negate (fromIntegral (t :: Int))) booking.startTime | t <- poolConfig.scheduleTryTimes]
      pure (mkSearchTry <$> tries, rounds)
  let locations = SharedRunAssign.runLocations booking
      stops =
        [ Common.SharedRunStop {position, stopCode = loc.address.extras, name = loc.address.area, lat = loc.lat, lon = loc.lon}
          | (position, loc) <- zip [1 ..] locations
        ]
  counts <- QDSPC.findAllByCityAndStopCodes moc.id (SharedRunAssign.runStopCodes booking)
  let scores = take 20 . sortOn (Down . snd) . Map.toList $ Map.fromListWith (+) [(row.driverId, row.pickupCount) | row <- counts]
  ranking <- forM scores $ \(driverId, stopScore) -> do
    mbDriver <- QPerson.findById driverId
    pure
      Common.SharedRunRankedDriver
        { driverId = driverId.getId,
          driverName = (.firstName) <$> mbDriver,
          nyOwned = maybe False (isNyOwned now) mbDriver,
          stopScore
        }
  pure Common.SharedRunDetailRes {run, stops, searchTries, upcomingRounds, ranking}
  where
    mkSearchTry st =
      Common.SharedRunSearchTry
        { searchTryId = st.id.getId,
          status = case st.status of
            DST.ACTIVE -> Common.SEARCH_ACTIVE
            DST.COMPLETED -> Common.SEARCH_COMPLETED
            DST.CANCELLED -> Common.SEARCH_CANCELLED,
          repeatType = show st.searchRepeatType,
          round = st.searchRepeatCounter,
          createdAt = st.createdAt,
          validTill = st.validTill
        }

getSharedRunJobs :: ShortId DM.Merchant -> Context.City -> Flow Common.SharedRunJobsRes
getSharedRunJobs merchantShortId opCity = do
  moc <- findCity merchantShortId opCity
  entries <- Materialise.readMaterialiseRunLog moc.id
  pure
    Common.SharedRunJobsRes
      { materialiserRuns =
          [ Common.MaterialiserRunItem
              { ranAt = entry.ranAt,
                nextRunAt = entry.nextRunAt,
                passError = entry.passError,
                days =
                  [ Common.MaterialiserDayItem
                      { serviceDate = day.serviceDate,
                        feeds = day.feeds,
                        trips = day.trips,
                        created = day.created,
                        existing = day.existing,
                        searching = day.searching,
                        redispatched = day.redispatched,
                        failures = day.failures
                      }
                    | day <- entry.days
                  ]
              }
            | entry <- entries
          ]
      }

findCity :: ShortId DM.Merchant -> Context.City -> Flow DMOC.MerchantOperatingCity
findCity merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  CQMOC.findByMerchantIdAndCity merchant.id opCity
    >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)

isNyOwned :: UTCTime -> DP.Person -> Bool
isNyOwned now person = SharedRunAssign.isNyOwnedTagged . Yudhishthira.convertTags . Yudhishthira.filterExpiredTags' now $ fromMaybe [] person.driverTag

-- | A run as the list shows it, with its search request and search tries (latest first) when it has them.
buildRun :: UTCTime -> DRB.Booking -> Flow (Common.SharedRunItem, Maybe (DSR.SearchRequest, [DST.SearchTry]))
buildRun now booking = do
  mbQuote <- QQuote.findById (Id booking.quoteId)
  mbSearch <- forM mbQuote $ \quote -> do
    mbSearchReq <- QSR.findById quote.searchRequestId
    tries <- QST.findAllByRequestId quote.searchRequestId
    pure ((,tries) <$> mbSearchReq)
  let search = join mbSearch
      mbLastTry = listToMaybe . snd =<< search
  mbRide <- QRide.findOneByBookingId booking.id
  let mbLiveRide = mfilter ((/= DRide.CANCELLED) . (.status)) mbRide
  mbDriver <- maybe (pure Nothing) (QPerson.findById . (.driverId)) mbLiveRide
  driverPhoneNo <- maybe (pure Nothing) (mapM decrypt . (.mobileNumber)) mbDriver
  let driverNyOwned = maybe False (isNyOwned now) mbDriver
      lastTryIs status = maybe False ((== status) . (.status)) mbLastTry
      runState = case booking.status of
        DRB.NEW
          | booking.startTime <= now -> Common.DEPARTED_UNASSIGNED
          | lastTryIs DST.ACTIVE -> Common.SEARCHING
          | otherwise -> Common.WAITING_FOR_SEARCH
        DRB.TRIP_ASSIGNED
          | maybe False ((== DRide.INPROGRESS) . (.status)) mbLiveRide -> Common.IN_PROGRESS
          | driverNyOwned -> Common.ASSIGNED_NY_OWNED
          | otherwise -> Common.ASSIGNED_APP_DRIVER
        DRB.COMPLETED -> Common.COMPLETED
        _ -> if isNothing mbLiveRide && lastTryIs DST.CANCELLED then Common.CANCELLED_UNASSIGNED else Common.CANCELLED
      locations = SharedRunAssign.runLocations booking
  pure
    ( Common.SharedRunItem
        { bookingId = booking.id.getId,
          transactionId = booking.transactionId,
          routeCode = booking.routeCode,
          tripId = booking.tripId,
          startTime = booking.startTime,
          firstStopName = (.address.area) =<< listToMaybe locations,
          lastStopName = (.address.area) =<< listToMaybe (reverse locations),
          stopCount = length locations,
          vehicleServiceTierName = booking.vehicleServiceTierName,
          runState,
          searchRound = (.searchRepeatCounter) <$> mbLastTry,
          driverId = (.id.getId) <$> mbDriver,
          driverName = (.firstName) <$> mbDriver,
          driverPhoneNo,
          driverNyOwned
        },
      search
    )
