{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.RideExtra where

import qualified "this" API.Types.RiderPlatform.Management.Ride as Common
import qualified Data.HashMap.Strict as HMS
import qualified Data.HashSet as HS
import Data.List (sortBy)
import Data.List.Extra (notNull)
import qualified Data.Text.Encoding as TE
import Data.Time hiding (getCurrentTime)
import qualified Database.Beam as B
import Database.Beam.Backend (autoSqlValueSyntax)
import qualified Database.Beam.Backend as BeamBackend
import Domain.Types
import Domain.Types.Booking as Booking
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingPartiesLink as Fields
import Domain.Types.BookingStatus
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Client as DC
import qualified Domain.Types.FarePolicy.FareProductType as DQuote
import qualified Domain.Types.Location as Fields
import qualified Domain.Types.LocationMapping as DLM
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person
import Domain.Types.Ride as Ride
import Domain.Types.RideStatus as Ride
import EulerHS.KVConnector.Types (localKvRedis)
import qualified EulerHS.Language as L
import EulerHS.Prelude (ByteString, forM_, whenNothingM_)
import EulerHS.Types (KVDBAnswer)
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude hiding (forM_)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Getter (OwnershipCheckEnabledKey (..), PersonIdKey (..), ValidatedEntityKey (..))
import qualified Sequelize as Se
import qualified SharedLogic.LocationMapping as SLM
import SharedLogic.OneShotAssignTimer (StepTimer, noStepTimer)
import SharedLogic.Ownership (isOwnershipCheckEnabled)
import qualified Storage.Beam.Booking as BeamB
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.Person as BeamP
import qualified Storage.Beam.Ride as BeamR
import qualified Storage.Queries.Booking as QB
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import Storage.Queries.OrphanInstances.Ride ()
import Storage.Queries.Person ()
import Tools.Metrics (CoreMetrics)

createRide' :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, HasField "storeRidesTimeLimit" r Int) => StepTimer m -> Ride -> m ()
createRide' timer ride = timer "row" (createWithKV ride) >> timer "driverPhoneIndex" (appendByDriverPhoneNumber ride)

createRide :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, HasField "storeRidesTimeLimit" r Int) => Ride -> m ()
createRide = createRideTimed noStepTimer

createRideTimed :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, HasField "storeRidesTimeLimit" r Int) => StepTimer m -> Ride -> m ()
createRideTimed timer ride = do
  processSingleLocation "pickup" ride.fromLocation SLM.buildPickUpLocationMapping
  when (notNull ride.stops) $ timer "stops" $ processMultipleLocations ride.stops
  whenJust ride.toLocation $ \toLocation -> processSingleLocation "drop" toLocation (SLM.buildDropLocationMappingTimed $ \step -> timer ("drop.buildMapping." <> step))
  createRide' timer ride
  where
    processSingleLocation name location locationMappingCreator = do
      locationMap <- timer (name <> ".buildMapping") $ locationMappingCreator location.id ride.id.getId DLM.RIDE ride.merchantId ride.merchantOperatingCityId
      timer (name <> ".saveMapping") $ QLM.create locationMap
      whenNothingM_ (timer (name <> ".findLocation") $ QL.findById location.id) $ do timer (name <> ".saveLocation") $ QL.create location

    processMultipleLocations locations = do
      locationMappings <- SLM.buildStopsLocationMapping locations ride.id.getId DLM.RIDE ride.merchantId ride.merchantOperatingCityId
      QLM.createMany locationMappings
      locations `forM_` \location ->
        whenNothingM_ (QL.findById location.id) $ do QL.create location

data DatabaseWith3 table1 table2 table3 f = DatabaseWith3
  { dwTable1 :: f (B.TableEntity table1),
    dwTable2 :: f (B.TableEntity table2),
    dwTable3 :: f (B.TableEntity table3)
  }
  deriving (Generic, B.Database be)

updateStatus :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> RideStatus -> m ()
updateStatus rideId status = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.status status,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateTrackingUrl :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> BaseUrl -> m ()
updateTrackingUrl rideId url = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.trackingUrl (Just $ showBaseUrl url),
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateRideRating :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> Int -> Maybe Bool -> m ()
updateRideRating rideId rideRating wasRideSafe = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.rideRating (Just rideRating),
      Se.Set BeamR.wasRideSafe wasRideSafe,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateMultiple :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> Ride -> m ()
updateMultiple rideId ride = do
  let distanceUnit = ride.distanceUnit
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.status ride.status,
      Se.Set BeamR.fare (ride.fare <&> (.amount)),
      Se.Set BeamR.totalFare (ride.totalFare <&> (.amount)),
      Se.Set BeamR.currency (ride.fare <&> (.currency)),
      Se.Set BeamR.commission ride.commission,
      Se.Set BeamR.paymentCharge ride.paymentCharge,
      Se.Set BeamR.paymentChargeBearer ride.paymentChargeBearer,
      Se.Set BeamR.chargeableDistance (distanceToHighPrecMeters <$> ride.chargeableDistance),
      Se.Set BeamR.chargeableDistanceValue $ distanceToHighPrecDistance distanceUnit <$> ride.chargeableDistance,
      Se.Set BeamR.traveledDistance (distanceToHighPrecMeters <$> ride.traveledDistance),
      Se.Set BeamR.traveledDistanceValue $ distanceToHighPrecDistance distanceUnit <$> ride.traveledDistance,
      Se.Set BeamR.distanceUnit $ Just distanceUnit,
      Se.Set BeamR.rideStartTime ride.rideStartTime,
      Se.Set BeamR.rideEndTime ride.rideEndTime,
      Se.Set BeamR.endOtp ride.endOtp,
      Se.Set BeamR.startOdometerReading ride.startOdometerReading,
      Se.Set BeamR.endOdometerReading ride.endOdometerReading,
      Se.Set BeamR.tollConfidence ride.tollConfidence,
      Se.Set BeamR.rideTags ride.rideTags,
      Se.Set BeamR.estimatedEndTimeRangeStart ((.start) <$> ride.estimatedEndTimeRange),
      Se.Set BeamR.estimatedEndTimeRangeEnd ((.end) <$> ride.estimatedEndTimeRange),
      Se.Set BeamR.paymentStatus (Just ride.paymentStatus),
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

findActiveByRBId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Booking -> m (Maybe Ride)
findActiveByRBId (Id rbId) = findOneWithKV [Se.And [Se.Is BeamR.bookingId $ Se.Eq rbId, Se.Is BeamR.status $ Se.Not $ Se.Eq Ride.CANCELLED]]

-- | Every ride of a booking, cancelled ones included (a shared-route seat has one per driver the run had).
findAllByRBId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Booking -> m [Ride]
findAllByRBId (Id rbId) = findAllWithKV [Se.Is BeamR.bookingId $ Se.Eq rbId]

findLatestCompletedRide :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m (Maybe Ride)
findLatestCompletedRide riderId = do
  booking <- findAllWithOptionsKV [Se.Is BeamB.riderId $ Se.Eq $ getId riderId] (Se.Desc BeamB.createdAt) Nothing Nothing
  findAllWithOptionsKV [Se.And [Se.Is BeamR.bookingId $ Se.In $ getId <$> (DRB.id <$> booking), Se.Is BeamR.status $ Se.Eq Ride.COMPLETED]] (Se.Desc BeamR.createdAt) (Just 1) Nothing <&> listToMaybe

updateDriverArrival :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> Maybe UTCTime -> m ()
updateDriverArrival rideId arrivalTime = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.driverArrivalTime arrivalTime,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateSafetyCheckStatus :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> Maybe Bool -> m ()
updateSafetyCheckStatus rideId status = do
  updateOneWithKV
    [ Se.Set BeamR.safetyCheckStatus status
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateOffersFraudCheckFailureReason :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> Text -> m ()
updateOffersFraudCheckFailureReason rideId failureReason = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.offersFraudCheckFailureReason (Just failureReason),
      Se.Set BeamR.updatedAt now
    ]
    [ Se.Is BeamR.id (Se.Eq $ getId rideId),
      Se.Is BeamR.offersFraudCheckFailureReason (Se.Eq Nothing)
    ]

data StuckRideItem = StuckRideItem
  { rideId :: Id Ride,
    bookingId :: Id Booking,
    riderId :: Id Person
  }

findStuckRideItems :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Merchant -> DMOC.MerchantOperatingCity -> [Id Booking] -> UTCTime -> m [StuckRideItem]
findStuckRideItems merchant moCity bookingIds now = do
  let now6HrBefore = addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now
  bookings <-
    findAllWithDb
      [ Se.And
          [ Se.Is BeamB.providerId $ Se.Eq merchant.id.getId,
            Se.Is BeamB.id $ Se.In $ getId <$> bookingIds,
            Se.Is BeamB.fareProductType $ Se.Not $ Se.In [DQuote.RENTAL, DQuote.INTER_CITY],
            Se.Or
              ( [Se.Is BeamB.merchantOperatingCityId $ Se.Eq (Just $ getId moCity.id)]
                  <> [Se.Is BeamB.merchantOperatingCityId $ Se.Eq Nothing | merchant.defaultCity == moCity.city]
              )
          ]
      ]
  rides <-
    findAllWithDb
      [ Se.And
          [ Se.Is BeamR.status $ Se.Eq Ride.NEW,
            Se.Is BeamR.createdAt $ Se.LessThanOrEq now6HrBefore,
            Se.Is BeamR.bookingId $ Se.In $ getId . DRB.id <$> bookings
          ]
      ]

  let rideBooking = foldl' (getRideWithBooking bookings) [] rides
  pure $ mkStuckRideItem <$> rideBooking
  where
    getRideWithBooking bookings acc ride' =
      let bookings' = filter (\x -> x.id == ride'.bookingId) bookings
       in acc <> ((\x -> (ride'.id, x.id, x.riderId)) <$> bookings')

    mkStuckRideItem (rideId, bookingId, riderId) = StuckRideItem {..}

cancelRides :: (MonadFlow m, EsqDBFlow m r) => [Id Ride] -> UTCTime -> m ()
cancelRides rideIds now =
  updateWithKV
    [ Se.Set BeamR.status Ride.CANCELLED,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.In $ getId <$> rideIds)]

data RideItem = RideItem
  { person :: Person,
    ride :: Ride,
    bookingStatus :: Common.BookingStatus,
    bookingDetails :: BookingDetails,
    rideScheduledAt :: UTCTime,
    tripCategory :: Maybe TripCategory,
    isDashboardRequest :: Maybe Bool,
    dashboardAgentId :: Maybe Text
  }

instance BeamBackend.BeamSqlBackend be => B.HasSqlEqualityCheck be Common.BookingStatus

instance BeamBackend.HasSqlValueSyntax be String => BeamBackend.HasSqlValueSyntax be Common.BookingStatus where
  sqlValueSyntax = autoSqlValueSyntax

instance IsOwner Ride.Ride where
  isOwner ride = do
    checkEnabled <- isOwnershipCheckEnabled
    if not checkEnabled
      then pure True
      else do
        mbCached <- L.getOptionLocal (ValidatedEntityKey ride.id.getId)
        case mbCached of
          Just cached -> pure cached
          Nothing -> do
            mbUserId <- L.getOptionLocal PersonIdKey
            result <- case mbUserId of
              Nothing -> pure True
              Just userId -> do
                L.setOptionLocal OwnershipCheckEnabledKey False
                mbBooking <- QB.findById ride.bookingId
                L.setOptionLocal OwnershipCheckEnabledKey True
                pure $ maybe False (\booking -> booking.riderId.getId == userId) mbBooking
            L.setOptionLocal (ValidatedEntityKey ride.id.getId) result
            pure result

roundToMidnightUTC :: UTCTime -> UTCTime
roundToMidnightUTC (UTCTime day _) = UTCTime day 0

roundToMidnightUTCToDate :: UTCTime -> UTCTime
roundToMidnightUTCToDate (UTCTime day _) = UTCTime (addDays 1 day) 0

findAllRideItems ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id Merchant ->
  Int ->
  Int ->
  Maybe Common.BookingStatus ->
  Maybe (ShortId Ride) ->
  Maybe DbHash ->
  Maybe DbHash ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  UTCTime ->
  m [RideItem]
findAllRideItems merchantID limitVal offsetVal mbBookingStatus mbRideShortId mbCustomerPhoneDBHash mbDriverPhoneHash mbFrom mbTo now =
  case mbRideShortId of
    Just rideShortId -> do
      ride' <- findOneWithKV [Se.Is BeamR.shortId $ Se.Eq $ getShortId rideShortId] >>= fromMaybeM (RideNotFound $ "for ride shortId: " <> rideShortId.getShortId)
      booking <- findOneWithKV [Se.Is BeamB.id $ Se.Eq $ getId ride'.bookingId] >>= fromMaybeM (BookingNotFound $ "for ride id: " <> ride'.id.getId)
      person' <- findOneWithKV [Se.Is BeamP.id $ Se.Eq $ getId booking.riderId] >>= fromMaybeM (PersonNotFound $ "for booking id: " <> booking.id.getId)
      pure $ mkRideItem <$> [(person', ride', booking) | booking.merchantId == merchantID]
    Nothing -> do
      zippedRides <- case mbTo of
        Just toDate | roundToMidnightUTCToDate toDate >= now -> do
          case (mbDriverPhoneHash, mbCustomerPhoneDBHash) of
            (Just driverPhoneHash, _) -> do
              rides <-
                mkBookingStatusFilter
                  <$> findAllFromKvRedis
                    [ Se.And
                        ( [Se.Is BeamR.driverNumberHash $ Se.Eq (Just driverPhoneHash), Se.Is BeamR.merchantId $ Se.Eq $ Just $ getId merchantID]
                            <> [Se.Is BeamR.status $ Se.Eq (castBookingStatusToRideStatus $ fromJust mbBookingStatus) | isJust mbBookingStatus]
                            <> [Se.Is BeamR.createdAt $ Se.GreaterThanOrEq (roundToMidnightUTC $ fromJust mbFrom) | isJust mbFrom]
                            <> [Se.Is BeamR.createdAt $ Se.LessThanOrEq (roundToMidnightUTCToDate $ fromJust mbTo) | isJust mbTo]
                        )
                    ]
                    Nothing
              bookings <- findAllFromKvRedis [Se.Is BeamB.id $ Se.In $ getId . Ride.bookingId <$> rides] Nothing
              persons <- findAllFromKvRedis [Se.Is BeamP.id $ Se.In $ getId . DRB.riderId <$> bookings] Nothing
              pure $ mkRideItemUsingMaps rides bookings persons
            (_, Just customerPhoneDBHash) -> do
              mbPerson <- findOneWithKV [Se.Is BeamP.mobileNumberHash $ Se.Eq $ Just customerPhoneDBHash]
              case mbPerson of
                Just person -> do
                  bookings <- findAllFromKvRedis [Se.And [Se.Is BeamB.riderId $ Se.Eq $ getId person.id, Se.Is BeamB.merchantId $ Se.Eq $ getId merchantID]] Nothing
                  rides <- findAllFromKvRedis [Se.Is BeamR.bookingId $ Se.In $ getId <$> DRB.id <$> bookings] Nothing
                  pure $ mkRideItemUsingMaps rides bookings [person]
                Nothing -> pure []
            _ -> pure []
        _ -> pure []
      dbConf <- getReplicaBeamConfig
      res <- L.runDB dbConf $
        L.findRows $
          B.select $
            B.limit_ (fromIntegral limitVal) $
              B.offset_ (fromIntegral offsetVal) $
                B.filter_'
                  ( \(booking, ride, person) ->
                      booking.merchantId B.==?. B.val_ (getId merchantID)
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\rideShortId -> ride.shortId B.==?. B.val_ (getShortId rideShortId)) mbRideShortId
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\hash -> person.mobileNumberHash B.==?. B.val_ (Just hash)) mbCustomerPhoneDBHash
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\driverPhoneHash -> ride.driverNumberHash B.==?. B.val_ (Just driverPhoneHash)) mbDriverPhoneHash
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\defaultFrom -> B.sqlBool_ $ ride.createdAt B.>=. B.val_ (roundToMidnightUTC defaultFrom)) mbFrom
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\defaultTo -> B.sqlBool_ $ ride.createdAt B.<=. B.val_ (roundToMidnightUTCToDate defaultTo)) mbTo
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\bookingStatus -> mkBookingStatusVal ride B.==?. B.val_ bookingStatus) mbBookingStatus
                        -- B.&&?. ( if null currentRides
                        --            then B.sqlBool_ $ B.val_ True
                        --            else B.sqlNot_ (B.sqlBool_ (B.in_ ride.id $ B.val_ <$> (getId . (.id) <$> currentRides)))
                        --        )
                  )
                  do
                    booking' <- B.all_ (BeamCommon.booking BeamCommon.atlasDB)
                    ride' <- B.join_' (BeamCommon.ride BeamCommon.atlasDB) (\ride'' -> BeamR.bookingId ride'' B.==?. BeamB.id booking')
                    person' <- B.join_' (BeamCommon.person BeamCommon.atlasDB) (\person'' -> BeamP.id person'' B.==?. BeamB.riderId booking')
                    pure (booking', ride', person')
      res' <- case res of
        Right x -> do
          let bookings = fst' <$> x
              rides = snd' <$> x
              persons = thd' <$> x
          b <- catMaybes <$> mapM fromTType' bookings
          r <- catMaybes <$> mapM fromTType' rides
          p <- catMaybes <$> mapM fromTType' persons
          pure $ zip3 p r b
        Left _ -> pure []

      let rideIds = HS.fromList $ map getRideId zippedRides
          results = mkRideItem <$> res'
          uniqueResults = filter (\item -> not $ HS.member (getRideId item) rideIds) results
          allResults = uniqueResults <> zippedRides
      pure $ take limitVal $ sortBy (\a b -> compare b.ride.createdAt a.ride.createdAt) allResults
  where
    getRideId :: RideItem -> Text
    getRideId item = item.ride.id.getId

    castBookingStatusToRideStatus :: Common.BookingStatus -> Ride.RideStatus
    castBookingStatusToRideStatus bookingStatus = case bookingStatus of
      Common.RCOMPLETED -> Ride.COMPLETED
      Common.UPCOMING -> Ride.NEW
      Common.UPCOMING_6HRS -> Ride.NEW
      Common.ONGOING -> Ride.INPROGRESS
      Common.ONGOING_6HRS -> Ride.INPROGRESS
      Common.RCANCELLED -> Ride.CANCELLED

    mkBookingStatusFilter :: [Ride.Ride] -> [Ride.Ride]
    mkBookingStatusFilter rides = case mbBookingStatus of
      Just bookingStatus -> case bookingStatus of
        Common.RCOMPLETED -> [ride | ride <- rides, ride.status == Ride.COMPLETED]
        Common.UPCOMING -> [ride | ride <- rides, ride.status == Ride.NEW && ((ride.createdAt) > addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now)]
        Common.UPCOMING_6HRS -> [ride | ride <- rides, ride.status == Ride.NEW && ride.createdAt <= addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now]
        Common.ONGOING -> [ride | ride <- rides, ride.status == Ride.INPROGRESS && ((ride.rideStartTime) > Just (addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now))]
        Common.RCANCELLED -> [ride | ride <- rides, ride.status == Ride.CANCELLED]
        _ -> rides
      Nothing -> rides

    mkBookingStatusVal ride =
      B.ifThenElse_ (ride.status B.==. B.val_ Ride.COMPLETED) (B.val_ Common.RCOMPLETED) $
        B.ifThenElse_ (ride.status B.==. B.val_ Ride.NEW B.&&. B.not_ (ride.createdAt B.<=. B.val_ (addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now))) (B.val_ Common.UPCOMING) $
          B.ifThenElse_ (ride.status B.==. B.val_ Ride.NEW B.&&. (ride.createdAt B.<=. B.val_ (addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now))) (B.val_ Common.UPCOMING_6HRS) $
            B.ifThenElse_ (ride.status B.==. B.val_ Ride.INPROGRESS B.&&. B.not_ (ride.rideStartTime B.<=. B.val_ (Just $ addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now))) (B.val_ Common.ONGOING) $
              B.ifThenElse_ (ride.status B.==. B.val_ Ride.CANCELLED) (B.val_ Common.RCANCELLED) (B.val_ Common.ONGOING_6HRS)

    mkBookingStatus :: UTCTime -> Ride.Ride -> Common.BookingStatus
    mkBookingStatus now' ride
      | ride.status == Ride.COMPLETED = Common.RCOMPLETED
      | ride.status == Ride.NEW && ((ride.createdAt) > addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now') = Common.UPCOMING
      | ride.status == Ride.NEW && ride.createdAt <= addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now' = Common.UPCOMING_6HRS
      | ride.status == Ride.INPROGRESS && ((ride.rideStartTime) > Just (addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now')) = Common.ONGOING
      | ride.status == Ride.CANCELLED = Common.RCANCELLED
      | otherwise = Common.ONGOING_6HRS

    fst' (x, _, _) = x
    snd' (_, y, _) = y
    thd' (_, _, z) = z

    mkRideItemUsingMaps :: [Ride.Ride] -> [Booking.Booking] -> [Person] -> [RideItem]
    mkRideItemUsingMaps rides bookings persons =
      let bookingMap = HMS.fromList [(booking.id, booking) | booking <- bookings]
          personMap = HMS.fromList [(person.id, person) | person <- persons]
       in mapMaybe
            ( \ride -> do
                booking <- ride.bookingId `HMS.lookup` bookingMap
                person <- booking.riderId `HMS.lookup` personMap
                Just (mkRideItem (person, ride, booking))
            )
            rides

    mkRideItem :: (Person, Ride.Ride, Booking.Booking) -> RideItem
    mkRideItem (person, ride, booking) =
      RideItem
        { bookingStatus = mkBookingStatus now ride,
          rideScheduledAt = booking.startTime,
          bookingDetails = booking.bookingDetails,
          tripCategory = booking.tripCategory,
          isDashboardRequest = booking.isDashboardRequest,
          dashboardAgentId = booking.dashboardAgentId,
          ..
        }

findRiderIdByRideId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Ride -> m (Maybe (Id Person))
findRiderIdByRideId rideId = do
  ride <- findOneWithKV [Se.Is BeamR.id $ Se.Eq $ getId rideId]
  booking <- maybe (pure Nothing) (\ride' -> findOneWithKV [Se.Is BeamB.id $ Se.Eq $ getId (Ride.bookingId ride')]) ride
  pure $ Booking.riderId <$> booking

findBookingDetialsByBookingId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Booking -> m (Maybe Booking)
findBookingDetialsByBookingId bookingId = do
  booking <- findOneWithKV [Se.Is BeamB.id $ Se.Eq $ getId bookingId] >>= fromMaybeM (BookingNotFound $ "for booking id: " <> bookingId.getId)
  let bookingDetails = DRB.bookingDetails booking
  let isOtpRideOrRentalIntercityRide =
        case bookingDetails of
          DRB.OneWaySpecialZoneDetails details -> isJust details.otpCode
          DRB.RentalDetails _ -> True
          DRB.InterCityDetails _ -> True
          _ -> False
  -- A terminal booking is never active, whatever the ACBL cache still says. The cache is written
  -- by QRB.updateStatus and the driver-assignment path, so a missed or lost write leaves a dead id
  -- behind; without this guard the scheduled/rental/intercity branch below hands it back as live
  -- and the rider sees a cancelled booking on Home. Recovery is stateless: it does not matter how
  -- the id went stale.
  if booking.status `elem` DRB.terminalBookingStatus
    then pure Nothing
    else
      if isOtpRideOrRentalIntercityRide || booking.isScheduled
        then pure (Just booking)
        else do
          ride <- findOneWithKV [Se.Is BeamR.bookingId $ Se.Eq $ getId booking.id]
          if isJust ride
            then pure (Just booking)
            else pure Nothing

findOtherActivePartyBooking :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Maybe (Id Person) -> Maybe BookingStatus -> Maybe (Id DC.Client) -> Maybe UTCTime -> Maybe UTCTime -> m [Booking]
findOtherActivePartyBooking mbPersonId mbBookingStatus mbClientId mbFromDate mbToDate = do
  case mbPersonId of
    Just personId -> do
      bookingPartyLink <- QBPL.findOneActivePartyByRiderId personId
      case bookingPartyLink of
        Just bpl -> do
          booking <- maybeToList <$> QB.findById bpl.bookingId
          pure $
            filter
              ( \bk ->
                  (isNothing mbBookingStatus || Just (bk.status) == mbBookingStatus) && (isNothing mbClientId || bk.clientId == mbClientId) && (isNothing mbFromDate || isNothing mbToDate || (fromJust mbFromDate <= bk.createdAt && bk.createdAt <= fromJust mbToDate))
              )
              booking
        Nothing -> pure []
    Nothing -> pure []

findAllByRiderIdAndRide :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Maybe (Id Person) -> Maybe Text -> Maybe Bool -> Maybe Integer -> Maybe Integer -> Maybe Bool -> Maybe BookingStatus -> Maybe (Id DC.Client) -> Maybe UTCTime -> Maybe UTCTime -> [BookingStatus] -> Maybe (Id DMOC.MerchantOperatingCity) -> m ([Booking], [Booking])
findAllByRiderIdAndRide mbPersonId mbAgentId mbOnlyDashboard mbLimit mbOffset mbOnlyActive mbBookingStatus mbClientId mbFromDate mbToDate mbBookingStatusList mbMerchantOperatingCityId = do
  let isOnlyActive = Just True == mbOnlyActive
  let limit' = maybe 10 fromIntegral mbLimit
  let offset' = maybe 0 fromIntegral mbOffset
  bookings' <-
    findAllWithOptionsKV
      [ Se.And
          ( ([Se.Is BeamB.riderId $ Se.Eq (getId $ fromJust mbPersonId) | isJust mbPersonId])
              <> ([Se.Is BeamB.dashboardAgentId $ Se.Eq mbAgentId | isJust mbAgentId])
              -- Positive list so idx_booking_rider_id_status can be used on status; keep in sync with BookingStatus via activeBookingStatus.
              <> ([Se.Is BeamB.status $ Se.In activeBookingStatus | isOnlyActive])
              <> ([Se.Is BeamB.status $ Se.Eq (fromJust mbBookingStatus) | isJust mbBookingStatus])
              <> ([Se.Is BeamB.clientId $ Se.Eq (getId <$> mbClientId) | isJust mbClientId])
              <> ([Se.Is BeamB.createdAt $ Se.GreaterThanOrEq (fromJust mbFromDate) | isJust mbFromDate])
              <> ([Se.Is BeamB.createdAt $ Se.LessThanOrEq (fromJust mbToDate) | isJust mbToDate])
              <> ([Se.Is BeamB.status $ Se.In mbBookingStatusList | not (null mbBookingStatusList)])
              <> ([Se.Is BeamB.isDashboardRequest $ Se.Eq mbOnlyDashboard | isJust mbOnlyDashboard])
              <> ([Se.Is BeamB.merchantOperatingCityId $ Se.Eq (mbMerchantOperatingCityId <&> (.getId)) | isJust mbMerchantOperatingCityId])
          )
      ]
      (if isOnlyActive then Se.Asc BeamB.startTime else Se.Desc BeamB.startTime)
      (Just limit')
      (Just offset')
  otherActivePartyBooking <-
    if isOnlyActive && null bookings'
      then findOtherActivePartyBooking mbPersonId mbBookingStatus mbClientId mbFromDate mbToDate
      else pure []
  let bookings = bookings' <> otherActivePartyBooking
  rides <- findAllWithOptionsKV [Se.And [Se.Is BeamR.bookingId $ Se.In $ getId . DRB.id <$> bookings]] (Se.Desc BeamR.createdAt) Nothing Nothing
  let filteredBookings = matchBookingsWithRides bookings rides
  let filteredB = filterBookingsWithConditions filteredBookings
  pure (take limit' filteredB, bookings')
  where
    matchBookingsWithRides :: [Booking] -> [Ride.Ride] -> [(Booking, Maybe Ride.Ride)]
    matchBookingsWithRides bookings rides =
      [(booking, lookupRide booking rides) | booking <- bookings]
      where
        lookupRide :: Booking -> [Ride.Ride] -> Maybe Ride.Ride
        lookupRide booking = foldr (\ride acc -> if booking.id == ride.bookingId then Just ride else acc) Nothing
    filterBookingsWithConditions :: [(Booking, Maybe Ride.Ride)] -> [Booking]
    filterBookingsWithConditions filteredBookings =
      map fst $ filter (uncurry isBookingValid) filteredBookings
      where
        isBookingValid :: Booking -> Maybe Ride.Ride -> Bool
        isBookingValid booking maybeRide =
          let bookingDetails = DRB.bookingDetails booking
              otpCode =
                case bookingDetails of
                  DRB.OneWaySpecialZoneDetails details -> details.otpCode
                  _ -> Nothing
              isRentalOrInterCity = case bookingDetails of
                DRB.RentalDetails _ -> True
                DRB.InterCityDetails _ -> True
                _ -> False
           in isJust maybeRide || isJust otpCode || isRentalOrInterCity || booking.isScheduled

findAllByRiderIdAndDriverNumber :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r) => Id Person -> Maybe Integer -> Maybe Integer -> Maybe Bool -> Maybe BookingStatus -> Maybe (Id DC.Client) -> DbHash -> m [Ride]
findAllByRiderIdAndDriverNumber (Id personId) mbLimit mbOffset mbOnlyActive mbBookingStatus mbClientId driverNumber = do
  let isOnlyActive = Just True == mbOnlyActive
  let limit' = maybe 10 fromIntegral mbLimit
  let offset' = maybe 0 fromIntegral mbOffset
  bookings <-
    findAllWithOptionsKV
      [ Se.And
          ( [Se.Is BeamB.riderId $ Se.Eq personId]
              <> ([Se.Is BeamB.status $ Se.Not $ Se.In ([DRB.COMPLETED, DRB.CANCELLED] <> DRB.replacedBookingStatuses) | isOnlyActive])
              <> ([Se.Is BeamB.status $ Se.Eq (fromJust mbBookingStatus) | isJust mbBookingStatus])
              <> ([Se.Is BeamB.clientId $ Se.Eq (getId <$> mbClientId) | isJust mbClientId])
          )
      ]
      (Se.Desc BeamB.createdAt)
      (Just limit')
      (Just offset')
  findAllWithOptionsKV [Se.And [Se.Is BeamR.bookingId $ Se.In $ getId . DRB.id <$> bookings, Se.Is BeamR.driverNumberHash $ Se.Eq (Just driverNumber)]] (Se.Desc BeamR.createdAt) (Just limit') (Just offset')

countRidesByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m Int
countRidesByRiderId riderId = do
  booking <- findAllWithKV [Se.Is BeamB.riderId $ Se.Eq $ getId riderId]
  findAllWithKV [Se.And [Se.Is BeamR.bookingId $ Se.In $ getId <$> (DRB.id <$> booking), Se.Is BeamR.status $ Se.Eq Ride.COMPLETED]] <&> length

countRidesFromDateToNowByRiderId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> UTCTime -> m Int
countRidesFromDateToNowByRiderId riderId date = do
  booking <- findAllWithKV [Se.Is BeamB.riderId $ Se.Eq $ getId riderId]
  findAllWithKV [Se.And [Se.Is BeamR.bookingId $ Se.In $ getId <$> (DRB.id <$> booking), Se.Is BeamR.status $ Se.Eq Ride.COMPLETED, Se.Is BeamR.createdAt $ Se.GreaterThan date]] <&> length

updateEditLocationAttempts :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> Maybe Int -> m ()
updateEditLocationAttempts rideId attempts = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.allowedEditLocationAttempts attempts,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateEditPickupLocationAttempts :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> Maybe Int -> m ()
updateEditPickupLocationAttempts rideId attempts = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.allowedEditPickupLocationAttempts attempts,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

driverMobileNumberKey :: DbHash -> ByteString
driverMobileNumberKey driverMobileNumberHash = TE.encodeUtf8 "Ride:DriverMobileNumber:" <> unDbHash driverMobileNumberHash

extractRideIds :: KVDBAnswer [ByteString] -> [Text]
extractRideIds (Right value) = TE.decodeUtf8 <$> value
extractRideIds _ = []

findLatestByDriverPhoneNumber :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r) => Text -> m (Maybe Ride)
findLatestByDriverPhoneNumber driverMobileNumber = do
  driverMobileNumberHash <- getDbHash driverMobileNumber
  let lookupKey = driverMobileNumberKey driverMobileNumberHash
  rideIds_ <- L.runKVDB (localKvRedis meshConfig) $ L.smembers lookupKey
  let rideIds = extractRideIds rideIds_
  logTagDebug "findLatestByDriverPhoneNumber" $ "KVDBAnswer:-" <> show rideIds_ <> ", decoded rideIds:-" <> show rideIds
  case rideIds of
    [] -> do
      logTagError "findLatestByDriverPhoneNumber" $ "Redis Lookup Empty, KVDBAnswer:-" <> show rideIds_ <> ", decoded rideIds:-" <> show rideIds
      findLatestActiveByDriverNumber driverMobileNumber driverMobileNumberHash
    _ -> findLatestActiveByRideIds rideIds
  where
    findLatestActiveByRideIds :: (MonadFlow m, CoreMetrics m, CacheFlow m r, EsqDBFlow m r) => [Text] -> m (Maybe Ride)
    findLatestActiveByRideIds rideIds =
      do
        findAllWithKVAndConditionalDB
          [ Se.And
              [ Se.Is BeamR.id $ Se.In rideIds,
                Se.Is BeamR.status $ Se.Eq Ride.NEW
              ]
          ]
          (Just (Se.Desc BeamR.createdAt))
        <&> listToMaybe

    findLatestActiveByDriverNumber :: (MonadFlow m, CoreMetrics m, CacheFlow m r, EsqDBFlow m r) => Text -> DbHash -> m (Maybe Ride)
    findLatestActiveByDriverNumber driverNum driverNumHash =
      do
        let limit = 1
        findAllWithOptionsKV
          [ Se.And
              [ Se.Or
                  [ Se.Is BeamR.driverNumberHash $ Se.Eq (Just driverNumHash),
                    Se.Is BeamR.driverMobileNumber $ Se.Eq (Just driverNum)
                  ],
                Se.Is BeamR.status $ Se.Eq Ride.NEW
              ]
          ]
          (Se.Desc BeamR.createdAt)
          (Just limit)
          Nothing
        <&> listToMaybe

appendByDriverPhoneNumber :: (MonadFlow m, Hedis.HedisFlow m r, HasField "storeRidesTimeLimit" r Int) => Ride -> m ()
appendByDriverPhoneNumber ride = do
  storeRidesTimeLimit <- asks (.storeRidesTimeLimit)
  whenJust (ride.driverPhoneNumber <&> (.hash)) $ \driverNumberHash -> do
    let lookupKey = driverMobileNumberKey driverNumberHash
        rideId = [TE.encodeUtf8 $ getId ride.id]
        expTime = toInteger storeRidesTimeLimit
    void $
      L.runKVDB (localKvRedis meshConfig) $ do
        void $ L.sadd lookupKey rideId
        L.expire lookupKey expTime

updateshowDriversPreviousRideDropLoc :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Bool -> Id Ride -> m ()
updateshowDriversPreviousRideDropLoc showDriversPreviousRideDropLoc (Kernel.Types.Id.Id id) = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set BeamR.showDriversPreviousRideDropLoc $ Kernel.Prelude.Just showDriversPreviousRideDropLoc, Se.Set BeamR.updatedAt _now] [Se.Is BeamR.id $ Se.Eq id]

updateSafetyJourneyStatus :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> SosJourneyStatus -> m ()
updateSafetyJourneyStatus rideId status = do
  updateOneWithKV
    [ Se.Set BeamR.safetyJourneyStatus $ Just status
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

findOneByBookingId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> m (Maybe Ride)
findOneByBookingId (Id bookingId) = findAllWithOptionsKV [Se.Is BeamR.bookingId $ Se.Eq bookingId] (Se.Desc BeamR.createdAt) (Just 1) Nothing <&> listToMaybe

updateIsSafetyPlus :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> Bool -> m ()
updateIsSafetyPlus rideId isSafetyPlus = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.isSafetyPlus $ Just isSafetyPlus,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateDriverArrivalStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe DriverArrivalStatus -> Id Ride -> m ()
updateDriverArrivalStatus newStatus (Id rideId) = do
  _now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamR.driverArrivalStatus newStatus, Se.Set BeamR.updatedAt _now]
    ( [Se.Is BeamR.id $ Se.Eq rideId]
        -- No status yet counts as the lowest step, matching updateAndNotifyDriverArrivalStatus, so a
        -- ride the tracking service never marked on-the-way can still move straight to REACHED.
        <> maybe [] (\s -> [Se.Or [Se.Is BeamR.driverArrivalStatus $ Se.Eq Nothing, Se.Is BeamR.driverArrivalStatus $ Se.In s]]) possiblePredecessors
    )
  where
    possiblePredecessors =
      case newStatus of
        Just DRIVER_ON_THE_WAY -> Nothing
        Just DRIVER_REACHING -> Just [Just DRIVER_ON_THE_WAY]
        Just DRIVER_REACHED -> Just [Just DRIVER_ON_THE_WAY, Just DRIVER_REACHING]
        Nothing -> Nothing

findCompletedRideByBookingId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> m (Maybe Ride)
findCompletedRideByBookingId (Id bookingId) = findAllWithOptionsKV [Se.Is BeamR.bookingId $ Se.Eq bookingId, Se.Is BeamR.status $ Se.Eq Ride.COMPLETED] (Se.Desc BeamR.createdAt) (Just 1) Nothing <&> listToMaybe

-- | Find most recent ride for a rider (excluding Cash/BoothOnline rides).
-- Used by simplified Get Dues API to check the most recent ride for failed invoices.
-- Filters out Cash and BoothOnline payment instruments since they don't have dues.
-- Uses a single join query (Booking -> Ride) with ORDER BY ride.createdAt DESC, LIMIT 1.
-- Returns (Ride, Booking) to avoid an extra query to the booking table at call sites.
findMostRecentRideForRider :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe (Ride, Booking))
findMostRecentRideForRider (Id personId) = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ 1 $
            B.orderBy_ (\(_booking', ride') -> B.desc_ (BeamR.createdAt ride')) $
              B.filter_'
                -- Include all payment instruments (incl. Cash/BoothOnline): cash rides can carry
                -- pending cancellation dues that must surface in getDueAmount and block new bookings.
                (\(booking', _ride') -> BeamB.riderId booking' B.==?. B.val_ personId)
                do
                  booking' <- B.all_ (BeamCommon.booking BeamCommon.atlasDB)
                  ride' <- B.join_' (BeamCommon.ride BeamCommon.atlasDB) (\r -> BeamR.bookingId r B.==?. BeamB.id booking')
                  pure (booking', ride')
  case res of
    Right rows -> do
      case listToMaybe rows of
        Nothing -> pure Nothing
        Just (booking', ride') -> do
          mbBooking <- fromTType' booking'
          mbRide <- fromTType' ride'
          pure $ (,) <$> mbRide <*> mbBooking
    Left _ -> pure Nothing

updateDriverNumberFromPlaintext :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> EncryptedHashed Text -> m ()
updateDriverNumberFromPlaintext rideId driverNumber =
  updateOneWithKV
    [ Se.Set BeamR.driverNumberEncrypted $ Just (unEncrypted driverNumber.encrypted),
      Se.Set BeamR.driverNumberHash $ Just driverNumber.hash
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

clearPlaintextDriverNumber :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> m ()
clearPlaintextDriverNumber rideId =
  updateOneWithKV
    [Se.Set BeamR.driverMobileNumber Nothing]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

-- | Every ride sharing one BPP ride: the seats of a shared-route run (one ride per rider). 'findByBPPRideId' returns one
-- arbitrary row of these; anything that must reach a particular seat reads them all.
findAllByBPPRideId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id BPPRide -> m [Ride]
findAllByBPPRideId (Id bppRideId) = findAllWithKV [Se.Is BeamR.bppRideId $ Se.Eq bppRideId]

-- | The ride on this BPP ride. A shared-route run's seats all share the BPP ride, each with a ride of its own: one on
-- board (in progress) is given, else one still live, the newest when several are, so a message about the run (a stop
-- reached, the destination reached) resolves to a seat that is on it rather than one still waiting at a later stop.
findByBPPRideId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id BPPRide -> m (Maybe Ride)
findByBPPRideId bppRideId = do
  rides <- findAllByBPPRideId bppRideId
  let live = filter ((/= Ride.CANCELLED) . (.status)) rides
      onBoard = filter ((== Ride.INPROGRESS) . (.status)) live
      newestFirst = sortBy (\a b -> compare b.createdAt a.createdAt)
  pure . listToMaybe . newestFirst $ if not (null onBoard) then onBoard else if null live then rides else live

-- | Stops are read only when hasStops is set, so a stop change on a ride booked without stops sets it.
updateHasStops :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Ride -> Maybe Bool -> m ()
updateHasStops rideId hasStops = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.hasStops hasStops,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]
