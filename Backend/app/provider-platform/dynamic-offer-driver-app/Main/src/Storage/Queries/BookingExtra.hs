module Storage.Queries.BookingExtra where

-- (Day, UTCTime (UTCTime), DT.secondsToDiffTime, utctDay, DT.addDays)

import qualified Data.Aeson as A
import Data.List.Extra (notNull, sortOn)
import Data.Ord (Down (..))
import qualified Data.Time as DT
import qualified Database.Beam as B
import Database.Beam.Postgres (Postgres)
import qualified Domain.Types as DTC
import qualified Domain.Types as DVST
import Domain.Types.Booking
import Domain.Types.DriverQuote as DDQ
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.LocationMapping as DLM
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.RiderDetails (RiderDetails)
import qualified Domain.Types.SearchTry as DST
import qualified EulerHS.Language as L
import EulerHS.Prelude (forM_, whenNothingM_)
import Kernel.Beam.Functions
import qualified Kernel.External.Maps as Maps
import Kernel.Prelude hiding (forM_)
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common hiding (UTCTime)
import qualified Sequelize as Se
import qualified SharedLogic.LocationMapping as SLM
import qualified Storage.Beam.Booking as BeamB
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Queries.DriverQuote as QDQuote
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import Storage.Queries.OrphanInstances.Booking ()
import qualified Tools.Fields as Fields

createBooking' :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Booking -> m ()
createBooking' = createWithKV

createBooking :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Booking -> m ()
createBooking booking = do
  processSingleLocation booking.fromLocation SLM.buildPickUpLocationMapping
  when (notNull booking.stops) $ processMultipleLocations booking.stops
  whenJust booking.toLocation $ \toLocation -> processSingleLocation toLocation SLM.buildDropLocationMapping
  createBooking' booking
  where
    processSingleLocation location locationMappingCreator = do
      locationMap <- locationMappingCreator location.id booking.id.getId DLM.BOOKING (Just booking.providerId) (Just booking.merchantOperatingCityId)
      QLM.create locationMap
      whenNothingM_ (QL.findById location.id) $ do QL.create location

    processMultipleLocations locations = do
      locationMappings <- SLM.buildStopsLocationMapping locations booking.id.getId DLM.BOOKING (Just booking.providerId) (Just booking.merchantOperatingCityId)
      QLM.createMany locationMappings
      locations `forM_` \location ->
        whenNothingM_ (QL.findById location.id) $ do QL.create location

findById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> m (Maybe Booking)
findById (Id bookingId) = findOneWithKV [Se.Is BeamB.id $ Se.Eq bookingId]

findBySTId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DST.SearchTry -> m (Maybe Booking)
findBySTId searchTryId = do
  mbDriverQuote <- QDQuote.findDriverQuoteBySTId searchTryId
  maybe (pure Nothing) (\dQ -> findOneWithKV [Se.Is BeamB.quoteId $ Se.Eq $ getId $ DDQ.id dQ]) mbDriverQuote

findByQuoteId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> m (Maybe Booking)
findByQuoteId quoteId = findAllWithKV [Se.Is BeamB.quoteId $ Se.Eq quoteId] <&> listToMaybe

findByTransactionId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> m (Maybe Booking)
findByTransactionId txnId =
  findAllWithKV [Se.Is BeamB.transactionId $ Se.Eq txnId]
    <&> listToMaybe . sortOn (Down . (.createdAt))

findByTransactionIdAndStatus :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> BookingStatus -> m (Maybe Booking)
findByTransactionIdAndStatus txnId status =
  findOneWithKV [Se.And [Se.Is BeamB.transactionId $ Se.Eq txnId, Se.Is BeamB.status $ Se.Eq status]]

-- | All bookings sharing a transactionId, oldest first. A single transactionId spans
-- multiple bookings across reallocation (bookingId changes, transactionId stays), so this
-- is the basis for reconstructing the reallocation history for an ops/scheduled booking.
findAllByTransactionId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> m [Booking]
findAllByTransactionId txnId =
  findAllWithKV [Se.Is BeamB.transactionId $ Se.Eq txnId]
    <&> sortOn (.createdAt)

findByTransactionIdAndStatuses :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> [BookingStatus] -> m (Maybe Booking)
findByTransactionIdAndStatuses transactionId statusList =
  findAllWithKV
    [ Se.Is BeamB.transactionId $ Se.Eq transactionId,
      Se.Is BeamB.status $ Se.In statusList
    ]
    <&> (listToMaybe . sortOn (Down . (.createdAt)))

findAllByStatusAndDateRange :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> [BookingStatus] -> UTCTime -> UTCTime -> m [Booking]
findAllByStatusAndDateRange merchantOpCityId statuses startTime endTime =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamB.merchantOperatingCityId $ Se.Eq (Just merchantOpCityId.getId),
          Se.Is BeamB.status $ Se.In statuses,
          Se.Is BeamB.startTime $ Se.GreaterThanOrEq startTime,
          Se.Is BeamB.startTime $ Se.LessThanOrEq endTime
        ]
    ]

-- | One BAP's bookings in a city starting in a window, earliest first (the corporate-shuttle runs: bapId "shared-run").
findAllByBapIdAndStartTimeWindow :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Text -> UTCTime -> UTCTime -> m [Booking]
findAllByBapIdAndStartTimeWindow merchantOpCityId bapId from to =
  findAllWithOptionsDb
    [ Se.And
        [ Se.Is BeamB.merchantOperatingCityId $ Se.Eq (Just merchantOpCityId.getId),
          Se.Is BeamB.bapId $ Se.Eq bapId,
          Se.Is BeamB.startTime $ Se.GreaterThanOrEq from,
          Se.Is BeamB.startTime $ Se.LessThanOrEq to
        ]
    ]
    (Se.Asc BeamB.startTime)
    Nothing
    Nothing

findByStatusTripCatSchedulingAndMerchant :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Integer -> Maybe Integer -> Maybe DT.Day -> Maybe DT.Day -> BookingStatus -> Maybe DTC.TripCategory -> [DVST.ServiceTierType] -> Bool -> Id DMOC.MerchantOperatingCity -> Seconds -> m [Booking]
findByStatusTripCatSchedulingAndMerchant mbLimit mbOffset mbFromDay mbToDay status mbTripCategory serviceTiers isScheduled (Id cityId) timeDiffFromUtc = do
  let limitVal = maybe 5 fromInteger mbLimit
      offsetVal = maybe 0 fromInteger mbOffset
  now <- getCurrentTime
  (from, to) <- case (mbFromDay, mbToDay) of
    (Just fromDay, Just toDay) -> pure (DT.UTCTime (DT.addDays (-1) fromDay) (86400 - DT.secondsToDiffTime (toInteger timeDiffFromUtc.getSeconds)), DT.UTCTime toDay (86400 - DT.secondsToDiffTime (toInteger timeDiffFromUtc.getSeconds)))
    (Just fromDay, Nothing) -> pure (DT.UTCTime (DT.addDays (-1) fromDay) (86400 - DT.secondsToDiffTime (toInteger timeDiffFromUtc.getSeconds)), now)
    (Nothing, Just toDay) -> pure (DT.UTCTime (DT.fromGregorian 2020 1 1) 0, DT.UTCTime toDay (86400 - DT.secondsToDiffTime (toInteger timeDiffFromUtc.getSeconds)))
    (Nothing, Nothing) -> pure (DT.UTCTime (DT.fromGregorian 2020 1 1) 0, now)
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is BeamB.startTime $ Se.GreaterThanOrEq from,
          Se.Is BeamB.startTime $ Se.LessThanOrEq to,
          Se.Is BeamB.vehicleVariant $ Se.In serviceTiers,
          Se.Is BeamB.merchantOperatingCityId $ Se.Eq (Just cityId),
          Se.Is BeamB.isScheduled $ Se.Eq (Just isScheduled),
          Se.Is BeamB.status $ Se.Eq status
        ]
          <> [Se.Is BeamB.tripCategory $ Se.Eq mbTripCategory | isJust mbTripCategory]
    ]
    (Se.Desc BeamB.startTime)
    (Just limitVal)
    (Just offsetVal)

updateStatus :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> BookingStatus -> m ()
updateStatus rbId rbStatus = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.status rbStatus, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

-- | The seats a corporate-shuttle run needs (its confirmed riders), when the rider app sends its trip again with a new count.
updateNumberOfPassengers :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Maybe Int -> m ()
updateNumberOfPassengers rbId numberOfPassengers = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.numberOfPassengers numberOfPassengers, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

updateReallocationReset :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> UTCTime -> Bool -> Id Booking -> m ()
updateReallocationReset newQuoteId newStartTime newIsScheduled bookingId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.quoteId newQuoteId,
      Se.Set BeamB.status Domain.Types.Booking.NEW,
      Se.Set BeamB.isScheduled (Just newIsScheduled),
      Se.Set BeamB.startTime newStartTime,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

-- Dynamic-offer reallocation reuses one booking but the assignment is per-driver: persist every
-- driver/tier-dependent field from the re-priced in-mem booking so a cross-tier takeover (a multi-tier
-- search try can reassign to a different tier) can't leave stale tier/toll/safety/distance. The caller
-- builds the record (needs fare policy, config, and the tier lookup); this is the single write.
updateReallocationResetDynamic ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Booking ->
  UTCTime ->
  m ()
updateReallocationResetDynamic booking now =
  updateOneWithKV
    [ Se.Set BeamB.quoteId booking.quoteId,
      Se.Set BeamB.estimatedFare booking.estimatedFare,
      Se.Set BeamB.fareParametersId (getId booking.fareParams.id),
      Se.Set BeamB.estimatedCongestionCharge booking.estimatedCongestionCharge,
      Se.Set BeamB.commission booking.commission,
      Se.Set BeamB.cancellationDuesCommission booking.cancellationDuesCommission,
      Se.Set BeamB.cancellationDuesCommissionTaxBreakup (toJSON <$> booking.cancellationDuesCommissionTaxBreakup),
      Se.Set BeamB.paymentCharge booking.paymentCharge,
      Se.Set BeamB.paymentChargeBearer booking.paymentChargeBearer,
      Se.Set BeamB.discountAmount booking.discountAmount,
      Se.Set BeamB.isPetRide (Just booking.isPetRide),
      Se.Set BeamB.vehicleVariant booking.vehicleServiceTier,
      Se.Set BeamB.vehicleServiceTierName (Just booking.vehicleServiceTierName),
      Se.Set BeamB.vehicleServiceTierSeatingCapacity booking.vehicleServiceTierSeatingCapacity,
      Se.Set BeamB.vehicleServiceTierAirConditioned booking.vehicleServiceTierAirConditioned,
      Se.Set BeamB.isAirConditioned booking.isAirConditioned,
      Se.Set BeamB.isSafetyPlus (Just booking.isSafetyPlus),
      Se.Set BeamB.distanceToPickup (realToFrac <$> booking.distanceToPickup),
      Se.Set BeamB.tollCharges booking.tollCharges,
      Se.Set BeamB.tollIds booking.tollIds,
      Se.Set BeamB.tollNames booking.tollNames,
      Se.Set BeamB.coinsRewardedOnGoldTierRide booking.coinsRewardedOnGoldTierRide,
      Se.Set BeamB.preferenceMatchScore booking.preferenceMatchScore,
      Se.Set BeamB.isAutoAccepted booking.isAutoAccepted,
      Se.Set BeamB.dqDurationToPickup booking.dqDurationToPickup,
      Se.Set BeamB.status booking.status,
      Se.Set BeamB.startTime booking.startTime,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId booking.id)]

updateStop :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Maybe Text -> m ()
updateStop bookingId stopLocationId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.stopLocationId stopLocationId,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateStopArrival :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> m ()
updateStopArrival bookingId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.stopLocationId Nothing,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

-- | Stops are read only when hasStops is set (Transformers.Booking.getStops), so a stop change on a booking
-- made without stops sets it.
updateHasStops :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Maybe Bool -> m ()
updateHasStops bookingId hasStops = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.hasStops hasStops,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateRentalStops :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> Maybe Text -> m ()
updateRentalStops bookingId nextStopLocationId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.stopLocationId nextStopLocationId,
      Se.Set BeamB.hasStops (Just True),
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateRiderIdAndConsentSnapshot :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Id RiderDetails -> Maybe Bool -> m ()
updateRiderIdAndConsentSnapshot rbId riderId consent = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.riderId $ Just $ getId riderId,
      Se.Set BeamB.numberShareConsent consent,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId rbId)]

updateRiderName :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Text -> m ()
updateRiderName bookingId riderName = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set BeamB.riderName $ Just riderName, Se.Set BeamB.updatedAt now] [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateMultipleById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => HighPrecMoney -> Maybe HighPrecMeters -> Maybe Meters -> Maybe Seconds -> Maybe Seconds -> Text -> Id Booking -> m ()
updateMultipleById estimatedFare maxEstimatedDistance estimatedDistance mbEstimatedDuration estimatedStaticDuration fareParametersId bookingId = do
  now <- getCurrentTime
  let durationSets = case mbEstimatedDuration of
        Just estimatedDuration -> [Se.Set BeamB.estimatedDuration (Just estimatedDuration), Se.Set BeamB.estimatedStaticDuration estimatedStaticDuration]
        Nothing -> []
  updateOneWithKV
    ( [ Se.Set BeamB.estimatedFare estimatedFare,
        Se.Set BeamB.maxEstimatedDistance maxEstimatedDistance,
        Se.Set BeamB.estimatedDistance estimatedDistance,
        Se.Set BeamB.fareParametersId fareParametersId,
        Se.Set BeamB.updatedAt now
      ]
        <> durationSets
    )
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateVehicleServiceTierAndFare :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Booking -> m ()
updateVehicleServiceTierAndFare booking = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.vehicleVariant booking.vehicleServiceTier,
      Se.Set BeamB.fareParametersId (getId booking.fareParams.id),
      Se.Set BeamB.estimatedFare booking.estimatedFare,
      Se.Set BeamB.vehicleServiceTierName (Just booking.vehicleServiceTierName),
      Se.Set BeamB.quoteId booking.quoteId,
      Se.Set BeamB.estimatedCongestionCharge booking.estimatedCongestionCharge,
      Se.Set BeamB.vehicleServiceTierAirConditioned booking.vehicleServiceTierAirConditioned,
      Se.Set BeamB.vehicleServiceTierSeatingCapacity booking.vehicleServiceTierSeatingCapacity,
      Se.Set BeamB.isAirConditioned booking.isAirConditioned,
      Se.Set BeamB.commission booking.commission,
      Se.Set BeamB.cancellationDuesCommission booking.cancellationDuesCommission,
      Se.Set BeamB.cancellationDuesCommissionTaxBreakup (toJSON <$> booking.cancellationDuesCommissionTaxBreakup),
      Se.Set BeamB.paymentCharge booking.paymentCharge,
      Se.Set BeamB.paymentChargeBearer booking.paymentChargeBearer,
      Se.Set BeamB.discountAmount booking.discountAmount,
      Se.Set BeamB.tollCharges booking.tollCharges,
      Se.Set BeamB.tollIds booking.tollIds,
      Se.Set BeamB.tollNames booking.tollNames,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId booking.id)]

updateSpecialZoneOtpCode :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Text -> m ()
updateSpecialZoneOtpCode bookingId specialZoneOtpCode = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.specialZoneOtpCode $ Just specialZoneOtpCode, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateNumberOfLuggagesAndFare ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id Booking ->
  Maybe Int ->
  Id DFP.FareParameters ->
  HighPrecMoney ->
  m ()
updateNumberOfLuggagesAndFare bookingId mbNumberOfLuggages fareParamsId newEstimatedFare = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamB.numberOfLuggages mbNumberOfLuggages,
      Se.Set BeamB.fareParametersId (getId fareParamsId),
      Se.Set BeamB.estimatedFare newEstimatedFare,
      Se.Set BeamB.updatedAt now
    ]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

findStuckBookings ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Merchant ->
  DMOC.MerchantOperatingCity ->
  [Id Booking] ->
  UTCTime ->
  m [Id Booking]
findStuckBookings merchant moCity bookingIds now = do
  let updatedTimestamp = addUTCTime (- (6 * 60 * 60)) now
  (Domain.Types.Booking.id <$>)
    <$> findAllWithDb
      [ Se.And
          [ Se.Is BeamB.providerId (Se.Eq merchant.id.getId),
            Se.Is BeamB.id (Se.In (getId <$> bookingIds)),
            Se.Is BeamB.status (Se.In [NEW, TRIP_ASSIGNED]),
            Se.Is BeamB.createdAt (Se.LessThanOrEq updatedTimestamp),
            Se.Is BeamB.tripCategory $ Se.In [Nothing, Just (DTC.OneWay DTC.OneWayOnDemandDynamicOffer), Just (DTC.OneWay DTC.OneWayOnDemandStaticOffer), Just (DTC.OneWay DTC.OneWayRideOtp)],
            Se.Or
              ( [Se.Is BeamB.merchantOperatingCityId $ Se.Eq $ Just (getId moCity.id)]
                  <> [Se.Is BeamB.merchantOperatingCityId $ Se.Eq Nothing | moCity.city == merchant.city]
              )
          ]
      ]

findBookingBySpecialZoneOTPAndCity :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> Text -> UTCTime -> Int -> m (Maybe Booking)
findBookingBySpecialZoneOTPAndCity cityId otpCode now specialZoneBookingOtpExpiry = do
  let otpExpiryCondition = addUTCTime (- (fromIntegral specialZoneBookingOtpExpiry * 60) :: NominalDiffTime) now
  findOneWithKVRedis [Se.And [Se.Is BeamB.specialZoneOtpCode $ Se.Eq (Just otpCode), Se.Is BeamB.merchantOperatingCityId $ Se.Eq (Just cityId), Se.Is BeamB.createdAt $ Se.GreaterThanOrEq otpExpiryCondition, Se.Is BeamB.status $ Se.Eq NEW]]

findBookingBySpecialZoneOTP :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> Text -> UTCTime -> Int -> m (Maybe Booking)
findBookingBySpecialZoneOTP merchantId otpCode now specialZoneBookingOtpExpiry = do
  let otpExpiryCondition = addUTCTime (- (fromIntegral specialZoneBookingOtpExpiry * 60) :: NominalDiffTime) now
  findOneWithKVRedis [Se.And [Se.Is BeamB.specialZoneOtpCode $ Se.Eq (Just otpCode), Se.Is BeamB.providerId $ Se.Eq merchantId, Se.Is BeamB.createdAt $ Se.GreaterThanOrEq otpExpiryCondition, Se.Is BeamB.status $ Se.Eq NEW]]

-- | A corporate shuttle run dropped by a session reset (SharedLogic.SharedRun.Materialise.dropPlannedRuns).
deleteSharedRunBooking :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> m ()
deleteSharedRunBooking bookingId = deleteWithKV [Se.Is BeamB.id $ Se.Eq bookingId.getId]

cancelBookings :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Booking] -> UTCTime -> m ()
cancelBookings bookingIds now =
  updateWithKV
    [Se.Set BeamB.status CANCELLED, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.In $ getId <$> bookingIds)]

findFareForCancelledBookings :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Booking] -> m HighPrecMoney
findFareForCancelledBookings bookingIds = findAllWithKV [Se.And [Se.Is BeamB.status $ Se.Eq CANCELLED, Se.Is BeamB.id $ Se.In $ getId <$> bookingIds]] <&> sum . map Domain.Types.Booking.estimatedFare

findAllByIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Booking] -> m [Booking]
findAllByIds [] = pure []
findAllByIds bookingIds = findAllWithKV [Se.Is BeamB.id $ Se.In $ getId <$> bookingIds]

-- RSF E4: bookings among these ids that this BAP made and paid online (a cash ride is collected by the
-- driver, so the BAP never settles it). Both instrument conditions are spelled out so Postgres and KV agree.
findAllOnlineByIdsAndBapId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> [Id Booking] -> Text -> m [Booking]
findAllOnlineByIdsAndBapId _ [] _ = pure []
findAllOnlineByIdsAndBapId merchantId bookingIds bapId =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamB.id $ Se.In $ getId <$> bookingIds,
          Se.Is BeamB.providerId $ Se.Eq merchantId.getId,
          Se.Is BeamB.bapId $ Se.Eq bapId,
          Se.Is BeamB.paymentInstrument $ Se.Not (Se.Eq Nothing),
          Se.Is BeamB.paymentInstrument $ Se.Not (Se.Eq (Just DMPM.Cash))
        ]
    ]

-- RSF: a merchant's completed online (non-cash) bookings created in [from, to).
findAllCompletedOnlineByProviderAndCreatedAtRange :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> UTCTime -> UTCTime -> m [Booking]
findAllCompletedOnlineByProviderAndCreatedAtRange merchantId from to =
  findAllWithKV [Se.And (completedOnlineInRange merchantId from to Nothing Nothing [])]

-- RSF missed orders: one page of the merchant's completed online bookings created in [from, to), newest first,
-- leaving out the given (already claimed) ids, optionally one BAP's or one booking (a ride id search). The query applies the limit and offset.
findCompletedOnlinePageByProviderAndCreatedAtRange :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> UTCTime -> UTCTime -> Maybe Text -> Maybe (Id Booking) -> [Id Booking] -> Int -> Int -> m [Booking]
findCompletedOnlinePageByProviderAndCreatedAtRange merchantId from to mbBapId mbBookingId excluded limit offset =
  findAllWithOptionsKV
    [Se.And (completedOnlineInRange merchantId from to mbBapId mbBookingId excluded)]
    (Se.Desc BeamB.createdAt)
    (Just limit)
    (Just offset)

-- The same filter as the page above, counted in the database (KV has no count).
countCompletedOnlineByProviderAndCreatedAtRange :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> UTCTime -> UTCTime -> Maybe Text -> Maybe (Id Booking) -> [Id Booking] -> m Int
countCompletedOnlineByProviderAndCreatedAtRange merchantId from to mbBapId mbBookingId excluded = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.aggregate_ (\_ -> B.as_ @Int B.countAll_) $
            B.filter_'
              ( \booking ->
                  B.sqlBool_ (BeamB.providerId booking B.==. B.val_ merchantId.getId)
                    B.&&?. B.sqlBool_ (BeamB.status booking B.==. B.val_ COMPLETED)
                    B.&&?. B.sqlBool_ (B.isJust_ (BeamB.paymentInstrument booking))
                    B.&&?. (BeamB.paymentInstrument booking B./=?. B.val_ (Just DMPM.Cash))
                    B.&&?. B.sqlBool_ (BeamB.createdAt booking B.>=. B.val_ from)
                    B.&&?. B.sqlBool_ (BeamB.createdAt booking B.<. B.val_ to)
                    B.&&?. maybe (B.sqlBool_ (B.val_ True)) (\bapId -> B.sqlBool_ (BeamB.bapId booking B.==. B.val_ bapId)) mbBapId
                    B.&&?. maybe (B.sqlBool_ (B.val_ True)) (\bookingId -> B.sqlBool_ (BeamB.id booking B.==. B.val_ bookingId.getId)) mbBookingId
                    B.&&?. (if null excluded then B.sqlBool_ (B.val_ True) else B.sqlBool_ (B.not_ (BeamB.id booking `B.in_` map (B.val_ . getId) excluded)))
              )
              $ B.all_ (BeamCommon.booking BeamCommon.atlasDB)
  -- a failed count is an error, not "no bookings": a 0 would hide the missed orders
  case res of
    Left err -> throwError $ InternalError ("RSF missed-orders count failed: " <> show err)
    Right rows -> pure $ fromMaybe 0 (listToMaybe rows)

completedOnlineInRange :: Id Merchant -> UTCTime -> UTCTime -> Maybe Text -> Maybe (Id Booking) -> [Id Booking] -> [Se.Clause Postgres BeamB.BookingT]
completedOnlineInRange merchantId from to mbBapId mbBookingId excluded =
  [ Se.Is BeamB.providerId $ Se.Eq merchantId.getId,
    Se.Is BeamB.status $ Se.Eq COMPLETED,
    Se.Is BeamB.paymentInstrument $ Se.Not (Se.Eq Nothing),
    Se.Is BeamB.paymentInstrument $ Se.Not (Se.Eq (Just DMPM.Cash)),
    Se.Is BeamB.createdAt $ Se.GreaterThanOrEq from,
    Se.Is BeamB.createdAt $ Se.LessThan to
  ]
    <> [Se.Is BeamB.bapId $ Se.Eq bapId | Just bapId <- [mbBapId]]
    <> [Se.Is BeamB.id $ Se.Eq bookingId.getId | Just bookingId <- [mbBookingId]]
    <> [Se.Is BeamB.id $ Se.Not (Se.In (map getId excluded)) | not (null excluded)]

findLastCancelledByRiderId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id RiderDetails -> m (Maybe Booking)
findLastCancelledByRiderId riderDetailsId =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is BeamB.riderId (Se.Eq (Just riderDetailsId.getId)),
          Se.Is BeamB.status (Se.Eq CANCELLED)
        ]
    ]
    (Se.Desc BeamB.createdAt)
    (Just 1)
    Nothing
    <&> listToMaybe

updatePaymentId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Text -> m ()
updatePaymentId bookingId paymentId = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.paymentId $ Just paymentId, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateDiscountAmount :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> HighPrecMoney -> m ()
updateDiscountAmount bookingId discount = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.discountAmount $ Just discount, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateBookingDeposit :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe HighPrecMoney -> Id Booking -> m ()
updateBookingDeposit bookingDeposit bookingId = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.bookingDeposit bookingDeposit, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateCustomerLanguage :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Maps.Language -> m ()
updateCustomerLanguage bookingId lang = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.customerLanguage $ Just lang, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

findBookingsFromDB :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [Id Booking] -> m [Booking]
findBookingsFromDB bookingIds = findAllWithKV [Se.Is BeamB.id $ Se.In (getId <$> bookingIds)]

findByIds ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Id Booking] ->
  m [Booking]
findByIds bookingIds = do
  findAllWithKV [Se.Is BeamB.id $ Se.In $ getId <$> bookingIds]

updateExotelCallDeclinedTime :: (MonadFlow m, EsqDBFlow m r) => Id Booking -> m ()
updateExotelCallDeclinedTime bookingId = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.exotelDeclinedCallStatusReceivingTime $ Just now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateReconciliationStatus :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Maybe A.Value -> m ()
updateReconciliationStatus bookingId reconciliationStatus = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.reconciliationStatus reconciliationStatus, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateSearchTryId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Id DST.SearchTry -> m ()
updateSearchTryId bookingId searchTryId = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.searchTryId $ Just $ getId searchTryId, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateDqDurationToPickup :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Seconds -> m ()
updateDqDurationToPickup bookingId durationToPickup = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.dqDurationToPickup $ Just durationToPickup, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateLedgerWriteMode :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Maybe Bool -> m ()
updateLedgerWriteMode bookingId ledgerWriteMode = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.ledgerWriteMode ledgerWriteMode, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]

updateFinanceInvoiceId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> Maybe Text -> m ()
updateFinanceInvoiceId bookingId financeInvoiceId = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamB.financeInvoiceId financeInvoiceId, Se.Set BeamB.updatedAt now]
    [Se.Is BeamB.id (Se.Eq $ getId bookingId)]
