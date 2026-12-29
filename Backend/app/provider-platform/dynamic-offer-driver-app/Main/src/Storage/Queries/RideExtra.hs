{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.RideExtra where

import qualified "this" API.Types.ProviderPlatform.Management.Ride as Common
import Control.Monad.Extra hiding (fromMaybeM, whenJust)
import qualified Data.Aeson as Ae
import Data.Aeson.Types (parseMaybe)
import Data.Either
import qualified Data.HashMap.Strict as HMS
import qualified Data.HashMap.Strict as HashMap
import qualified Data.HashSet as HS
import Data.Int
import Data.List (zip6)
import Data.List.Extra (notNull)
import Data.Maybe
import qualified Data.Text as T
import Data.Time hiding (getCurrentTime, secondsToNominalDiffTime)
import qualified Database.Beam as B
import Database.Beam.Backend (autoSqlValueSyntax)
import qualified Database.Beam.Backend as BeamBackend
import Database.Beam.Postgres
import Domain.Types as DTC
import Domain.Types.Booking as Booking
import Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.DriverGoHomeRequest as DDGR
import Domain.Types.DriverInformation
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.FarePolicy as DFP
import qualified Domain.Types.FleetOwnerInformation as DFOI
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.LocationMapping as DLM
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.Person
import Domain.Types.Ride as DDR
import Domain.Types.Ride as DR
import Domain.Types.Ride as Ride
import qualified Domain.Types.Ride as DRide
import Domain.Types.RideDetails as RideDetails
import Domain.Types.RiderDetails as RiderDetails
import qualified Domain.Types.SubscriptionPurchase as DSP
import qualified Domain.Types.VehicleRegistrationCertificate as DVRC
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (all, elem, forM_, id, length, null, sum, traverse_, whenJust)
import IssueManagement.Domain.Types.MediaFile as DMF
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.External.Maps.Types (LatLong)
import qualified Kernel.External.Maps.Types as Fields
import Kernel.Prelude hiding (foldl', map)
import Kernel.Types.Id
import Kernel.Types.SlidingWindowCounters (PeriodType (Days), SlidingWindowOptions (SlidingWindowOptions))
import Kernel.Utils.Common hiding (Days)
import qualified Kernel.Utils.SlidingWindowCounters as SWC
import qualified Lib.Finance.Domain.Types.Account as FinanceAccount
import qualified Lib.Finance.Domain.Types.LedgerEntry as FinanceLedgerEntry
import qualified Lib.Finance.Storage.Beam.LedgerEntry as Fields
import Lib.Finance.Storage.Queries.LedgerEntry ()
import qualified Lib.Payment.Domain.Types.PayoutRequest as DPR
import qualified Lib.Payment.Storage.Queries.PayoutRequest as QPR
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified Safety.Domain.Types.Sos as SafetySos
import qualified Sequelize as Se
import SharedLogic.Finance.RideInvoice (isFinalRideOfBooking, rideFinanceInvoiceId)
import qualified SharedLogic.LocationMapping as SLM
import qualified Storage.Beam.Booking as BeamB
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.DriverInformation as BeamDI
import Storage.Beam.Finance ()
import qualified Storage.Beam.FleetOwnerInformation as BeamFOI
import qualified Storage.Beam.Payment ()
import qualified Storage.Beam.Person as BeamP
import qualified Storage.Beam.Ride as BeamR
import qualified Storage.Beam.RideDetails as BeamRD
import qualified Storage.Beam.RiderDetails as BeamRDR
import qualified Storage.Beam.VehicleRegistrationCertificate as BeamVRC
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import Storage.Queries.OrphanInstances.DriverInformation ()
import Storage.Queries.OrphanInstances.FleetOwnerInformation ()
import Storage.Queries.OrphanInstances.Person ()
import Storage.Queries.OrphanInstances.Ride ()
import Storage.Queries.OrphanInstances.VehicleRegistrationCertificate ()
import Storage.Queries.RideDetails ()
import Storage.Queries.RiderDetails ()
import Tools.Error

data DatabaseWith2 table1 table2 f = DatabaseWith2
  { dwTable1 :: f (B.TableEntity table1),
    dwTable2 :: f (B.TableEntity table2)
  }
  deriving (Generic, B.Database be)

data DatabaseWith4 table1 table2 table3 table4 f = DatabaseWith4
  { dwTable1 :: f (B.TableEntity table1),
    dwTable2 :: f (B.TableEntity table2),
    dwTable3 :: f (B.TableEntity table3),
    dwTable4 :: f (B.TableEntity table4)
  }
  deriving (Generic, B.Database be)

createRide' :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Ride -> m ()
createRide' = createWithKV

createRide :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Ride -> m ()
createRide ride = do
  processSingleLocation ride.fromLocation SLM.buildPickUpLocationMapping
  when (notNull ride.stops) $ processMultipleLocations ride.stops
  whenJust ride.toLocation $ \toLocation -> processSingleLocation toLocation SLM.buildDropLocationMapping
  createRide' ride
  where
    processSingleLocation location locationMappingCreator = do
      locationMap <- locationMappingCreator location.id ride.id.getId DLM.RIDE ride.merchantId (Just ride.merchantOperatingCityId)
      QLM.create locationMap
      whenNothingM_ (QL.findById location.id) $ do QL.create location

    processMultipleLocations locations = do
      -- a shared-route run's stops keep the booking's order numbers, which have gaps once a stop has left the run
      orders <- if DTC.isSharedRouteTrip ride.tripCategory then map (\mapping -> (mapping.locationId, mapping.order)) <$> QLM.getLatestStopsByEntityId ride.bookingId.getId else pure []
      locationMappings <- forM (zip locations [1 ..]) $ \(location, position) ->
        SLM.buildStopLocationMapping location ride.id.getId DLM.RIDE ride.merchantId (Just ride.merchantOperatingCityId) (fromMaybe position (lookup location.id orders))
      QLM.createMany locationMappings
      locations `forM_` \location ->
        whenNothingM_ (QL.findById location.id) $ do QL.create location

findById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> m (Maybe Ride)
findById (Id rideId) = findOneWithKV [Se.Is BeamR.id $ Se.Eq rideId]

-- | A ride as its row is stored, without the other tables that building a 'Ride' reads (location mappings, locations).
newtype RideRow = RideRow BeamR.Ride

-- | 'FromTType'' lets a table have one domain type only, and that is 'Ride'; the scheduler's class does not.
instance FromTType'' BeamR.Ride RideRow where
  fromTType'' = pure . Just . RideRow

findRowById :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> m (Maybe RideRow)
findRowById (Id rideId) = findOneWithKVScheduler [Se.Is BeamR.id $ Se.Eq rideId]

-- | What 'findById' gives for this row.
rideFromRow :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => RideRow -> m (Maybe Ride)
rideFromRow (RideRow row) = fromTType' row

rowId :: RideRow -> Id Ride
rowId (RideRow row) = Id $ BeamR.id row

rowBookingId :: RideRow -> Id Booking
rowBookingId (RideRow row) = Id $ BeamR.bookingId row

rowDriverId :: RideRow -> Id Person
rowDriverId (RideRow row) = Id $ BeamR.driverId row

rowMerchantOperatingCityId :: RideRow -> Maybe (Id MerchantOperatingCity)
rowMerchantOperatingCityId (RideRow row) = Id <$> BeamR.merchantOperatingCityId row

-- | The ride 'rideFromRow' would build from the latest row, apart from its locations, given the ride built from the
-- loaded row. Nothing if any column has changed other than the ones a location update or a ride end writes: those are
-- copied from row to ride as they are, so the two lists below must name the same fields.
applyTrackingChanges :: RideRow -> RideRow -> Ride -> Maybe Ride
applyTrackingChanges (RideRow loaded) (RideRow latest) ride
  | toJSON loadedWithChanges == toJSON latest = Just rideWithChanges
  | otherwise = Nothing
  where
    loadedWithChanges :: BeamR.Ride
    loadedWithChanges =
      loaded
        { BeamR.distanceCalculationFailed = BeamR.distanceCalculationFailed latest,
          BeamR.driverDeviatedFromRoute = BeamR.driverDeviatedFromRoute latest,
          BeamR.driverDeviatedToTollRoute = BeamR.driverDeviatedToTollRoute latest,
          BeamR.driverGpsTurnedOff = BeamR.driverGpsTurnedOff latest,
          BeamR.numberOfDeviation = BeamR.numberOfDeviation latest,
          BeamR.numberOfOsrmSnapToRoadCalls = BeamR.numberOfOsrmSnapToRoadCalls latest,
          BeamR.numberOfSelfTuned = BeamR.numberOfSelfTuned latest,
          BeamR.numberOfSnapToRoadCalls = BeamR.numberOfSnapToRoadCalls latest,
          BeamR.passedThroughDestination = BeamR.passedThroughDestination latest,
          BeamR.routeDeviatedAtRideEnd = BeamR.routeDeviatedAtRideEnd latest,
          BeamR.safetyAlertTriggered = BeamR.safetyAlertTriggered latest,
          BeamR.tollCharges = BeamR.tollCharges latest,
          BeamR.tollIds = BeamR.tollIds latest,
          BeamR.tollNames = BeamR.tollNames latest,
          BeamR.traveledDistance = BeamR.traveledDistance latest,
          BeamR.uiDistanceCalculationWithAccuracy = BeamR.uiDistanceCalculationWithAccuracy latest,
          BeamR.uiDistanceCalculationWithoutAccuracy = BeamR.uiDistanceCalculationWithoutAccuracy latest,
          BeamR.updatedAt = BeamR.updatedAt latest
        }
    rideWithChanges =
      ride
        { DRide.distanceCalculationFailed = BeamR.distanceCalculationFailed latest,
          DRide.driverDeviatedFromRoute = BeamR.driverDeviatedFromRoute latest,
          DRide.driverDeviatedToTollRoute = BeamR.driverDeviatedToTollRoute latest,
          DRide.driverGpsTurnedOff = BeamR.driverGpsTurnedOff latest,
          DRide.numberOfDeviation = BeamR.numberOfDeviation latest,
          DRide.numberOfOsrmSnapToRoadCalls = BeamR.numberOfOsrmSnapToRoadCalls latest,
          DRide.numberOfSelfTuned = BeamR.numberOfSelfTuned latest,
          DRide.numberOfSnapToRoadCalls = BeamR.numberOfSnapToRoadCalls latest,
          DRide.passedThroughDestination = BeamR.passedThroughDestination latest,
          DRide.routeDeviatedAtRideEnd = BeamR.routeDeviatedAtRideEnd latest,
          DRide.safetyAlertTriggered = BeamR.safetyAlertTriggered latest,
          DRide.tollCharges = BeamR.tollCharges latest,
          DRide.tollIds = BeamR.tollIds latest,
          DRide.tollNames = BeamR.tollNames latest,
          DRide.traveledDistance = BeamR.traveledDistance latest,
          DRide.uiDistanceCalculationWithAccuracy = BeamR.uiDistanceCalculationWithAccuracy latest,
          DRide.uiDistanceCalculationWithoutAccuracy = BeamR.uiDistanceCalculationWithoutAccuracy latest,
          DRide.updatedAt = BeamR.updatedAt latest
        }

findAllRidesByDriverId ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id Person ->
  m [Ride]
findAllRidesByDriverId (Id driverId) = findAllWithKV [Se.Is BeamR.driverId $ Se.Eq driverId]

-- Bookings this driver cancelled, from the per-ride columns; DB read to match the BCR half's staleness.
findCancelledBookingIdsByDriver :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m [Id Booking]
findCancelledBookingIdsByDriver (Id driverId) =
  findAllWithDb [Se.And [Se.Is BeamR.driverId $ Se.Eq driverId, Se.Is BeamR.cancelledBy $ Se.Eq (Just (show DBCR.ByDriver))]] <&> (DRide.bookingId <$>)

findCompletedRideByGHRId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DDGR.DriverGoHomeRequest -> m (Maybe Ride)
findCompletedRideByGHRId (Id ghrId) = findAllWithKVAndConditionalDB [Se.And [Se.Is BeamR.driverGoHomeRequestId $ Se.Eq (Just ghrId), Se.Is BeamR.status $ Se.Eq DRide.COMPLETED]] (Just (Se.Desc BeamR.createdAt)) <&> listToMaybe

findNewOrInProgressRideByGHRId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DDGR.DriverGoHomeRequest -> m (Maybe Ride)
findNewOrInProgressRideByGHRId (Id ghrId) = findAllWithKVAndConditionalDB [Se.And [Se.Is BeamR.driverGoHomeRequestId $ Se.Eq (Just ghrId), Se.Is BeamR.status $ Se.In [DRide.NEW, DRide.INPROGRESS]]] (Just (Se.Desc BeamR.createdAt)) <&> listToMaybe

isNudgeRide :: Ride -> Bool
isNudgeRide ride = fromMaybe False $ do
  meta <- ride.nudgeRideMetadata
  parseMaybe (Ae.withObject "nudgeRideMetadata" (Ae..: "isNudgeRide")) meta

findActiveByRBId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> m (Maybe Ride)
findActiveByRBId (Id rbId) =
  fmap (>>= \r -> if isNudgeRide r then Nothing else Just r) $
    findOneWithKV [Se.And [Se.Is BeamR.bookingId $ Se.Eq rbId, Se.Is BeamR.status $ Se.Not $ Se.Eq Ride.CANCELLED]]

findAllRidesWithSeConditionsCreatedAtDesc :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Se.Clause Postgres BeamR.RideT] -> m [Ride]
findAllRidesWithSeConditionsCreatedAtDesc conditions = findAllWithOptionsKV conditions (Se.Desc BeamR.createdAt) Nothing Nothing

findAllDriverInfromationFromRides :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Ride] -> m [DriverInformation]
findAllDriverInfromationFromRides rides = findAllWithKV [Se.And [Se.Is BeamDI.driverId $ Se.In $ getId . DR.driverId <$> rides]]

findAllBookingsWithSeConditions :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Se.Clause Postgres BeamB.BookingT] -> m [Booking]
findAllBookingsWithSeConditions = findAllWithKV

findAllBookingsWithSeConditionsCreatedAtDesc :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Se.Clause Postgres BeamB.BookingT] -> m [Booking]
findAllBookingsWithSeConditionsCreatedAtDesc conditions = findAllWithOptionsKV conditions (Se.Desc BeamB.createdAt) Nothing Nothing

findAllRidesWithSeConditions :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Se.Clause Postgres BeamR.RideT] -> m [Ride]
findAllRidesWithSeConditions = findAllWithKV

findAllRidesBookingsByRideId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> [Id Ride] -> m [(Ride, Booking)]
findAllRidesBookingsByRideId (Id merchantId) rideIds = do
  rides <- findAllRidesWithSeConditions [Se.Is BeamR.id $ Se.In $ getId <$> rideIds]
  let bookingSeCondition =
        [ Se.And
            [ Se.Is BeamB.id $ Se.In $ getId . DR.bookingId <$> rides,
              Se.Is BeamB.providerId $ Se.Eq merchantId
            ]
        ]
  bookings <- findAllBookingsWithSeConditions bookingSeCondition
  let rideBooking = foldl' (getRideWithBooking bookings) [] rides
  pure rideBooking
  where
    getRideWithBooking bookings acc ride' =
      let bookings' = filter (\x -> x.id == ride'.bookingId) bookings
       in acc <> ((ride',) <$> bookings')

findOneByBookingId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> m (Maybe Ride)
findOneByBookingId (Id bookingId) = findAllWithKVAndConditionalDB [Se.Is BeamR.bookingId $ Se.Eq bookingId] (Just (Se.Desc BeamR.createdAt)) <&> listToMaybe

findAllByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Maybe Integer -> Maybe Integer -> Maybe Bool -> [Ride.RideStatus] -> Maybe Day -> Maybe Int -> Seconds -> m [(Ride, Booking)]
findAllByDriverId (Id driverId) mbLimit mbOffset mbOnlyActive rideStatuses mbDay mbNumOfDays timeDiffFromUtc = do
  let limitVal = maybe 10 fromInteger mbLimit
      offsetVal = maybe 0 fromInteger mbOffset
      isOnlyActive = Just True == mbOnlyActive
      startDay = mbDay
      endDay = addDays . fromIntegral <$> mbNumOfDays <*> startDay
  let dateFilters = case (startDay, endDay) of
        (Just sd, Just ed) ->
          [ Se.And
              [ Se.Is BeamR.createdAt $ Se.GreaterThanOrEq (minDayTime sd),
                Se.Is BeamR.createdAt $ Se.LessThanOrEq (maxDayTime ed)
              ]
          ]
        (Just sd, Nothing) ->
          [ Se.And
              [ Se.Is BeamR.createdAt $ Se.GreaterThanOrEq (minDayTime sd),
                Se.Is BeamR.createdAt $ Se.LessThanOrEq (maxDayTime sd)
              ]
          ]
        _ -> []
  rides <-
    findAllWithOptionsKV
      [ Se.And
          ( [Se.Is BeamR.driverId $ Se.Eq driverId]
              <> if isOnlyActive
                then [Se.Is BeamR.status $ Se.Not $ Se.In [Ride.COMPLETED, Ride.CANCELLED]]
                else
                  []
                    <> ([Se.Is BeamR.status $ Se.In rideStatuses | not (null rideStatuses)])
                    <> dateFilters
          )
      ]
      (Se.Desc BeamR.createdAt)
      (Just limitVal)
      (Just offsetVal)
  bookings <- findAllWithOptionsKV [Se.Is BeamB.id $ Se.In $ getId . DR.bookingId <$> rides] (Se.Desc BeamB.createdAt) Nothing Nothing

  let rideWithBooking = foldl' (getRideWithBooking bookings) [] rides
  pure $ take limitVal rideWithBooking
  where
    getRideWithBooking bookings acc ride =
      let bookings' = filter (\b -> b.id == ride.bookingId) bookings
       in acc <> ((ride,) <$> bookings')
    toUtc = addUTCTime (negate $ fromIntegral timeDiffFromUtc.getSeconds)
    minDayTime date = toUtc (UTCTime date 0)
    maxDayTime date = toUtc (UTCTime (addDays 1 date) 0)

findOneByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe Ride)
findOneByDriverId (Id personId) = findAllWithOptionsKV [Se.Is BeamR.driverId $ Se.Eq personId] (Se.Desc BeamR.createdAt) (Just 1) Nothing <&> listToMaybe

findOneCompletedOrInProgressANdCreatedWithinByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> UTCTime -> m (Maybe Ride)
findOneCompletedOrInProgressANdCreatedWithinByDriverId (Id personId) now = do
  let now6HrBefore = addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now
  listToMaybe
    <$> findAllWithOptionsKV
      [ Se.And
          [ Se.Is BeamR.driverId $ Se.Eq personId,
            Se.Is BeamR.status $ Se.In [Ride.COMPLETED, Ride.INPROGRESS],
            Se.Is BeamR.createdAt $ Se.LessThanOrEq now6HrBefore
          ]
      ]
      (Se.Desc BeamR.createdAt)
      (Just 1)
      Nothing

getInProgressByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe Ride)
getInProgressByDriverId (Id personId) = findOneWithKV [Se.And [Se.Is BeamR.driverId $ Se.Eq personId, Se.Is BeamR.status $ Se.Eq Ride.INPROGRESS]]

getInProgressByDriverIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Person] -> m [Ride]
getInProgressByDriverIds driverIds = findAllWithKV [Se.And [Se.Is BeamR.driverId $ Se.In $ getId <$> driverIds, Se.Is BeamR.status $ Se.Eq Ride.INPROGRESS]]

getInProgressByFleetOwnerId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> m [Ride]
getInProgressByFleetOwnerId fleetOwnerId =
  findAllWithKV [Se.And [Se.Is BeamR.fleetOwnerId $ Se.Eq (Just fleetOwnerId), Se.Is BeamR.status $ Se.Eq Ride.INPROGRESS]]

getActiveAdvancedRideByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe Ride)
getActiveAdvancedRideByDriverId (Id personId) = findOneWithKV [Se.And [Se.Is BeamR.driverId $ Se.Eq personId, Se.Is BeamR.status $ Se.In [Ride.NEW], Se.Is BeamR.isAdvanceBooking $ Se.Eq (Just True)]]

getInProgressOrNewRideIdAndStatusByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m [(Id Ride, RideStatus)]
getInProgressOrNewRideIdAndStatusByDriverId (Id driverId) = do
  ride' <- findAllWithKVAndConditionalDB [Se.And [Se.Is BeamR.driverId $ Se.Eq driverId, Se.Is BeamR.status $ Se.In [Ride.INPROGRESS, Ride.NEW]]] Nothing
  let rideData = map (\ride -> (ride.id, ride.status)) ride'
  pure rideData

getLatestActiveByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe Ride)
getLatestActiveByDriverId (Id personId) =
  findAllWithKVAndConditionalDB [Se.And [Se.Is BeamR.driverId $ Se.Eq personId, Se.Is BeamR.status $ Se.In [Ride.INPROGRESS, Ride.NEW]]] (Just (Se.Desc BeamR.createdAt)) <&> listToMaybe

getCurrentActiveByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe Ride)
getCurrentActiveByDriverId (Id personId) =
  findAllWithKVAndConditionalDB [Se.And [Se.Is BeamR.driverId $ Se.Eq personId, Se.Is BeamR.status $ Se.In [Ride.INPROGRESS, Ride.NEW]]] (Just (Se.Asc BeamR.createdAt))
    <&> (listToMaybe . filter (not . isNudgeRide))

getUpcomingOrActiveByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe Ride)
getUpcomingOrActiveByDriverId (Id personId) =
  fmap (>>= \r -> if isNudgeRide r then Nothing else Just r) $
    findOneWithKV [Se.And [Se.Is BeamR.driverId $ Se.Eq personId, Se.Is BeamR.status $ Se.In [Ride.UPCOMING, Ride.INPROGRESS, Ride.NEW]]]

findAllByDriverIdAndStatuses :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> [Ride.RideStatus] -> m [Ride]
findAllByDriverIdAndStatuses (Id personId) statuses =
  findAllWithKV [Se.And [Se.Is BeamR.driverId $ Se.Eq personId, Se.Is BeamR.status $ Se.In statuses]]

findAllByDriverIdsAndStatuses :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Person] -> [Ride.RideStatus] -> m [Ride]
findAllByDriverIdsAndStatuses driverIds statuses =
  findAllWithKV [Se.And [Se.Is BeamR.driverId $ Se.In (getId <$> driverIds), Se.Is BeamR.status $ Se.In statuses]]

getActiveBookingAndRideByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m [(Ride, Booking)]
getActiveBookingAndRideByDriverId (Id personId) = do
  now <- getCurrentTime
  rideBooking <-
    mapMaybeM
      (\ride -> maybeM (pure Nothing) (\booking -> pure $ Just (ride, booking)) (QBooking.findById ride.bookingId))
      =<< mapMaybeM (\status' -> findOneWithKV [Se.And [Se.Is BeamR.driverId $ Se.Eq personId, Se.Is BeamR.status $ Se.Eq status']]) [Ride.INPROGRESS, Ride.NEW]
  pure $ filter (\rb -> not (stuckMeterRide now rb) && not (isNudgeRide (fst rb))) rideBooking
  where
    stuckMeterRide now (ride, booking) =
      let olderThanADay = diffUTCTime now ride.createdAt >= (secondsToNominalDiffTime $ Seconds 86400)
          isMeterRide = booking.tripCategory == DTC.OneWay DTC.MeterRide
       in olderThanADay && isMeterRide && ride.status == Ride.NEW

updateStatus :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> RideStatus -> m ()
updateStatus rideId status = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.status status,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateStatusAndRideEndedBy :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> RideStatus -> RideEndedBy -> m ()
updateStatusAndRideEndedBy rideId status rideEndedBy = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.status status,
      Se.Set BeamR.rideEndedBy $ Just rideEndedBy,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateRideEndedBy :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> RideEndedBy -> m ()
updateRideEndedBy rideId rideEndedBy = do
  updateOneWithKV
    [ Se.Set BeamR.rideEndedBy $ Just rideEndedBy
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateUiDistanceCalculation :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> Maybe Int -> Maybe Int -> m ()
updateUiDistanceCalculation rideId dist1 dist2 = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.uiDistanceCalculationWithAccuracy dist1,
      Se.Set BeamR.uiDistanceCalculationWithoutAccuracy dist2,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateRecomputeReason :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> Text -> m ()
updateRecomputeReason rideId reason = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.recomputeReason (Just reason),
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateDriverDeviatedFromRoute :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> Bool -> m ()
updateDriverDeviatedFromRoute rideId deviation = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.driverDeviatedFromRoute $ Just deviation,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateRouteDeviatedAtRideEnd :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> Bool -> m ()
updateRouteDeviatedAtRideEnd rideId deviated = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.routeDeviatedAtRideEnd $ Just deviated,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateDriverDeviatedToTollRoute :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> Bool -> m ()
updateDriverDeviatedToTollRoute rideId deviation = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.driverDeviatedToTollRoute $ Just deviation,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateStartTimeAndLoc :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> LatLong -> m ()
updateStartTimeAndLoc rideId point = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.tripStartTime $ Just now,
      Se.Set BeamR.tripStartLat $ Just point.lat,
      Se.Set BeamR.tripStartLon $ Just point.lon,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateEndTimeAndLoc :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> LatLong -> m ()
updateEndTimeAndLoc rideId point = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.tripEndTime $ Just now,
      Se.Set BeamR.tripEndLat $ Just point.lat,
      Se.Set BeamR.tripEndLon $ Just point.lon,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateStatusAndEndTimeAndLoc :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> RideStatus -> LatLong -> m ()
updateStatusAndEndTimeAndLoc rideId status point = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.status status,
      Se.Set BeamR.tripEndTime $ Just now,
      Se.Set BeamR.tripEndLat $ Just point.lat,
      Se.Set BeamR.tripEndLon $ Just point.lon,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateEndRideOtp :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> Maybe Text -> m ()
updateEndRideOtp rideId endOtp = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.endOtp endOtp,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateStartOdometerReading :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> OdometerReading -> m ()
updateStartOdometerReading rideId odometer = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.startOdometerReadingValue $ Just odometer.value,
      Se.Set BeamR.startOdometerReadingFileId $ (getId <$> odometer.fileId),
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateEndOdometerReading :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> OdometerReading -> m ()
updateEndOdometerReading rideId odometer = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.endOdometerReadingValue $ Just odometer.value,
      Se.Set BeamR.endOdometerReadingFileId $ (getId <$> odometer.fileId),
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateStatusByIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Ride] -> RideStatus -> m ()
updateStatusByIds rideIds status = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamR.status status,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.In $ getId <$> rideIds)]

updateDistance :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> HighPrecMeters -> Int -> Int -> Maybe Int -> Bool -> m ()
updateDistance driverId distance googleSnapCalls osrmSnapsCalls selfTunedCount isDistanceCalculationFailed = do
  now <- getCurrentTime
  updateWithKV
    ( [Se.Set BeamR.traveledDistance distance | not isDistanceCalculationFailed]
        <> [ Se.Set BeamR.numberOfSnapToRoadCalls (Just googleSnapCalls),
             Se.Set BeamR.numberOfOsrmSnapToRoadCalls (Just osrmSnapsCalls),
             Se.Set BeamR.numberOfSelfTuned selfTunedCount,
             Se.Set BeamR.updatedAt now
           ]
    )
    [Se.And [Se.Is BeamR.driverId (Se.Eq $ getId driverId), Se.Is BeamR.status (Se.Eq Ride.INPROGRESS)]]

updateTraveledDistanceByRideId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> HighPrecMeters -> m ()
updateTraveledDistanceByRideId rideId distance = do
  now <- getCurrentTime
  updateOneWithKV
    [Se.Set BeamR.traveledDistance distance, Se.Set BeamR.updatedAt now]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateDistanceToPickup :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> HighPrecMeters -> Bool -> m ()
updateDistanceToPickup rideId distanceToPickup isPickupDistanceCalculationFailed = do
  now <- getCurrentTime
  updateOneWithKV
    ( [Se.Set BeamR.distanceToPickup (Just distanceToPickup) | not isPickupDistanceCalculationFailed]
        <> [ Se.Set BeamR.pickupDistanceCalculationFailed (Just isPickupDistanceCalculationFailed),
             Se.Set BeamR.updatedAt now
           ]
    )
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateTollChargesAndNamesAndIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> HighPrecMoney -> [Text] -> [Text] -> m ()
updateTollChargesAndNamesAndIds driverId tollCharges tollNames tollIds = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamR.tollCharges (Just tollCharges),
      Se.Set BeamR.tollNames (Just tollNames),
      Se.Set BeamR.tollIds (Just tollIds),
      Se.Set BeamR.updatedAt now
    ]
    [Se.And [Se.Is BeamR.driverId (Se.Eq $ getId driverId), Se.Is BeamR.status (Se.Eq Ride.INPROGRESS)]]

updateAll :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> Ride -> m ()
updateAll rideId ride = do
  now <- getCurrentTime
  -- single-row update by PK: updateOneWithKV is KV-first (resilient); updateWithKV would need the DB
  updateOneWithKV
    [ Se.Set BeamR.status ride.status,
      Se.Set BeamR.chargeableDistance ride.chargeableDistance,
      Se.Set BeamR.fare $ roundToIntegral <$> ride.fare,
      Se.Set BeamR.fareAmount $ ride.fare,
      Se.Set BeamR.commission ride.commission,
      Se.Set BeamR.cancellationDuesCommission ride.cancellationDuesCommission,
      Se.Set BeamR.cancellationDuesCommissionTaxBreakup (toJSON <$> ride.cancellationDuesCommissionTaxBreakup),
      Se.Set BeamR.discountAmount ride.discountAmount,
      Se.Set BeamR.offerDriverMessages ride.offerDriverMessages,
      Se.Set BeamR.paymentCharge ride.paymentCharge,
      Se.Set BeamR.paymentChargeBearer ride.paymentChargeBearer,
      Se.Set BeamR.tripEndTime ride.tripEndTime,
      Se.Set BeamR.tripEndLat (ride.tripEndPos <&> (.lat)),
      Se.Set BeamR.tripEndLon (ride.tripEndPos <&> (.lon)),
      Se.Set BeamR.fareParametersId (getId <$> ride.fareParametersId),
      Se.Set BeamR.distanceCalculationFailed ride.distanceCalculationFailed,
      Se.Set BeamR.pickupDropOutsideOfThreshold ride.pickupDropOutsideOfThreshold,
      Se.Set BeamR.endOdometerReadingValue (ride.endOdometerReading <&> (.value)),
      Se.Set BeamR.tollCharges ride.tollCharges,
      Se.Set BeamR.tollNames ride.tollNames,
      Se.Set BeamR.tollIds ride.tollIds,
      Se.Set BeamR.tollConfidence ride.tollConfidence,
      Se.Set BeamR.rideTags (Yudhishthira.tagsNameValueToTType ride.rideTags),
      Se.Set BeamR.updatedAt now,
      Se.Set BeamR.rideEndedBy ride.rideEndedBy,
      Se.Set BeamR.recomputeReason ride.recomputeReason
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

getCountByStatus :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> m [(RideStatus, Int)]
getCountByStatus merchantId = do
  -- Tricky query to be able to insert meaningful Point
  dbConf <- getReplicaBeamConfig
  resp <- L.runDB dbConf $
    L.findRows $
      B.select $
        B.aggregate_ (\(ride, _) -> (B.group_ (BeamR.status ride), B.as_ @Int B.countAll_)) $
          B.filter_' (\(_, BeamB.BookingT {..}) -> providerId B.==?. B.val_ (getId merchantId)) $
            do
              ride <- B.all_ (BeamCommon.ride BeamCommon.atlasDB)
              booking <- B.join_' (BeamCommon.booking BeamCommon.atlasDB) (\booking -> BeamB.id booking B.==?. BeamR.bookingId ride)
              pure (ride, booking)
  pure (EulerHS.Prelude.fromRight [] resp)

getRidesForDate :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Day -> Seconds -> m [Ride]
getRidesForDate driverId date diffTime = do
  let minDayTime = UTCTime (addDays (-1) date) (86400 - secondsToDiffTime (toInteger diffTime.getSeconds))
  let maxDayTime = UTCTime date (86400 - secondsToDiffTime (toInteger diffTime.getSeconds))
  findAllWithKV
    [ Se.And
        [ Se.Is BeamR.driverId $ Se.Eq $ getId driverId,
          Se.Is BeamR.tripEndTime $ Se.GreaterThanOrEq $ Just minDayTime,
          Se.Is BeamR.tripEndTime $ Se.LessThan $ Just maxDayTime,
          Se.Is BeamR.status $ Se.Eq Ride.COMPLETED
        ]
    ]

countPriorCompletedRidesWithSameCustomer ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id Person ->
  Maybe (Id RiderDetails) ->
  Id Ride ->
  Day ->
  Int ->
  m Int
countPriorCompletedRidesWithSameCustomer _ Nothing _ _ _ = pure 0
countPriorCompletedRidesWithSameCustomer driverId (Just riderDetailsId) _ localDay daysToFetch =
  getDriverRiderRideCountForDays driverId riderDetailsId localDay daysToFetch

incrementDriverRiderRideCountForDay ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id Person ->
  Maybe (Id RiderDetails) ->
  m ()
incrementDriverRiderRideCountForDay _ Nothing = pure ()
incrementDriverRiderRideCountForDay driverId (Just riderDetailsId) =
  SWC.incrementByValue 1 (mkDriverRiderRideCountKey driverId riderDetailsId) slidingWindow7Days

getDriverRiderRideCountForDays ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id Person ->
  Id RiderDetails ->
  Day ->
  Int ->
  m Int
getDriverRiderRideCountForDays driverId riderDetailsId _ daysToFetch = do
  let safeDays = max 1 daysToFetch
  values <- SWC.getCurrentWindowValuesUptoLast (toInteger safeDays) (mkDriverRiderRideCountKey driverId riderDetailsId) slidingWindow7Days
  pure $ sum $ fromMaybe 0 <$> values

mkDriverRiderRideCountKey :: Id Person -> Id RiderDetails -> Text
mkDriverRiderRideCountKey driverId riderDetailsId =
  "driverRiderRideCount:dId:"
    <> driverId.getId
    <> ":rId:"
    <> riderDetailsId.getId

slidingWindow7Days :: SlidingWindowOptions
slidingWindow7Days = SlidingWindowOptions 7 Days

updateDeliveryFileIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> [Id DMF.MediaFile] -> UTCTime -> m ()
updateDeliveryFileIds rideId deliveryFileIds now = do
  updateOneWithKV
    [ Se.Set BeamR.deliveryFileIds $ Just (getId <$> deliveryFileIds),
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateArrival :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> UTCTime -> m ()
updateArrival rideId now = do
  updateOneWithKV
    [ Se.Set BeamR.driverArrivalTime $ Just now,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateDestinationArrival :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> UTCTime -> m ()
updateDestinationArrival rideId now = do
  updateOneWithKV
    [ Se.Set BeamR.destinationReachedAt $ Just now,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

updateHasStops :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> Maybe Bool -> m ()
updateHasStops rideId hasStops = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.hasStops hasStops,
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

data RideItem = RideItem
  { rideShortId :: ShortId Ride,
    rideCreatedAt :: UTCTime,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    rideDetails :: RideDetails,
    riderDetails :: RiderDetails,
    vehicleServiceTierName :: Maybe Text,
    driverArrivalTime :: Maybe UTCTime,
    tripStartTime :: Maybe UTCTime,
    tripEndTime :: Maybe UTCTime,
    fleetOwnerId :: Maybe (Id Person),
    currency :: Currency,
    displayBookingId :: Maybe Text,
    customerName :: Maybe Text,
    fareDiff :: Maybe Price,
    fare :: Maybe Price,
    estimatedFare :: Maybe Price,
    estimatedDistance :: Maybe Meters,
    traveledDistance :: Maybe HighPrecMeters,
    rideDistanceUnit :: Maybe DistanceUnit,
    bookingDistanceUnit :: Maybe DistanceUnit,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    bookingStatus :: Common.BookingStatus,
    tripCategory :: DTC.TripCategory,
    customerPickupLocation :: Maybe DLoc.Location,
    customerDropLocation :: Maybe DLoc.Location,
    payoutRequestId :: Maybe (Id DPR.PayoutRequest),
    fleetName :: Maybe Text,
    fleetOwnerName :: Maybe Text,
    fleetNumber :: Maybe (EncryptedHashed Text),
    vehicleManufacturer :: Maybe Text,
    vehicleModel :: Maybe Text,
    rideTags :: Maybe [LYT.TagNameValue],
    financeInvoiceId :: Maybe Text,
    rideBookingId :: Maybe (Id Booking.Booking),
    rideDriverId :: Maybe (Id Person),
    rideSosId :: Maybe (Id SafetySos.Sos),
    rideDriverDeviatedFromRoute :: Maybe Bool,
    rideSafetyAlertTriggered :: Maybe Bool,
    isDashboardRequest :: Maybe Bool
  }

data RideItemV2 = RideItemV2
  { rideShortId :: ShortId Ride,
    rideCreatedAt :: UTCTime,
    rideId :: Id Ride,
    driverName :: Text,
    driverPhoneNo :: Maybe (EncryptedHashed Text),
    rideStatus :: DRide.RideStatus
  }

instance Num (Maybe HighPrecMoney) where
  (-) = liftA2 (-)
  (+) = liftA2 (+)
  (*) = liftA2 (*)
  abs = fmap abs
  signum = fmap signum
  fromInteger = Just . fromInteger

instance Num (Maybe Money) where
  (-) = liftA2 (-)
  (+) = liftA2 (+)
  (*) = liftA2 (*)
  abs = fmap abs
  signum = fmap signum
  fromInteger = Just . fromInteger

instance BeamBackend.BeamSqlBackend be => B.HasSqlEqualityCheck be Common.BookingStatus

instance BeamBackend.HasSqlValueSyntax be String => BeamBackend.HasSqlValueSyntax be Common.BookingStatus where
  sqlValueSyntax = autoSqlValueSyntax

updateSafetyAlertTriggered :: (MonadFlow m, EsqDBFlow m r) => Id Ride -> m ()
updateSafetyAlertTriggered rideId = do
  updateOneWithKV
    [ Se.Set BeamR.safetyAlertTriggered True
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

roundToMidnightUTC :: UTCTime -> UTCTime
roundToMidnightUTC (UTCTime day _) = UTCTime day 0

roundToMidnightUTCToDate :: UTCTime -> UTCTime
roundToMidnightUTCToDate (UTCTime day _) = UTCTime (addDays 1 day) 0

-- | Cash/Online filter.
--
-- ledgerWriteMode is authoritative where it is set: paymentInstrument is frozen
-- at init from whatever the BAP declared and is never corrected, whereas
-- ledgerWriteMode is what the money actually did (resolved at ride end,
-- including the forceOnlineLedger override). A BAP that declares Cash at init
-- and then collects the fare itself leaves an online ride filed under Cash.
--
-- ledgerWriteMode is only written at ride end, so it is NULL for in-flight and
-- cancelled bookings; those fall back to the instrument.
mkPaymentModeCond :: BeamB.BookingT (B.QExpr Postgres s) -> Common.PaymentMode -> B.QExpr Postgres s B.SqlBool
mkPaymentModeCond booking Common.CASH =
  (BeamB.ledgerWriteMode booking B.==?. B.val_ (Just False))
    B.||?. ( B.sqlBool_ (B.isNothing_ $ BeamB.ledgerWriteMode booking)
               B.&&?. (BeamB.paymentInstrument booking B.==?. B.val_ (Just DMPM.Cash))
           )
mkPaymentModeCond booking Common.ONLINE =
  (BeamB.ledgerWriteMode booking B.==?. B.val_ (Just True))
    B.||?. ( B.sqlBool_ (B.isNothing_ $ BeamB.ledgerWriteMode booking)
               B.&&?. (BeamB.paymentInstrument booking B./=?. B.val_ (Just DMPM.Cash))
               B.&&?. B.sqlBool_ (B.isJust_ $ BeamB.paymentInstrument booking)
           )

personFullName :: Person -> Text
personFullName person = T.unwords $ person.firstName : maybeToList person.lastName

findFleetOwnerDetails ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  [Id Person] ->
  m (HMS.HashMap (Id Person) DFOI.FleetOwnerInformation, HMS.HashMap (Id Person) Person)
findFleetOwnerDetails [] = pure (HMS.empty, HMS.empty)
findFleetOwnerDetails fleetOwnerIds = do
  fleetOwners <- findAllWithKV [Se.Is BeamFOI.fleetOwnerPersonId $ Se.In $ map (.getId) fleetOwnerIds]
  fleetOwnerPersons <- findAllWithKV [Se.Is BeamP.id $ Se.In $ map (.getId) fleetOwnerIds]
  pure
    ( HMS.fromList [(fo.fleetOwnerPersonId, fo) | fo <- fleetOwners],
      HMS.fromList [(p.id, p) | p <- fleetOwnerPersons]
    )

clearNonFinalRideInvoices :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [RideItem] -> m [RideItem]
clearNonFinalRideInvoices items = do
  let bookingIdsWithInvoice = mapMaybe (\item -> if isJust item.financeInvoiceId then item.rideBookingId else Nothing) items
  bookingRides <- if null bookingIdsWithInvoice then pure [] else findRidesByBookingId bookingIdsWithInvoice
  let ridesByBooking = HMS.fromListWith (<>) [(ride.bookingId, [ride]) | ride <- bookingRides]
      isFinalRide item = maybe True (\bookingId -> isFinalRideOfBooking item.rideCreatedAt (HMS.lookupDefault [] bookingId ridesByBooking)) item.rideBookingId
      clearInvoice RideItem {..} = RideItem {financeInvoiceId = Nothing, ..}
  pure $ map (\item -> if isFinalRide item then item else clearInvoice item) items

findAllRideItems ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Maybe Bool ->
  Merchant ->
  [DMOC.MerchantOperatingCity] ->
  Int ->
  Int ->
  Maybe Common.BookingStatus ->
  Maybe Common.PaymentMode ->
  Maybe (ShortId Ride) ->
  Maybe (Id Ride) ->
  Maybe DbHash ->
  Maybe DbHash ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  UTCTime ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe [Text] ->
  Maybe Bool ->
  m [RideItem]
findAllRideItems isDashboardRequest merchant opCities limitVal offsetVal mbBookingStatus mbPaymentMode mbRideShortId mbRideId mbCustomerPhoneDBHash mbDriverPhoneDBHash mbCustomerMobileCountryCode mbDriverMobileCountryCode mbDriverId now mbFrom mbTo mbVehicleNo mbFleetOwnerId mbFromAmount mbToAmount mbPaymentMethodIds mbHasSos
  | mbPaymentMethodIds == Just [] = pure []
  | otherwise =
    clearNonFinalRideInvoices =<< case mbRideShortId of
      Just rideShortId -> do
        ride <- findOneWithKV [Se.Is BeamR.shortId $ Se.Eq $ getShortId rideShortId] >>= fromMaybeM (RideNotFound $ "for ride shortId: " <> rideShortId.getShortId)
        case mbFleetOwnerId of
          Just foid | ride.fleetOwnerId /= Just (Id foid) -> throwError $ InvalidRequest "Ride not found under fleet"
          _ -> pure ()
        case mbDriverId of
          Just did | ride.driverId.getId /= did -> throwError $ InvalidRequest "Ride not found for driver"
          _ -> pure ()
        booking <- findOneWithKV [Se.Is BeamB.id $ Se.Eq $ getId ride.bookingId] >>= fromMaybeM (BookingNotFound $ "for ride id: " <> ride.id.getId)
        rideDetails <- findOneWithKV [Se.Is BeamRD.id $ Se.Eq $ getId ride.id] >>= fromMaybeM (RideNotFound $ "for ride id: " <> ride.id.getId)
        riderDetails <- findOneWithKV [Se.Is BeamRDR.id $ Se.Eq $ getId $ fromJust booking.riderId | isJust booking.riderId] >>= fromMaybeM (RiderDetailsNotFound $ "for booking id: " <> booking.id.getId)
        let fareDiff = mkPrice (Just ride.currency) <$> ride.fare - Just booking.estimatedFare
            fare = mkPrice (Just ride.currency) <$> ride.fare
            estimatedFare = Just $ mkPrice (Just booking.currency) booking.estimatedFare
        (fleetOwnerMap, fleetOwnerPersonMap) <- findFleetOwnerDetails (maybeToList ride.fleetOwnerId)
        vrcs <- findAllWithKV [Se.Is BeamVRC.unencryptedCertificateNumber $ Se.In [Just rideDetails.vehicleNumber]]

        let vrcMap = HMS.fromList [(fromMaybe "" vrc.unencryptedCertificateNumber, vrc) | vrc <- vrcs, isJust vrc.unencryptedCertificateNumber]

        payoutRequest <- QPR.findByEntity (getId ride.id) Nothing
        let item = (mkRideItem fleetOwnerMap fleetOwnerPersonMap vrcMap (ride, rideDetails, riderDetails, booking, fareDiff, fare, estimatedFare, booking.paymentInstrument, mkBookingStatus now ride)) {payoutRequestId = (.id) <$> payoutRequest}
        pure [item | booking.providerId == merchant.id, isInOpCities booking.merchantOperatingCityId, matchesPaymentMethod booking, matchesSos ride]
      Nothing -> do
        zippedRides <- case mbTo of
          Just toDate | roundToMidnightUTCToDate toDate >= now -> do
            case (mbDriverPhoneDBHash, mbVehicleNo, mbCustomerPhoneDBHash) of
              (Just driverPhoneDBHash, _, _) -> do
                rideDetails <-
                  findAllFromKvRedis
                    [ Se.And
                        ( [Se.Is BeamRD.driverNumberHash $ Se.Eq $ Just driverPhoneDBHash, Se.Is BeamRD.merchantId $ Se.Eq $ Just $ getId merchant.id]
                            <> [Se.Is BeamRD.createdAt $ Se.GreaterThanOrEq $ roundToMidnightUTC <$> mbFrom]
                            <> [Se.Is BeamRD.createdAt $ Se.LessThanOrEq $ roundToMidnightUTCToDate <$> mbTo]
                            <> [Se.Is BeamRD.vehicleNumber $ Se.Eq (fromJust mbVehicleNo) | isJust mbVehicleNo]
                            <> [Se.Is BeamRD.driverCountryCode $ Se.Eq mbDriverMobileCountryCode | isJust mbDriverMobileCountryCode]
                        )
                    ]
                    Nothing
                rides <- mkBookingStatusFilter <$> findAllFromKvRedis [Se.And ([Se.Is BeamR.id $ Se.In $ getId . RideDetails.id <$> rideDetails] <> maybe [] (\foid -> [Se.Is BeamR.fleetOwnerId $ Se.Eq $ Just foid]) mbFleetOwnerId <> [Se.Is BeamR.driverId $ Se.Eq did | Just did <- [mbDriverId]])] Nothing
                let rideDetails' = filter (\rd -> rd.id `elem` map (.id) rides) rideDetails
                bookings <- findAllFromKvRedis [Se.Is BeamB.id $ Se.In (getId . Ride.bookingId <$> rides)] Nothing
                riderDetails <- findAllWithKV [Se.Is BeamRDR.id $ Se.In $ mapMaybe (fmap getId . Booking.riderId) bookings]
                pure $ mkRideItemUsingMaps rides rideDetails' bookings riderDetails
              (_, Just vehicleNo, _) -> do
                rideDetails <-
                  findAllFromKvRedis
                    [ Se.And
                        ( [Se.Is BeamRD.merchantId $ Se.Eq $ Just $ getId merchant.id]
                            <> [Se.Is BeamRD.createdAt $ Se.GreaterThanOrEq $ roundToMidnightUTC <$> mbFrom]
                            <> [Se.Is BeamRD.createdAt $ Se.LessThanOrEq $ roundToMidnightUTCToDate <$> mbTo]
                            <> [Se.Is BeamRD.vehicleNumber $ Se.Eq vehicleNo]
                        )
                    ]
                    Nothing
                rides <- mkBookingStatusFilter <$> findAllFromKvRedis [Se.And ([Se.Is BeamR.id $ Se.In $ getId . RideDetails.id <$> rideDetails] <> maybe [] (\foid -> [Se.Is BeamR.fleetOwnerId $ Se.Eq $ Just foid]) mbFleetOwnerId <> [Se.Is BeamR.driverId $ Se.Eq did | Just did <- [mbDriverId]])] Nothing
                let rideDetails' = filter (\rd -> rd.id `elem` map (.id) rides) rideDetails
                bookings <-
                  findAllFromKvRedis
                    [ Se.And
                        ( [Se.Is BeamB.id $ Se.In (getId . Ride.bookingId <$> rides)]
                            <> [Se.Is BeamB.isDashboardRequest $ Se.Eq isDashboardRequest | isJust isDashboardRequest]
                        )
                    ]
                    Nothing
                riderDetails <- findAllWithKV [Se.Is BeamRDR.id $ Se.In $ mapMaybe (fmap getId . Booking.riderId) bookings]
                pure $ mkRideItemUsingMaps rides rideDetails' bookings riderDetails
              (_, _, Just customerPhoneDBHash) -> do
                riderDetails <- findAllWithKV ([Se.Is BeamRDR.mobileNumberHash $ Se.Eq customerPhoneDBHash, Se.Is BeamRDR.merchantId $ Se.Eq $ getId merchant.id] <> [Se.Is BeamRDR.mobileCountryCode $ Se.Eq (fromJust mbCustomerMobileCountryCode) | isJust mbCustomerMobileCountryCode])
                bookings <-
                  findAllFromKvRedis
                    [ Se.And
                        ( [Se.Is BeamB.riderId $ Se.In (Just . getId . RiderDetails.id <$> riderDetails)]
                            <> [Se.Is BeamB.createdAt $ Se.GreaterThanOrEq $ roundToMidnightUTC $ fromJust mbFrom | isJust mbFrom]
                            <> [Se.Is BeamB.createdAt $ Se.LessThanOrEq $ roundToMidnightUTCToDate $ fromJust mbTo | isJust mbTo]
                            <> [Se.Is BeamB.isDashboardRequest $ Se.Eq isDashboardRequest | isJust isDashboardRequest]
                        )
                    ]
                    Nothing
                rides <- mkBookingStatusFilter <$> findAllFromKvRedis [Se.And ([Se.Is BeamR.bookingId $ Se.In (getId . Booking.id <$> bookings)] <> maybe [] (\foid -> [Se.Is BeamR.fleetOwnerId $ Se.Eq $ Just foid]) mbFleetOwnerId <> [Se.Is BeamR.driverId $ Se.Eq did | Just did <- [mbDriverId]])] Nothing
                rideDetails <- findAllFromKvRedis [Se.Is BeamRD.id $ Se.In $ getId . Ride.id <$> rides] Nothing
                pure $ mkRideItemUsingMaps rides rideDetails bookings riderDetails
              _ -> pure []
          _ -> pure []

        dbConf <- getReplicaBeamConfig
        res <- L.runDB dbConf $
          L.findRows $
            B.select $
              B.limit_ (fromIntegral limitVal) $
                B.offset_ (fromIntegral offsetVal) $
                  B.filter_'
                    ( \(booking, ride, rideDetails, riderDetails) ->
                        booking.providerId B.==?. B.val_ (getId merchant.id)
                          B.&&?. (B.sqlBool_ (booking.merchantOperatingCityId `B.in_` map (B.val_ . Just . getId . (.id)) opCities) B.||?. (B.sqlBool_ (B.isNothing_ booking.merchantOperatingCityId) B.&&?. B.sqlBool_ (B.val_ (merchant.city `elem` map (.city) opCities))))
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\dr -> booking.isDashboardRequest B.==?. B.val_ (Just dr)) isDashboardRequest
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\rideShortId -> ride.shortId B.==?. B.val_ (getShortId rideShortId)) mbRideShortId
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\hash -> riderDetails.mobileNumberHash B.==?. B.val_ hash) mbCustomerPhoneDBHash
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\hash -> rideDetails.driverNumberHash B.==?. B.val_ (Just hash)) mbDriverPhoneDBHash
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cc -> riderDetails.mobileCountryCode B.==?. B.val_ cc) mbCustomerMobileCountryCode
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cc -> rideDetails.driverCountryCode B.==?. B.val_ (Just cc)) mbDriverMobileCountryCode
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\vehicleNo -> rideDetails.vehicleNumber B.==?. B.val_ vehicleNo) mbVehicleNo
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\fleetOwnerId -> ride.fleetOwnerId B.==?. B.val_ (Just fleetOwnerId)) mbFleetOwnerId
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\defaultFrom -> B.sqlBool_ $ ride.createdAt B.>=. B.val_ (roundToMidnightUTC defaultFrom)) mbFrom
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\defaultTo -> B.sqlBool_ $ ride.createdAt B.<=. B.val_ (roundToMidnightUTCToDate defaultTo)) mbTo
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\bookingStatus -> mkBookingStatusVal ride B.==?. B.val_ bookingStatus) mbBookingStatus
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\rid -> ride.id B.==?. B.val_ (getId rid)) mbRideId
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\did -> ride.driverId B.==?. B.val_ did) mbDriverId
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\pm -> mkPaymentModeCond booking pm) mbPaymentMode
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\ids -> B.sqlBool_ (booking.paymentMethodId `B.in_` (B.val_ . Just <$> ids))) mbPaymentMethodIds
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\hasSos -> B.sqlBool_ (if hasSos then B.isJust_ ride.sosId else B.isNothing_ ride.sosId)) mbHasSos
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\fa -> B.sqlBool_ $ ride.fareAmount B.>=. B.val_ (Just fa)) mbFromAmount
                          B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\ta -> B.sqlBool_ $ ride.fareAmount B.<=. B.val_ (Just ta)) mbToAmount
                    )
                    do
                      booking' <- B.all_ (BeamCommon.booking BeamCommon.atlasDB)
                      ride' <- B.join_' (BeamCommon.ride BeamCommon.atlasDB) (\ride'' -> BeamR.bookingId ride'' B.==?. BeamB.id booking')
                      rideDetails' <- B.join_' (BeamCommon.rideDetails BeamCommon.atlasDB) (\rideDetails'' -> ride'.id B.==?. BeamRD.id rideDetails'')
                      riderDetails' <- B.join_' (BeamCommon.rDetails BeamCommon.atlasDB) (\riderDetails'' -> B.just_ (BeamRDR.id riderDetails'') B.==?. BeamB.riderId booking')
                      pure (booking', ride', rideDetails', riderDetails')
        res' <- case res of
          Right x -> do
            let bookings = fst' <$> x
                rides = snd' <$> x
                rideDetails = thd' <$> x
                riderDetails = fth' <$> x
            b <- catMaybes <$> mapM fromTType' bookings
            r <- catMaybes <$> mapM fromTType' rides
            rd <- catMaybes <$> mapM fromTType' rideDetails
            rdr <- catMaybes <$> mapM fromTType' riderDetails
            let fareDiffs = zipWith (\ride booking -> mkPrice (Just ride.currency) <$> ride.fare - Just booking.estimatedFare) r b
            let fares = map (\ride -> mkPrice (Just ride.currency) <$> ride.fare) r
            let estimatedFares = map (\booking -> Just $ mkPrice (Just booking.currency) booking.estimatedFare) b
            let paymentInstruments = map (.paymentInstrument) b
            let z8 = zip (zip6 r rd rdr b fareDiffs (mkBookingStatus now <$> r)) (zip estimatedFares paymentInstruments)
            pure $ map (\(((ride, rd', rdr', b', fareDiff, bookingStatus), (estimatedFare, paymentInstrument)), fare) -> (ride, rd', rdr', b', fareDiff, fare, estimatedFare, paymentInstrument, bookingStatus)) (zip z8 fares)
          Left err -> do
            logError $ "FAILED_TO_FETCH_RIDE_LIST" <> show err
            pure []

        let zippedRidesFiltered =
              filter
                ( \item ->
                    maybe True (\cc -> item.riderDetails.mobileCountryCode == cc) mbCustomerMobileCountryCode
                      && maybe True (\cc -> item.rideDetails.driverCountryCode == Just cc) mbDriverMobileCountryCode
                )
                zippedRides

        let rideIds = HS.fromList $ map getRideId zippedRidesFiltered

        let results = mkRideItem HMS.empty HMS.empty HMS.empty <$> res'
            uniqueResults = filter (\item -> not $ HS.member (getRideId item) rideIds) results
            allRidesBeforeExtra = zippedRidesFiltered <> uniqueResults

        let fleetOwnerIds = mapMaybe (.fleetOwnerId) allRidesBeforeExtra
            vehicleNos = map (.rideDetails.vehicleNumber) allRidesBeforeExtra

        (fleetOwnerMap, fleetOwnerPersonMap) <- findFleetOwnerDetails fleetOwnerIds
        vrcs <- findAllWithKV [Se.Is BeamVRC.unencryptedCertificateNumber $ Se.In (map Just vehicleNos)]

        let vrcMap = HMS.fromList [(fromMaybe "" vrc.unencryptedCertificateNumber, vrc) | vrc <- vrcs, isJust vrc.unencryptedCertificateNumber]

        let allRides =
              map
                ( \item ->
                    let mbFo = item.fleetOwnerId >>= (\foid -> HMS.lookup foid fleetOwnerMap)
                        mbPerson = item.fleetOwnerId >>= (\foid -> HMS.lookup foid fleetOwnerPersonMap)
                        mbVrc = HMS.lookup item.rideDetails.vehicleNumber vrcMap
                     in item
                          { fleetName = mbFo >>= (.fleetName),
                            fleetOwnerName = personFullName <$> mbPerson,
                            fleetNumber = mbPerson >>= (.mobileNumber),
                            vehicleManufacturer = mbVrc >>= (.vehicleManufacturer),
                            vehicleModel = mbVrc >>= (.vehicleModel)
                          }
                )
                allRidesBeforeExtra

        payoutRequests <- QPR.findManyByEntityIds (map (getId . getRideId) allRides)
        let payoutRequestMap = HMS.fromList [(pr.entityId, pr.id) | pr <- payoutRequests]

        pure $ map (\item -> item {payoutRequestId = HMS.lookup (getId $ getRideId item) payoutRequestMap}) allRides
  where
    mkBookingStatusVal ride =
      B.ifThenElse_ (ride.status B.==. B.val_ Ride.COMPLETED) (B.val_ Common.COMPLETED) $
        B.ifThenElse_ (ride.status B.==. B.val_ Ride.NEW B.&&. B.not_ (ride.createdAt B.<=. B.val_ (addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now))) (B.val_ Common.UPCOMING) $
          B.ifThenElse_ (ride.status B.==. B.val_ Ride.NEW B.&&. (ride.createdAt B.<=. B.val_ (addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now))) (B.val_ Common.UPCOMING_6HRS) $
            B.ifThenElse_ (ride.status B.==. B.val_ Ride.INPROGRESS B.&&. B.not_ (ride.tripStartTime B.<=. B.val_ (Just $ addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now))) (B.val_ Common.ONGOING) $
              B.ifThenElse_ (ride.status B.==. B.val_ Ride.CANCELLED) (B.val_ Common.CANCELLED) (B.val_ Common.ONGOING_6HRS)

    fst' (x, _, _, _) = x
    snd' (_, y, _, _) = y
    thd' (_, _, z, _) = z
    fth' (_, _, _, r) = r

    mkBookingStatus :: UTCTime -> Ride.Ride -> Common.BookingStatus
    mkBookingStatus now' ride
      | ride.status == Ride.COMPLETED = Common.COMPLETED
      | ride.status == Ride.NEW && (ride.createdAt) > addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now' = Common.UPCOMING
      | ride.status == Ride.NEW && ride.createdAt <= addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now' = Common.UPCOMING_6HRS
      | ride.status == Ride.INPROGRESS && ride.tripStartTime > Just (addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now') = Common.ONGOING
      | ride.status == Ride.CANCELLED = Common.CANCELLED
      | otherwise = Common.ONGOING_6HRS

    -- The list can cover several cities; a ride or booking found by its own id, phone or vehicle has to be in one of them.
    isInOpCities :: Id DMOC.MerchantOperatingCity -> Bool
    isInOpCities cityId = cityId `elem` map (.id) opCities

    matchesSos :: Ride.Ride -> Bool
    matchesSos ride = maybe True (== isJust ride.sosId) mbHasSos

    matchesPaymentMethod :: Booking.Booking -> Bool
    matchesPaymentMethod booking = maybe True (\ids -> maybe False ((`elem` ids) . getId) booking.paymentMethodId) mbPaymentMethodIds

    mkRideItemUsingMaps :: [DDR.Ride] -> [RideDetails.RideDetails] -> [Booking.Booking] -> [RiderDetails.RiderDetails] -> [RideItem]
    mkRideItemUsingMaps rides rideDetails bookings riderDetails =
      let rideDetailsMap = HMS.fromList [(rideDetail.id, rideDetail) | rideDetail <- rideDetails]
          bookingsMap = HMS.fromList [(booking.id, booking) | booking <- bookings]
          riderDetailsMap = HMS.fromList [(riderDetail.id, riderDetail) | riderDetail <- riderDetails]
       in mapMaybe
            ( \ride -> do
                rideDetail <- ride.id `HMS.lookup` rideDetailsMap
                booking <- ride.bookingId `HMS.lookup` bookingsMap
                guard (isInOpCities booking.merchantOperatingCityId && matchesPaymentMethod booking && matchesSos ride)
                riderDetail <- booking.riderId >>= (`HMS.lookup` riderDetailsMap)
                let fareDiff = mkPrice (Just ride.currency) <$> ride.fare - Just booking.estimatedFare
                    fare = mkPrice (Just ride.currency) <$> ride.fare
                    estimatedFare = Just $ mkPrice (Just booking.currency) booking.estimatedFare
                Just (mkRideItem HMS.empty HMS.empty HMS.empty (ride, rideDetail, riderDetail, booking, fareDiff, fare, estimatedFare, booking.paymentInstrument, mkBookingStatus now ride))
            )
            rides

    mkRideItem :: HMS.HashMap (Id Person) DFOI.FleetOwnerInformation -> HMS.HashMap (Id Person) Person -> HMS.HashMap Text DVRC.VehicleRegistrationCertificate -> (Ride.Ride, RideDetails.RideDetails, RiderDetails.RiderDetails, Booking.Booking, Maybe Price, Maybe Price, Maybe Price, Maybe DMPM.PaymentInstrument, Common.BookingStatus) -> RideItem
    mkRideItem fleetOwnerMap fleetOwnerPersonMap vrcMap (ride, rideDetails, riderDetails, booking, fareDiff, fare, estimatedFare, paymentInstrument, bookingStatus) =
      let mbFo = ride.fleetOwnerId >>= (\foid -> HMS.lookup foid fleetOwnerMap)
          mbPerson = ride.fleetOwnerId >>= (\foid -> HMS.lookup foid fleetOwnerPersonMap)
          mbVrc = HMS.lookup rideDetails.vehicleNumber vrcMap
       in RideItem
            { rideShortId = ride.shortId,
              rideCreatedAt = ride.createdAt,
              merchantOperatingCityId = booking.merchantOperatingCityId,
              rideDetails = rideDetails,
              riderDetails = riderDetails,
              vehicleServiceTierName = ride.vehicleServiceTierName,
              driverArrivalTime = ride.driverArrivalTime,
              tripStartTime = ride.tripStartTime,
              tripEndTime = ride.tripEndTime,
              fleetOwnerId = ride.fleetOwnerId,
              currency = ride.currency,
              customerName = booking.riderName,
              estimatedDistance = booking.estimatedDistance,
              traveledDistance = Just ride.traveledDistance,
              rideDistanceUnit = Just ride.distanceUnit,
              bookingDistanceUnit = Just booking.distanceUnit,
              tripCategory = booking.tripCategory,
              displayBookingId = booking.displayBookingId,
              customerPickupLocation = Just booking.fromLocation,
              customerDropLocation = booking.toLocation,
              payoutRequestId = Nothing,
              fleetName = mbFo >>= (.fleetName),
              fleetOwnerName = personFullName <$> mbPerson,
              fleetNumber = mbPerson >>= (.mobileNumber),
              vehicleManufacturer = mbVrc >>= (.vehicleManufacturer),
              vehicleModel = mbVrc >>= (.vehicleModel),
              rideTags = ride.rideTags,
              financeInvoiceId = rideFinanceInvoiceId ride booking,
              rideBookingId = Just ride.bookingId,
              rideDriverId = Just ride.driverId,
              rideSosId = ride.sosId,
              rideDriverDeviatedFromRoute = ride.driverDeviatedFromRoute,
              rideSafetyAlertTriggered = Just ride.safetyAlertTriggered,
              isDashboardRequest = Just booking.isDashboardRequest,
              ..
            }

    mkBookingStatusFilter :: [Ride.Ride] -> [Ride.Ride]
    mkBookingStatusFilter rides = case mbBookingStatus of
      Just bookingStatus -> case bookingStatus of
        Common.COMPLETED -> [ride | ride <- rides, ride.status == Ride.COMPLETED]
        Common.UPCOMING -> [ride | ride <- rides, ride.status == Ride.NEW && ((ride.createdAt) > addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now)]
        Common.UPCOMING_6HRS -> [ride | ride <- rides, ride.status == Ride.NEW && ride.createdAt <= addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now]
        Common.ONGOING -> [ride | ride <- rides, ride.status == Ride.INPROGRESS && ((ride.tripStartTime) > Just (addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now))]
        Common.CANCELLED -> [ride | ride <- rides, ride.status == Ride.CANCELLED]
        _ -> rides
      Nothing -> rides

findAllRideItemsV2 ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  -- | Holds the cached lookups to these cities.
  Maybe [Id DMOC.MerchantOperatingCity] ->
  Merchant ->
  [DMOC.MerchantOperatingCity] ->
  Int ->
  Int ->
  Maybe DRide.RideStatus ->
  Maybe Common.PaymentMode ->
  Maybe (ShortId Ride) ->
  Maybe (Id Ride) ->
  Maybe DbHash ->
  Maybe DbHash ->
  Maybe Text ->
  Maybe Text ->
  UTCTime ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe Text ->
  m [RideItemV2]
findAllRideItemsV2 mbCacheCityIds merchant opCities limitVal offsetVal mbRideStatus mbPaymentMode mbRideShortId mbRideId mbCustomerPhoneDBHash mbDriverPhoneDBHash mbDriverIdParam mbDriverPhoneNo now mbFrom mbTo mbFromAmount mbToAmount mbFleetOwnerId = do
  mbDriver <- case mbDriverPhoneDBHash of
    Just _driverPhoneDBHash ->
      findOneWithKV
        [ Se.And
            [ Se.Is BeamP.merchantId $ Se.Eq merchant.id.getId,
              Se.Is BeamP.mobileNumberHash $ Se.Eq mbDriverPhoneDBHash,
              Se.Is BeamP.role $ Se.Eq DRIVER
            ]
        ]
    Nothing ->
      pure Nothing

  let mbDriverId = mbDriverIdParam <|> (getId . (.id) <$> mbDriver)

  logDebug $ "mbDriverId: " <> show mbDriverId
  logDebug $ "mbDriverPhoneNo: " <> show mbDriverPhoneNo

  case mbRideShortId of
    Just rideShortId -> do
      ride <- findOneWithKV [Se.Is BeamR.shortId $ Se.Eq $ getShortId rideShortId] >>= fromMaybeM (RideNotFound $ "for ride shortId: " <> rideShortId.getShortId)
      case mbDriverId of
        Just did | ride.driverId.getId /= did -> throwError $ InvalidRequest "Ride not found for driver"
        _ -> pure ()
      rideDetails <- findOneWithKV [Se.Is BeamRD.id $ Se.Eq $ getId ride.id] >>= fromMaybeM (RideNotFound $ "for ride id: " <> ride.id.getId)
      pure $ mkRideItemV2 <$> [(rideShortId, ride.id, ride.createdAt, rideDetails.driverName, rideDetails.driverNumber, ride.status) | isInOpCities ride.merchantOperatingCityId]
    Nothing -> do
      zippedRides <-
        case (mbDriverPhoneDBHash, mbCustomerPhoneDBHash) of
          (Just _driverPhoneDBHash, _) | isNothing mbDriver -> pure []
          (Just _driverPhoneDBHash, _) -> do
            rides <-
              findAllWithOptionsKV
                [ Se.And
                    ( [Se.Is BeamR.merchantOperatingCityId $ Se.In $ map (Just . getId . (.id)) opCities]
                        <> [Se.Is BeamR.status $ Se.Eq (fromJust mbRideStatus) | isJust mbRideStatus]
                        <> [Se.Is BeamR.createdAt $ Se.GreaterThanOrEq $ (roundToMidnightUTC $ fromJust mbFrom) | isJust mbFrom]
                        <> [Se.Is BeamR.createdAt $ Se.LessThanOrEq $ (roundToMidnightUTCToDate $ fromJust mbTo) | isJust mbTo]
                        <> [Se.Is BeamR.driverId $ Se.Eq $ fromJust mbDriverId | isJust mbDriverId]
                        <> maybe [] (\foid -> [Se.Is BeamR.fleetOwnerId $ Se.Eq (Just foid)]) mbFleetOwnerId
                        <> cacheCityCond
                    )
                ]
                (Se.Desc BeamR.createdAt)
                (Just $ limitVal)
                (Just $ offsetVal)
            pure $ mkRideItemUsingMapsV2 rides mbDriver
          (_, Just customerPhoneDBHash) -> do
            case mbTo of
              Just toDate | roundToMidnightUTCToDate toDate >= now -> do
                riderDetails <- findAllWithKV [Se.Is BeamRDR.mobileNumberHash $ Se.Eq customerPhoneDBHash, Se.Is BeamRDR.merchantId $ Se.Eq $ getId merchant.id]
                bookings <-
                  findAllFromKvRedis
                    [ Se.And
                        ( [Se.Is BeamB.riderId $ Se.In (Just . getId . RiderDetails.id <$> riderDetails)]
                            <> [Se.Is BeamB.createdAt $ Se.GreaterThanOrEq $ roundToMidnightUTC $ fromJust mbFrom | isJust mbFrom]
                            <> [Se.Is BeamB.createdAt $ Se.LessThanOrEq $ roundToMidnightUTCToDate $ fromJust mbTo | isJust mbTo]
                        )
                    ]
                    Nothing
                rides <-
                  findAllFromKvRedis
                    [ Se.And
                        ( [Se.Is BeamR.bookingId $ Se.In (getId . Booking.id <$> bookings)]
                            <> [Se.Is BeamR.status $ Se.Eq (fromJust mbRideStatus) | isJust mbRideStatus]
                            <> maybe [] (\foid -> [Se.Is BeamR.fleetOwnerId $ Se.Eq (Just foid)]) mbFleetOwnerId
                            <> [Se.Is BeamR.driverId $ Se.Eq did | Just did <- [mbDriverId]]
                            <> cacheCityCond
                        )
                    ]
                    Nothing
                rideDetails <- findAllFromKvRedis [Se.Is BeamRD.id $ Se.In $ getId . Ride.id <$> rides] Nothing
                pure $ mkRideItemUsingMaps rides rideDetails bookings riderDetails
              _ -> pure []
          _ -> pure []

      results <- case (mbDriverPhoneDBHash, mbCustomerPhoneDBHash) of
        (Just _driverPhoneDBHash, _) -> pure []
        (_, _) -> do
          dbConf <- getReplicaBeamConfig
          res <- L.runDB dbConf $
            L.findRows $
              B.select $
                B.limit_ (fromIntegral limitVal) $
                  B.offset_ (fromIntegral offsetVal) $
                    B.filter_'
                      ( \(ride, rideDetails, booking, riderDetails) ->
                          booking.providerId B.==?. B.val_ (getId merchant.id)
                            B.&&?. (B.sqlBool_ (ride.merchantOperatingCityId `B.in_` map (B.val_ . Just . getId . (.id)) opCities) B.||?. (B.sqlBool_ (B.isNothing_ ride.merchantOperatingCityId) B.&&?. B.sqlBool_ (B.val_ (merchant.city `elem` map (.city) opCities))))
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\rideShortId -> ride.shortId B.==?. B.val_ (getShortId rideShortId)) mbRideShortId
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\hash -> riderDetails.mobileNumberHash B.==?. B.val_ hash) mbCustomerPhoneDBHash
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\hash -> rideDetails.driverNumberHash B.==?. B.val_ (Just hash)) mbDriverPhoneDBHash
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\defaultFrom -> B.sqlBool_ $ ride.createdAt B.>=. B.val_ (roundToMidnightUTC defaultFrom)) mbFrom
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\defaultTo -> B.sqlBool_ $ ride.createdAt B.<=. B.val_ (roundToMidnightUTCToDate defaultTo)) mbTo
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\rideStatus -> ride.status B.==?. B.val_ rideStatus) mbRideStatus
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\rid -> ride.id B.==?. B.val_ (getId rid)) mbRideId
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\did -> ride.driverId B.==?. B.val_ did) mbDriverId
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\foid -> ride.fleetOwnerId B.==?. B.val_ (Just foid)) mbFleetOwnerId
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\pm -> mkPaymentModeCond booking pm) mbPaymentMode
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\fa -> B.sqlBool_ $ ride.fareAmount B.>=. B.val_ (Just fa)) mbFromAmount
                            B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\ta -> B.sqlBool_ $ ride.fareAmount B.<=. B.val_ (Just ta)) mbToAmount
                      )
                      do
                        booking' <- B.all_ (BeamCommon.booking BeamCommon.atlasDB)
                        ride' <- B.join_' (BeamCommon.ride BeamCommon.atlasDB) (\ride'' -> BeamR.bookingId ride'' B.==?. BeamB.id booking')
                        rideDetails' <- B.join_' (BeamCommon.rideDetails BeamCommon.atlasDB) (\rideDetails'' -> ride'.id B.==?. BeamRD.id rideDetails'')
                        riderDetails' <- B.join_' (BeamCommon.rDetails BeamCommon.atlasDB) (\riderDetails'' -> B.just_ (BeamRDR.id riderDetails'') B.==?. BeamB.riderId booking')
                        pure (ride', rideDetails', booking', riderDetails')
          case res of
            Right x -> do
              let rides = fst' <$> x
                  rideDetails = snd' <$> x
                  bookings = thd' <$> x
                  riderDetails = fth' <$> x
              r <- catMaybes <$> mapM fromTType' rides
              rd <- catMaybes <$> mapM fromTType' rideDetails
              bk <- catMaybes <$> mapM fromTType' bookings
              rdr <- catMaybes <$> mapM fromTType' riderDetails
              pure $ mkRideItemUsingMaps r rd bk rdr
            Left err -> do
              logError $ "FAILED_TO_FETCH_RIDE_LIST" <> show err
              pure []

      let rideIds = HS.fromList $ map (\item -> item.rideId) zippedRides
          uniqueResults = filter (\item -> not $ HS.member (item.rideId) rideIds) results

      pure $ zippedRides <> uniqueResults
  where
    cacheCityCond = maybe [] (\cityIds -> [Se.Is BeamR.merchantOperatingCityId $ Se.In (Just . getId <$> cityIds)]) mbCacheCityIds

    -- The list can cover several cities; a ride or booking found by its own id, phone or vehicle has to be in one of them.
    isInOpCities :: Id DMOC.MerchantOperatingCity -> Bool
    isInOpCities cityId = cityId `elem` map (.id) opCities

    mkRideItemV2 :: (ShortId Ride, Id Ride, UTCTime, Text, Maybe (EncryptedHashed Text), DRide.RideStatus) -> RideItemV2
    mkRideItemV2 (rideShortId, rideId, rideCreatedAt, driverName, driverPhoneNo, rideStatus) = do
      RideItemV2 {rideShortId, rideId, rideCreatedAt, driverName, driverPhoneNo, rideStatus}

    mkRideItemUsingMapsV2 :: [DDR.Ride] -> Maybe Person -> [RideItemV2]
    mkRideItemUsingMapsV2 rides mbDriver =
      let driverName = case mbDriver of
            Just driver -> driver.firstName
            Nothing -> ""
          driverPhoneNo = case mbDriver of
            Just driver -> driver.mobileNumber
            Nothing -> Nothing
       in mapMaybe
            ( \ride -> do
                Just (mkRideItemV2 (ride.shortId, ride.id, ride.createdAt, driverName, driverPhoneNo, ride.status))
            )
            rides

    mkRideItemUsingMaps :: [DDR.Ride] -> [RideDetails.RideDetails] -> [Booking.Booking] -> [RiderDetails.RiderDetails] -> [RideItemV2]
    mkRideItemUsingMaps rides rideDetails bookings riderDetails =
      let rideDetailsMap = HMS.fromList [(rideDetail.id, rideDetail) | rideDetail <- rideDetails]
          bookingsMap = HMS.fromList [(booking.id, booking) | booking <- bookings]
          riderDetailsMap = HMS.fromList [(riderDetail.id, riderDetail) | riderDetail <- riderDetails]
       in mapMaybe
            ( \ride -> do
                rideDetail <- ride.id `HMS.lookup` rideDetailsMap
                booking <- ride.bookingId `HMS.lookup` bookingsMap
                guard (isInOpCities ride.merchantOperatingCityId)
                _riderDetail <- booking.riderId >>= (`HMS.lookup` riderDetailsMap)
                Just (mkRideItemV2 (ride.shortId, ride.id, ride.createdAt, rideDetail.driverName, rideDetail.driverNumber, ride.status))
            )
            rides

    fst' (x, _, _, _) = x
    snd' (_, y, _, _) = y
    thd' (_, _, z, _) = z
    fth' (_, _, _, w) = w

data StuckRideItem = StuckRideItem
  { rideId :: Id Ride,
    bookingId :: Id Booking,
    driverId :: Id Person,
    driverActive :: Bool
  }

findStuckRideItems :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Merchant -> DMOC.MerchantOperatingCity -> [Id Booking] -> UTCTime -> m [StuckRideItem]
findStuckRideItems merchant opCity bookingIds now = do
  let now6HrBefore = addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now
  bookings <-
    findAllWithKV
      [ Se.And
          [ Se.Is BeamB.providerId $ Se.Eq merchant.id.getId,
            Se.Is BeamB.merchantOperatingCityId (Se.Eq $ Just opCity.id.getId),
            Se.Is BeamB.id $ Se.In $ getId <$> bookingIds,
            Se.Is BeamB.tripCategory $ Se.In [Nothing, Just (DTC.OneWay DTC.OneWayOnDemandDynamicOffer), Just (DTC.OneWay DTC.OneWayOnDemandStaticOffer), Just (DTC.OneWay DTC.OneWayRideOtp)],
            Se.Or
              ( [Se.Is BeamB.merchantOperatingCityId $ Se.Eq (Just $ getId opCity.id)]
                  <> [Se.Is BeamB.merchantOperatingCityId $ Se.Eq Nothing | merchant.city == opCity.city]
              )
          ]
      ]
  rides <-
    findAllWithKV
      [ Se.And
          [ Se.Is BeamR.status $ Se.Eq Ride.NEW,
            Se.Is BeamR.createdAt $ Se.LessThanOrEq now6HrBefore,
            Se.Is BeamR.bookingId $ Se.In $ getId . DBooking.id <$> bookings
          ]
      ]
  driverInfos <- findAllDriverInfromationFromRides rides
  let rideBooking = foldl' (getRideWithBooking bookings) [] rides
  let rideBookingDriverInfo = foldl' (getRideWithBookingDriverInfo driverInfos) [] rideBooking
  pure $ mkStuckRideItem <$> rideBookingDriverInfo
  where
    getRideWithBooking bookings acc ride' =
      let bookings' = filter (\x -> x.id == ride'.bookingId) bookings
       in acc <> ((\x -> (ride', x.id)) <$> bookings')

    getRideWithBookingDriverInfo driverInfos acc (ride', booking') =
      let driverInfos' = filter (\x -> x.driverId == ride'.driverId) driverInfos
       in acc <> ((\x -> (ride'.id, booking', x.driverId, x.active)) <$> driverInfos')

    mkStuckRideItem (rideId, bookingId, driverId, driverActive) = StuckRideItem {..}

findLastRideAssigned :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe Ride)
findLastRideAssigned (Id driverId) = findAllWithOptionsKV [Se.Is BeamR.driverId $ Se.Eq driverId] (Se.Desc BeamR.createdAt) (Just 1) Nothing <&> listToMaybe

findRideBookingsById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Merchant -> DMOC.MerchantOperatingCity -> [Id Booking] -> m (HashMap.HashMap Text (Booking, Maybe DRide.Ride))
findRideBookingsById merchant moCity bookingIds = do
  bookings <- findBookingsById merchant moCity bookingIds
  rides <- findRidesByBookingId (bookings <&> (.id))
  let tuple = map (\booking -> (getId booking.id, (booking, Kernel.Prelude.find (\ride -> ride.bookingId == booking.id) rides))) bookings
  pure $ HashMap.fromList tuple

findBookingsById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Merchant -> DMOC.MerchantOperatingCity -> [Id Booking] -> m [Booking]
findBookingsById merchant moCity bookingIds =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamB.id $ Se.In $ getId <$> bookingIds,
          Se.Or
            ( [Se.Is BeamB.merchantOperatingCityId $ Se.Eq $ Just (getId moCity.id)]
                <> [Se.Is BeamB.merchantOperatingCityId $ Se.Eq Nothing | moCity.city == merchant.city]
            )
        ]
    ]

findRidesByBookingId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Booking] -> m [DRide.Ride]
findRidesByBookingId bookingIds = findAllWithKV [Se.Is BeamR.bookingId $ Se.In $ getId <$> bookingIds]

findCancelledBookingId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m [Id Booking]
findCancelledBookingId (Id driverId) = findAllWithKV [Se.And [Se.Is BeamR.driverId $ Se.Eq driverId, Se.Is BeamR.status $ Se.Eq Ride.CANCELLED]] <&> (Ride.bookingId <$>)

findRideByRideShortId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => ShortId Ride -> m (Maybe Ride)
findRideByRideShortId (ShortId shortId) = findOneWithKV [Se.Is BeamR.shortId $ Se.Eq shortId]

createMapping :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> Text -> Maybe (Id Merchant) -> Maybe (Id MerchantOperatingCity) -> m (DLM.LocationMapping, Maybe DLM.LocationMapping)
createMapping bookingId rideId merchantId merchantOperatingCityId = do
  fromLocationMapping <- QLM.getLatestStartByEntityId bookingId >>= fromMaybeM (FromLocationMappingNotFound bookingId)
  fromLocationRideMapping <- SLM.buildPickUpLocationMapping fromLocationMapping.locationId rideId DLM.RIDE merchantId merchantOperatingCityId

  mbToLocationMapping <- QLM.getLatestEndByEntityId bookingId
  mbToLocationRideMapping <- (\toLocMap -> SLM.buildDropLocationMapping toLocMap.locationId rideId DLM.RIDE merchantId merchantOperatingCityId) `mapM` mbToLocationMapping

  QLM.create fromLocationRideMapping
  whenJust mbToLocationRideMapping QLM.create
  return (fromLocationRideMapping, mbToLocationRideMapping)

findTotalRidesInDay :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> UTCTime -> m [DRide.Ride]
findTotalRidesInDay (Id driverId) time = do
  let todayStart = UTCTime (utctDay time) 0
  findAllWithKV
    [ Se.And
        [ Se.Is BeamR.status $ Se.Eq Ride.COMPLETED,
          Se.Is BeamR.createdAt $ Se.GreaterThanOrEq todayStart,
          Se.Is BeamR.driverId $ Se.Eq driverId
        ]
    ]

getRideId :: RideItem -> Id Ride.Ride
getRideId rideItem = rideItem.rideDetails.id

-- NOTE : This query shouldn't be modified with status as parameter as it has partial index
notOnRide :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m Bool
notOnRide (Id driverId) =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamR.driverId $ Se.Eq driverId,
          Se.Is BeamR.status $ Se.In [Ride.INPROGRESS, Ride.NEW]
        ]
    ]
    <&> (null . filter (not . isNudgeRide))

notOnNudgeRide :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m Bool
notOnNudgeRide (Id driverId) =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamR.driverId $ Se.Eq driverId,
          Se.Is BeamR.status $ Se.In [Ride.INPROGRESS, Ride.NEW]
        ]
    ]
    <&> (null . filter isNudgeRide)

getActiveNudgeRidesByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m [Ride]
getActiveNudgeRidesByDriverId (Id personId) =
  findAllWithKVAndConditionalDB [Se.And [Se.Is BeamR.driverId $ Se.Eq personId, Se.Is BeamR.status $ Se.In [Ride.INPROGRESS, Ride.NEW]]] (Just (Se.Asc BeamR.createdAt))
    <&> filter isNudgeRide

findRidesFromDB :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Ride] -> m [Ride]
findRidesFromDB rideIds = findAllWithDb [Se.Is BeamR.id $ Se.In (getId <$> rideIds)]

updatePassedThroughDestinationAndFinalFarePolicyId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Ride -> Bool -> Id DFP.FarePolicy -> m ()
updatePassedThroughDestinationAndFinalFarePolicyId rideId passedThroughDrop farePolicyId = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamR.passedThroughDestination $ Just passedThroughDrop,
      Se.Set BeamR.finalFarePolicyId $ Just (getId farePolicyId),
      Se.Set BeamR.updatedAt now
    ]
    [Se.Is BeamR.id (Se.Eq $ getId rideId)]

findLatestRideByDriverId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> m (Maybe Ride)
findLatestRideByDriverId (Id driverId) = findAllWithKVAndConditionalDB [Se.Is BeamR.driverId $ Se.Eq driverId] (Just (Se.Desc BeamR.createdAt)) <&> listToMaybe

findByIds ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  [Id Ride] ->
  m [Ride]
findByIds rideIds = do
  findAllWithKV [Se.Is BeamR.id $ Se.In $ getId <$> rideIds]

-- | Find all rides linked to a subscription purchase ID.
-- Uses Postgres ANY so FIFO-boundary rides with multiple subscription IDs are included (exact Eq Just [id] would miss those arrays).
findAllBySubscriptionPurchaseId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DSP.SubscriptionPurchase ->
  m [Ride]
findAllBySubscriptionPurchaseId (Id subPurchaseId) = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.filter_'
            ( \ride ->
                B.sqlBool_
                  ( (B.customExpr_ (\sid rideSubPurchaseIds -> sid <> " = ANY (COALESCE(" <> rideSubPurchaseIds <> ", ARRAY[]::text[]))") :: B.QExpr Postgres s Text -> B.QExpr Postgres s (Maybe [Text]) -> B.QExpr Postgres s Bool)
                      (B.val_ subPurchaseId)
                      ride.subscriptionPurchaseIds
                  )
            )
            $ B.all_ (BeamCommon.ride BeamCommon.atlasDB)
  case res of
    Right rows -> catMaybes <$> mapM fromTType' rows
    Left err -> do
      logError $
        "findAllBySubscriptionPurchaseId failed for subscriptionId="
          <> subPurchaseId
          <> " error="
          <> show err
      pure []

-- | Fetch RideSubscriptionDebit ledger entries for a subscription purchase via ride <-> ledger join.
-- Intended to avoid per-ride getEntriesByReference calls in subscription wallet ledger flows.
findSubscriptionRideDebitLedgerEntriesByJoin ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  Id DSP.SubscriptionPurchase ->
  Id FinanceAccount.Account ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Int ->
  Int ->
  m [FinanceLedgerEntry.LedgerEntry]
findSubscriptionRideDebitLedgerEntriesByJoin rideDebitReferenceType (Id subPurchaseId) accountId mbFrom mbTo mbSourceType mbConcernedIndividualId limit offset = do
  let accountIdText = getId accountId
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.limit_ (fromIntegral limit) $
            B.offset_ (fromIntegral offset) $
              B.orderBy_ (\(_, ledgerEntry) -> B.desc_ ledgerEntry.timestamp) $
                B.filter_'
                  ( \(ride, ledgerEntry) ->
                      -- Contains check: ride may link to multiple subscriptions on FIFO boundary.
                      B.sqlBool_
                        ( (B.customExpr_ (\sid rideSubPurchaseIds -> sid <> " = ANY (COALESCE(" <> rideSubPurchaseIds <> ", ARRAY[]::text[]))") :: B.QExpr Postgres s Text -> B.QExpr Postgres s (Maybe [Text]) -> B.QExpr Postgres s Bool)
                            (B.val_ subPurchaseId)
                            ride.subscriptionPurchaseIds
                        )
                        B.&&?. B.sqlBool_
                          ( ledgerEntry.fromAccountId B.==. B.val_ accountIdText
                              B.||. ledgerEntry.toAccountId B.==. B.val_ accountIdText
                          )
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\from -> B.sqlBool_ $ ledgerEntry.timestamp B.>=. B.val_ from) mbFrom
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\to -> B.sqlBool_ $ ledgerEntry.timestamp B.<=. B.val_ to) mbTo
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\sourceType -> B.sqlBool_ $ ledgerEntry.referenceType B.==. B.val_ sourceType) mbSourceType
                        B.&&?. maybe (B.sqlBool_ $ B.val_ True) (\cid -> B.sqlBool_ $ ledgerEntry.concernedIndividualId B.==. B.val_ (Just cid)) mbConcernedIndividualId
                  )
                  do
                    ride' <- B.all_ (BeamCommon.ride BeamCommon.atlasDB)
                    ledgerEntry' <-
                      B.join_
                        (BeamCommon.financeLedgerEntry BeamCommon.atlasDB)
                        ( \ledgerEntry'' ->
                            ledgerEntry''.referenceType B.==. B.val_ rideDebitReferenceType
                              B.&&. ledgerEntry''.referenceId B.==. ride'.bookingId
                        )
                    pure (ride', ledgerEntry')
  case res of
    Right rows -> catMaybes <$> mapM (fromTType' . snd) rows
    Left err -> do
      logError $
        "findSubscriptionRideDebitLedgerEntriesByJoin failed for subscriptionId="
          <> subPurchaseId
          <> " error="
          <> show err
      pure []

findFirstUpcomingOrActiveByDriverIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Person] -> m (Maybe Ride)
findFirstUpcomingOrActiveByDriverIds [] = pure Nothing
findFirstUpcomingOrActiveByDriverIds driverIds =
  findOneWithKV [Se.And [Se.Is BeamR.driverId $ Se.In $ getId <$> driverIds, Se.Is BeamR.status $ Se.In [Ride.UPCOMING, Ride.INPROGRESS, Ride.NEW]]]
