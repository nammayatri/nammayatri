module Storage.Queries.FRFSTicketBookingExtra where

import qualified BecknV2.FRFS.Enums as Spec
import Domain.Types.FRFSTicketBooking
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBookingStatus
import qualified Domain.Types.JourneyLeg as DJL
import Domain.Types.Person
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.FRFSTicketBooking as Beam
import Storage.Queries.OrphanInstances.FRFSTicketBooking ()

-- Extra code goes here --

updateFRFSTicketBookingVehicleDataById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Text ->
  Maybe DJL.BusBoardingMethod ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Spec.ServiceTierType ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Id FRFSTicketBooking ->
  m ()
updateFRFSTicketBookingVehicleDataById
  finalBoardedVehicleNumber
  finalBoardedVehicleNumberSource
  finalBoardedWaybillId
  finalBoardedScheduleNo
  finalBoardedDepotNo
  finalBoardedVehicleServiceTierType
  conductorId
  driverId
  driverName
  driverMobileNumber
  bookingId = do
    now <- getCurrentTime
    updateWithKV
      [ Se.Set Beam.finalBoardedVehicleNumber finalBoardedVehicleNumber,
        Se.Set Beam.finalBoardedVehicleNumberSource finalBoardedVehicleNumberSource,
        Se.Set Beam.finalBoardedWaybillId finalBoardedWaybillId,
        Se.Set Beam.finalBoardedScheduleNo finalBoardedScheduleNo,
        Se.Set Beam.finalBoardedDepotNo finalBoardedDepotNo,
        Se.Set Beam.finalBoardedVehicleServiceTierType finalBoardedVehicleServiceTierType,
        Se.Set Beam.conductorId conductorId,
        Se.Set Beam.driverId driverId,
        Se.Set Beam.driverName driverName,
        Se.Set Beam.driverMobileNumber driverMobileNumber,
        Se.Set Beam.updatedAt now
      ]
      [Se.Is Beam.id $ Se.Eq bookingId.getId]

updateFRFSTicketBookingVehicleNumberById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Text -> Id FRFSTicketBooking -> m ()
updateFRFSTicketBookingVehicleNumberById vehicleNumber bookingId = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.vehicleNumber vehicleNumber,
      Se.Set Beam.updatedAt now
    ]
    [Se.Is Beam.id $ Se.Eq bookingId.getId]

-- | The driver gave up waiting for this passenger at their stop; the count is what the manifest's NO_SHOW state and the
-- feed's no-show consequence (module S) read.
updateSharedCabNoShowsById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Int -> Id FRFSTicketBooking -> m ()
updateSharedCabNoShowsById noShows bookingId = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.sharedCabNoShows (Just noShows),
      Se.Set Beam.updatedAt now
    ]
    [Se.Is Beam.id $ Se.Eq bookingId.getId]

updateBookingAuthCodeById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Text -> Id FRFSTicketBooking -> m ()
updateBookingAuthCodeById bookingAuthCode id = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.bookingAuthCode bookingAuthCode, Se.Set Beam.updatedAt now] [Se.Is Beam.id $ Se.Eq (id.getId)]

insertPayerVpaIfNotPresent :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Text -> Id FRFSTicketBooking -> m ()
insertPayerVpaIfNotPresent (Just vpa) bookingId = do
  mbBooking <- findOneWithKV [Se.Is Beam.id $ Se.Eq (bookingId.getId)]
  whenJust mbBooking $ \booking -> do
    when (isNothing booking.payerVpa) $ do
      updatePayerVpaByBookingId bookingId vpa
  pure ()
insertPayerVpaIfNotPresent _ _ = pure ()

updatePayerVpaByBookingId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id FRFSTicketBooking -> Text -> m ()
updatePayerVpaByBookingId id payerVpa = do
  now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.payerVpa (Just payerVpa), Se.Set Beam.updatedAt now] [Se.Is Beam.id $ Se.Eq (id.getId)]

findAllByCashbackStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Int -> Maybe Int -> Maybe CashbackStatus -> m [FRFSTicketBooking]
findAllByCashbackStatus limit offset cashbackStatus = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.cashbackStatus $ Se.Eq cashbackStatus,
          Se.Is Beam.payerVpa $ Se.Not $ Se.Eq Nothing
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findAllByRiderId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Int -> Maybe Int -> Id Person -> Maybe Spec.VehicleCategory -> Maybe Text -> m [FRFSTicketBooking]
findAllByRiderId limit offset riderId mbVehicleCategory mbOverrideEntityId = do
  findAllWithOptionsKV
    [ Se.And
        ( [Se.Is Beam.riderId $ Se.Eq (Kernel.Types.Id.getId riderId)]
            <> [Se.Is Beam.vehicleType $ Se.Eq (fromJust mbVehicleCategory) | isJust mbVehicleCategory]
            <> [Se.Is Beam.overrideAppliedEntityId $ Se.Eq mbOverrideEntityId | isJust mbOverrideEntityId]
        )
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findAllByProviderNameAndCreatedAtAfterAndStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Text -> UTCTime -> DFRFSTicketBookingStatus.FRFSTicketBookingStatus -> m [FRFSTicketBooking]
findAllByProviderNameAndCreatedAtAfterAndStatus providerName createdAtAfter status = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.providerName $ Se.Eq providerName,
          Se.Is Beam.createdAt $ Se.GreaterThanOrEq createdAtAfter,
          Se.Is Beam.status $ Se.Eq status
        ]
    ]

findAllByTripId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Text -> m [FRFSTicketBooking]
findAllByTripId tripId = do
  findAllWithKV [Se.Is Beam.tripId $ Se.Eq (Just tripId)]

findAllConfirmedByTripId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Text -> m [FRFSTicketBooking]
findAllConfirmedByTripId tripId = do
  findAllWithKV
    [ Se.Is Beam.tripId $ Se.Eq (Just tripId),
      Se.Is Beam.status $ Se.Eq DFRFSTicketBookingStatus.CONFIRMED
    ]

-- | The manifest of one shared-route run: every CONFIRMED booking placed on the driver platform's ride for that run
-- (rideId is set when the ticket is issued against a materialised run, or when the allocator moves a passenger to
-- another run). Cancelled bookings drop out here; the passenger state of the rest is derived in
-- the shared-route passenger manifest.
findAllConfirmedByRideId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Text -> m [FRFSTicketBooking]
findAllConfirmedByRideId rideId =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.rideId $ Se.Eq (Just rideId),
          Se.Is Beam.status $ Se.Eq DFRFSTicketBookingStatus.CONFIRMED
        ]
    ]

-- | All confirmed bookings on a waybill (across all its trips), via the dedicated waybillNo secondary key
-- (set at booking creation from the tripId). Used to fan a waybill fleet/driver change out to the affected
-- customer tickets.
findAllConfirmedByWaybillNo :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Text -> m [FRFSTicketBooking]
findAllConfirmedByWaybillNo waybillNo = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.waybillNo $ Se.Eq (Just waybillNo),
          Se.Is Beam.status $ Se.Eq DFRFSTicketBookingStatus.CONFIRMED
        ]
    ]

-- | By primary key, so KV answers: a write not yet drained to the DB is seen.
findAllByIds :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Id FRFSTicketBooking] -> m [FRFSTicketBooking]
findAllByIds [] = pure []
findAllByIds ids = findAllWithKV [Se.Is Beam.id $ Se.In (getId <$> ids)]

-- | A pass term's bookings starting in [dayStart, dayEnd): the shuttle daily issue job's "already issued for day D?"
-- check, so a rerun never issues a second ticket. overrideAppliedEntityId is the PurchasedPassPayment id.
findAllByOverrideAppliedEntityIdAndStartTimeRange ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Text ->
  UTCTime ->
  UTCTime ->
  m [FRFSTicketBooking]
findAllByOverrideAppliedEntityIdAndStartTimeRange entityId dayStart dayEnd =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.overrideAppliedEntityId $ Se.Eq (Just entityId),
          Se.Is Beam.startTime $ Se.GreaterThanOrEq (Just dayStart),
          Se.Is Beam.startTime $ Se.LessThan (Just dayEnd)
        ]
    ]
