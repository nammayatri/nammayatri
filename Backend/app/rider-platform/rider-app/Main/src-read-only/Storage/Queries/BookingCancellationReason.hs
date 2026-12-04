{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.BookingCancellationReason (module Storage.Queries.BookingCancellationReason, module ReExport) where

import qualified Domain.Types.Booking
import qualified Domain.Types.BookingCancellationReason
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Maps.Types
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.BookingCancellationReason as Beam
import Storage.Queries.BookingCancellationReasonExtra as ReExport
import Storage.Queries.Transformers.BookingCancellationReason

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.BookingCancellationReason.BookingCancellationReason -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.BookingCancellationReason.BookingCancellationReason] -> m ()
createMany = traverse_ create

findByRideBookingId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m (Maybe Domain.Types.BookingCancellationReason.BookingCancellationReason)
findByRideBookingId bookingId = do findOneWithKV [Se.Is Beam.bookingId $ Se.Eq (Kernel.Types.Id.getId bookingId)]

updateRiderAcknowledgedAt :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m ())
updateRiderAcknowledgedAt riderAcknowledgedAt bookingId = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.riderAcknowledgedAt riderAcknowledgedAt, Se.Set Beam.updatedAt (Just _now)] [Se.Is Beam.bookingId $ Se.Eq (Kernel.Types.Id.getId bookingId)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m (Maybe Domain.Types.BookingCancellationReason.BookingCancellationReason)
findByPrimaryKey bookingId = do findOneWithKV [Se.And [Se.Is Beam.bookingId $ Se.Eq (Kernel.Types.Id.getId bookingId)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.BookingCancellationReason.BookingCancellationReason -> m ()
updateByPrimaryKey (Domain.Types.BookingCancellationReason.BookingCancellationReason {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.additionalInfo additionalInfo,
      Se.Set Beam.distanceUnit (Kernel.Prelude.Just distanceUnit),
      Se.Set Beam.driverCancellationLocationLat (driverCancellationLocation <&> Kernel.External.Maps.Types.lat),
      Se.Set Beam.driverCancellationLocationLon (driverCancellationLocation <&> Kernel.External.Maps.Types.lon),
      Se.Set Beam.driverDistToPickup (Kernel.Types.Common.distanceToMeters <$> driverDistToPickup),
      Se.Set Beam.driverDistToPickupValue (Kernel.Types.Common.distanceToHighPrecDistance distanceUnit <$> driverDistToPickup),
      Se.Set Beam.faultParty faultParty,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId <$> merchantId),
      Se.Set Beam.reasonCode reasonCode,
      Se.Set Beam.reasonStage reasonStage,
      Se.Set Beam.rideId (Kernel.Types.Id.getId <$> rideId),
      Se.Set Beam.riderAcknowledgedAt riderAcknowledgedAt,
      Se.Set Beam.riderId (Kernel.Types.Id.getId <$> riderId),
      Se.Set Beam.source source,
      Se.Set Beam.updatedAt (Just _now)
    ]
    [Se.And [Se.Is Beam.bookingId $ Se.Eq (Kernel.Types.Id.getId bookingId)]]
