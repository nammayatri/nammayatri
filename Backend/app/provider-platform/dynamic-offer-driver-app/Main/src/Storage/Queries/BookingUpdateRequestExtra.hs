module Storage.Queries.BookingUpdateRequestExtra where

import Database.Beam.Postgres (Postgres)
import Domain.Types.Booking
import Domain.Types.BookingUpdateRequest
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.BookingUpdateRequest as Beam
import Storage.Queries.OrphanInstances.BookingUpdateRequest ()

-- Extra code goes here --

-- | A booking's destination and stop changes, oldest first.
findAllLocationEditsByBookingId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> m [BookingUpdateRequest]
findAllLocationEditsByBookingId bookingId =
  findAllWithOptionsKV [Se.And [Se.Is Beam.bookingId $ Se.Eq bookingId.getId, isLocationEdit]] (Se.Asc Beam.createdAt) Nothing Nothing

findLocationEditByBookingIdAndStatus :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Booking -> BookingUpdateRequestStatus -> m (Maybe BookingUpdateRequest)
findLocationEditByBookingIdAndStatus bookingId status =
  findOneWithKV [Se.And [Se.Is Beam.bookingId $ Se.Eq bookingId.getId, Se.Is Beam.status $ Se.Eq status, isLocationEdit]]

-- | An AC upgrade request changes no location. Destination changes made before the column was added have no change type,
-- and a plain "not equal" leaves nulls out.
isLocationEdit :: Se.Clause Postgres Beam.BookingUpdateRequestT
isLocationEdit = Se.Or [Se.Is Beam.changeType $ Se.Eq Nothing, Se.Is Beam.changeType $ Se.Not $ Se.Eq $ Just AC_UPGRADE]
