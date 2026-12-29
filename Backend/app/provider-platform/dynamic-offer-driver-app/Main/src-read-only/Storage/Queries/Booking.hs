{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.Booking (module Storage.Queries.Booking, module ReExport) where

import qualified BecknV2.OnDemand.FareBreakup.Tax
import qualified Domain.Types.Booking
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.Booking as Beam
import Storage.Queries.BookingExtra as ReExport

existsByTransactionIdAndStatuses :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Text -> [Domain.Types.Booking.BookingStatus] -> m Bool
existsByTransactionIdAndStatuses transactionId status = do atLeastOneExist [Se.And [Se.Is Beam.transactionId $ Se.Eq transactionId, Se.Is Beam.status $ Se.In status]]

updateEstimatedDistanceAndFare ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Types.Common.Meters ->
  Kernel.Types.Id.Id Domain.Types.Booking.Booking ->
  m ()
updateEstimatedDistanceAndFare estimatedFare estimatedDistance id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.estimatedFare estimatedFare, Se.Set Beam.estimatedDistance estimatedDistance, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateIsPickupOrDestinationEdited :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m ()
updateIsPickupOrDestinationEdited isPickupOrDestinationEdited id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.isPickupOrDestinationEdited isPickupOrDestinationEdited, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateNumberOfPassengers :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m ()
updateNumberOfPassengers numberOfPassengers id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.numberOfPassengers numberOfPassengers, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updatePaymentStatus :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m ()
updatePaymentStatus paymentStatus id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.paymentStatus paymentStatus, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateRiderCallIdentity :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m ()
updateRiderCallIdentity riderCallIdentity id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.riderCallIdentity riderCallIdentity, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateTaxRates :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe BecknV2.OnDemand.FareBreakup.Tax.DriverTaxRates -> Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m ()
updateTaxRates taxRates id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.taxRates (toJSON <$> taxRates), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]
