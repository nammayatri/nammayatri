{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.FRFSOnboardTicket where

import qualified Domain.Types.FRFSOnboardTicket
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.FRFSOnboardTicket as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket] -> m ()
createMany = traverse_ create

findByClientTxnId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Text -> m (Maybe Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket)
findByClientTxnId clientTxnId = do findOneWithKV [Se.And [Se.Is Beam.clientTxnId $ Se.Eq clientTxnId]]

findByPaymentReference :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> m (Maybe Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket)
findByPaymentReference paymentReference = do findOneWithKV [Se.And [Se.Is Beam.paymentReference $ Se.Eq paymentReference]]

markVoided ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Domain.Types.FRFSOnboardTicket.OnboardTicketStatus ->
  (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Text -> m ()))))
markVoided status voidedAt voidFlagged voidReason clientTxnId = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.status status,
      Se.Set Beam.voidedAt voidedAt,
      Se.Set Beam.voidFlagged voidFlagged,
      Se.Set Beam.voidReason voidReason,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.clientTxnId $ Se.Eq clientTxnId]]

updatePaymentStatus ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Domain.Types.FRFSOnboardTicket.OnboardTicketStatus ->
  (Kernel.Types.Id.Id Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket -> m ())
updatePaymentStatus status id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.status status, Se.Set Beam.updatedAt _now] [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket -> m (Maybe Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket -> m ()
updateByPrimaryKey (Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.bookingId (Kernel.Types.Id.getId <$> bookingId),
      Se.Set Beam.clientTxnId clientTxnId,
      Se.Set Beam.conductorId conductorId,
      Se.Set Beam.depotNo depotNo,
      Se.Set Beam.deviceFare deviceFare,
      Se.Set Beam.deviceId deviceId,
      Se.Set Beam.driverId driverId,
      Se.Set Beam.driverName driverName,
      Se.Set Beam.fareMismatch fareMismatch,
      Se.Set Beam.fromSource fromSource,
      Se.Set Beam.fromStopCode fromStopCode,
      Se.Set Beam.fromStopName fromStopName,
      Se.Set Beam.issuedAt issuedAt,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.packVersion packVersion,
      Se.Set Beam.payerPersonId (Kernel.Types.Id.getId <$> payerPersonId),
      Se.Set Beam.paymentMode paymentMode,
      Se.Set Beam.paymentReference paymentReference,
      Se.Set Beam.quantity quantity,
      Se.Set Beam.receiptNo receiptNo,
      Se.Set Beam.routeCode routeCode,
      Se.Set Beam.serverFare serverFare,
      Se.Set Beam.serviceTier serviceTier,
      Se.Set Beam.status status,
      Se.Set Beam.syncedAt syncedAt,
      Se.Set Beam.toStopCode toStopCode,
      Se.Set Beam.toStopName toStopName,
      Se.Set Beam.tripId tripId,
      Se.Set Beam.tripVerified tripVerified,
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.vehicleNumber vehicleNumber,
      Se.Set Beam.voidFlagged voidFlagged,
      Se.Set Beam.voidReason voidReason,
      Se.Set Beam.voidedAt voidedAt,
      Se.Set Beam.waybillNo waybillNo
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.FRFSOnboardTicket Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket where
  fromTType' (Beam.FRFSOnboardTicketT {..}) = do
    pure $
      Just
        Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket
          { bookingId = Kernel.Types.Id.Id <$> bookingId,
            clientTxnId = clientTxnId,
            conductorId = conductorId,
            createdAt = createdAt,
            depotNo = depotNo,
            deviceFare = deviceFare,
            deviceId = deviceId,
            driverId = driverId,
            driverName = driverName,
            fareMismatch = fareMismatch,
            fromSource = fromSource,
            fromStopCode = fromStopCode,
            fromStopName = fromStopName,
            id = Kernel.Types.Id.Id id,
            issuedAt = issuedAt,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            packVersion = packVersion,
            payerPersonId = Kernel.Types.Id.Id <$> payerPersonId,
            paymentMode = paymentMode,
            paymentReference = paymentReference,
            quantity = quantity,
            receiptNo = receiptNo,
            routeCode = routeCode,
            serverFare = serverFare,
            serviceTier = serviceTier,
            status = status,
            syncedAt = syncedAt,
            toStopCode = toStopCode,
            toStopName = toStopName,
            tripId = tripId,
            tripVerified = tripVerified,
            updatedAt = updatedAt,
            vehicleNumber = vehicleNumber,
            voidFlagged = voidFlagged,
            voidReason = voidReason,
            voidedAt = voidedAt,
            waybillNo = waybillNo
          }

instance ToTType' Beam.FRFSOnboardTicket Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket where
  toTType' (Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket {..}) = do
    Beam.FRFSOnboardTicketT
      { Beam.bookingId = Kernel.Types.Id.getId <$> bookingId,
        Beam.clientTxnId = clientTxnId,
        Beam.conductorId = conductorId,
        Beam.createdAt = createdAt,
        Beam.depotNo = depotNo,
        Beam.deviceFare = deviceFare,
        Beam.deviceId = deviceId,
        Beam.driverId = driverId,
        Beam.driverName = driverName,
        Beam.fareMismatch = fareMismatch,
        Beam.fromSource = fromSource,
        Beam.fromStopCode = fromStopCode,
        Beam.fromStopName = fromStopName,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.issuedAt = issuedAt,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.packVersion = packVersion,
        Beam.payerPersonId = Kernel.Types.Id.getId <$> payerPersonId,
        Beam.paymentMode = paymentMode,
        Beam.paymentReference = paymentReference,
        Beam.quantity = quantity,
        Beam.receiptNo = receiptNo,
        Beam.routeCode = routeCode,
        Beam.serverFare = serverFare,
        Beam.serviceTier = serviceTier,
        Beam.status = status,
        Beam.syncedAt = syncedAt,
        Beam.toStopCode = toStopCode,
        Beam.toStopName = toStopName,
        Beam.tripId = tripId,
        Beam.tripVerified = tripVerified,
        Beam.updatedAt = updatedAt,
        Beam.vehicleNumber = vehicleNumber,
        Beam.voidFlagged = voidFlagged,
        Beam.voidReason = voidReason,
        Beam.voidedAt = voidedAt,
        Beam.waybillNo = waybillNo
      }
