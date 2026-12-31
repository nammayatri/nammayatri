{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module VehicleRecovery.Storage.Queries.VehicleRecovery where

import qualified DashboardAlert.Domain.Types.Common
import qualified Data.Aeson
import qualified Data.Text
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified VehicleRecovery.Domain.Types.VehicleRecovery
import qualified VehicleRecovery.Storage.Beam.VehicleRecovery as Beam
import qualified VehicleRecovery.Storage.BeamFlow

create :: (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) => VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> m ()
create = createWithKV

createMany :: (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) => [VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery] -> m ()
createMany = traverse_ create

findByPaymentOrderId :: (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Data.Text.Text -> m (Maybe VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
findByPaymentOrderId paymentOrderId = do findOneWithKV [Se.Is Beam.paymentOrderId $ Se.Eq paymentOrderId]

findBySource ::
  (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) =>
  VehicleRecovery.Domain.Types.VehicleRecovery.RecoverySourceType ->
  Data.Text.Text ->
  m (Maybe VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
findBySource sourceType sourceId = do findOneWithKV [Se.And [Se.Is Beam.sourceType $ Se.Eq sourceType, Se.Is Beam.sourceId $ Se.Eq sourceId]]

findBySources ::
  (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) =>
  VehicleRecovery.Domain.Types.VehicleRecovery.RecoverySourceType ->
  [Data.Text.Text] ->
  m [VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery]
findBySources sourceType sourceId = do findAllWithKV [Se.And [Se.Is Beam.sourceType $ Se.Eq sourceType, Se.Is Beam.sourceId $ Se.In sourceId]]

findTowingsByAgency ::
  (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryType ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  m [VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery]
findTowingsByAgency limit offset recoveryType agencyId = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.recoveryType $ Se.Eq recoveryType,
          Se.Is Beam.agencyId $ Se.Eq agencyId
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findTowingsByAgent ::
  (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryType ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  m [VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery]
findTowingsByAgent limit offset recoveryType agentId = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.recoveryType $ Se.Eq recoveryType,
          Se.Is Beam.agentId $ Se.Eq agentId
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findTowingsByCity ::
  (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryType ->
  Kernel.Types.Id.Id DashboardAlert.Domain.Types.Common.MerchantOperatingCity ->
  m [VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery]
findTowingsByCity limit offset recoveryType merchantOperatingCityId = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.recoveryType $ Se.Eq recoveryType,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findTowingsByPlace ::
  (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryType ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  m [VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery]
findTowingsByPlace limit offset recoveryType ticketPlaceId = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.recoveryType $ Se.Eq recoveryType,
          Se.Is Beam.ticketPlaceId $ Se.Eq ticketPlaceId
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findTowingsByPlate ::
  (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryType ->
  Data.Text.Text ->
  m [VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery]
findTowingsByPlate limit offset recoveryType vehicleNumber = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.recoveryType $ Se.Eq recoveryType,
          Se.Is Beam.vehicleNumber $ Se.Eq vehicleNumber
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findByPrimaryKey ::
  (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery ->
  m (Maybe VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (VehicleRecovery.Storage.BeamFlow.BeamFlow m r) => VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> m ()
updateByPrimaryKey (VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.acceptedAt acceptedAt,
      Se.Set Beam.agencyId agencyId,
      Se.Set Beam.agentId agentId,
      Se.Set Beam.assignedAt assignedAt,
      Se.Set Beam.assignedBy assignedBy,
      Se.Set Beam.cancelReason cancelReason,
      Se.Set Beam.cancelledAt cancelledAt,
      Se.Set Beam.cashReceivedAt cashReceivedAt,
      Se.Set Beam.cashReceivedBy cashReceivedBy,
      Se.Set Beam.closedAt closedAt,
      Se.Set Beam.deliveredAt deliveredAt,
      Se.Set Beam.destinationLat destinationLat,
      Se.Set Beam.destinationLon destinationLon,
      Se.Set Beam.destinationName destinationName,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.paidAt paidAt,
      Se.Set Beam.parkingFine parkingFine,
      Se.Set Beam.paymentOrderId paymentOrderId,
      Se.Set Beam.paymentStatus paymentStatus,
      Se.Set Beam.photos (Data.Aeson.toJSON photos),
      Se.Set Beam.pickupLat pickupLat,
      Se.Set Beam.pickupLon pickupLon,
      Se.Set Beam.receiptNumber receiptNumber,
      Se.Set Beam.recoveryType recoveryType,
      Se.Set Beam.releasedToIdNumberEncrypted releasedToIdNumberEncrypted,
      Se.Set Beam.releasedToIdNumberHash releasedToIdNumberHash,
      Se.Set Beam.releasedToIdType releasedToIdType,
      Se.Set Beam.releasedToName releasedToName,
      Se.Set Beam.releasedToPhoneEncrypted releasedToPhoneEncrypted,
      Se.Set Beam.releasedToPhoneHash releasedToPhoneHash,
      Se.Set Beam.releasedToRelation releasedToRelation,
      Se.Set Beam.sourceId sourceId,
      Se.Set Beam.sourceType sourceType,
      Se.Set Beam.status status,
      Se.Set Beam.storageFeePerDay storageFeePerDay,
      Se.Set Beam.ticketPlaceId ticketPlaceId,
      Se.Set Beam.totalFee totalFee,
      Se.Set Beam.towingFee towingFee,
      Se.Set Beam.truckRegistration truckRegistration,
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.vehicleNumber vehicleNumber,
      Se.Set Beam.vehicleType vehicleType,
      Se.Set Beam.waiveReason waiveReason,
      Se.Set Beam.waivedBy waivedBy
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.VehicleRecovery VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery where
  fromTType' (Beam.VehicleRecoveryT {..}) = do
    pure $
      Just
        VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery
          { acceptedAt = acceptedAt,
            agencyId = agencyId,
            agentId = agentId,
            assignedAt = assignedAt,
            assignedBy = assignedBy,
            cancelReason = cancelReason,
            cancelledAt = cancelledAt,
            cashReceivedAt = cashReceivedAt,
            cashReceivedBy = cashReceivedBy,
            closedAt = closedAt,
            createdAt = createdAt,
            deliveredAt = deliveredAt,
            destinationLat = destinationLat,
            destinationLon = destinationLon,
            destinationName = destinationName,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            paidAt = paidAt,
            parkingFine = parkingFine,
            paymentOrderId = paymentOrderId,
            paymentStatus = paymentStatus,
            photos = (\val -> case Data.Aeson.fromJSON val of Data.Aeson.Success x -> x; Data.Aeson.Error _ -> []) photos,
            pickupLat = pickupLat,
            pickupLon = pickupLon,
            receiptNumber = receiptNumber,
            recoveryType = recoveryType,
            releasedToIdNumberEncrypted = releasedToIdNumberEncrypted,
            releasedToIdNumberHash = releasedToIdNumberHash,
            releasedToIdType = releasedToIdType,
            releasedToName = releasedToName,
            releasedToPhoneEncrypted = releasedToPhoneEncrypted,
            releasedToPhoneHash = releasedToPhoneHash,
            releasedToRelation = releasedToRelation,
            sourceId = sourceId,
            sourceType = sourceType,
            status = status,
            storageFeePerDay = storageFeePerDay,
            ticketPlaceId = ticketPlaceId,
            totalFee = totalFee,
            towingFee = towingFee,
            truckRegistration = truckRegistration,
            updatedAt = updatedAt,
            vehicleNumber = vehicleNumber,
            vehicleType = vehicleType,
            waiveReason = waiveReason,
            waivedBy = waivedBy
          }

instance ToTType' Beam.VehicleRecovery VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery where
  toTType' (VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery {..}) = do
    Beam.VehicleRecoveryT
      { Beam.acceptedAt = acceptedAt,
        Beam.agencyId = agencyId,
        Beam.agentId = agentId,
        Beam.assignedAt = assignedAt,
        Beam.assignedBy = assignedBy,
        Beam.cancelReason = cancelReason,
        Beam.cancelledAt = cancelledAt,
        Beam.cashReceivedAt = cashReceivedAt,
        Beam.cashReceivedBy = cashReceivedBy,
        Beam.closedAt = closedAt,
        Beam.createdAt = createdAt,
        Beam.deliveredAt = deliveredAt,
        Beam.destinationLat = destinationLat,
        Beam.destinationLon = destinationLon,
        Beam.destinationName = destinationName,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.paidAt = paidAt,
        Beam.parkingFine = parkingFine,
        Beam.paymentOrderId = paymentOrderId,
        Beam.paymentStatus = paymentStatus,
        Beam.photos = Data.Aeson.toJSON photos,
        Beam.pickupLat = pickupLat,
        Beam.pickupLon = pickupLon,
        Beam.receiptNumber = receiptNumber,
        Beam.recoveryType = recoveryType,
        Beam.releasedToIdNumberEncrypted = releasedToIdNumberEncrypted,
        Beam.releasedToIdNumberHash = releasedToIdNumberHash,
        Beam.releasedToIdType = releasedToIdType,
        Beam.releasedToName = releasedToName,
        Beam.releasedToPhoneEncrypted = releasedToPhoneEncrypted,
        Beam.releasedToPhoneHash = releasedToPhoneHash,
        Beam.releasedToRelation = releasedToRelation,
        Beam.sourceId = sourceId,
        Beam.sourceType = sourceType,
        Beam.status = status,
        Beam.storageFeePerDay = storageFeePerDay,
        Beam.ticketPlaceId = ticketPlaceId,
        Beam.totalFee = totalFee,
        Beam.towingFee = towingFee,
        Beam.truckRegistration = truckRegistration,
        Beam.updatedAt = updatedAt,
        Beam.vehicleNumber = vehicleNumber,
        Beam.vehicleType = vehicleType,
        Beam.waiveReason = waiveReason,
        Beam.waivedBy = waivedBy
      }
