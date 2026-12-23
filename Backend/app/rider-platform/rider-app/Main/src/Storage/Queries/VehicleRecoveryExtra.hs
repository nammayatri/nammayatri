module Storage.Queries.VehicleRecoveryExtra (findBySource, findBySources, findByPaymentOrderId, findRecoveries, findUnpaidByVehicleNumbers) where

import Kernel.Beam.Functions (findAllWithKV, findAllWithOptionsKV, findOneWithKV)
import Kernel.Prelude
import qualified Sequelize as Se
import qualified VehicleRecovery.Domain.Types.VehicleRecovery as DVR
import qualified VehicleRecovery.Storage.Beam.VehicleRecovery as Beam
import VehicleRecovery.Storage.BeamFlow (BeamFlow)
import VehicleRecovery.Storage.Queries.VehicleRecovery ()

-- | The recovery made for one source, for example the approved violation it came from.
findBySource ::
  BeamFlow m r =>
  DVR.RecoverySourceType ->
  Text ->
  m (Maybe DVR.VehicleRecovery)
findBySource sourceType sourceId =
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.sourceType $ Se.Eq sourceType,
          Se.Is Beam.sourceId $ Se.Eq sourceId
        ]
    ]

-- | The recoveries made for any of these sources of one type, for example the towings of a page of violations.
findBySources ::
  BeamFlow m r =>
  DVR.RecoverySourceType ->
  [Text] ->
  m [DVR.VehicleRecovery]
findBySources sourceType sourceIds =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.sourceType $ Se.Eq sourceType,
          Se.Is Beam.sourceId $ Se.In sourceIds
        ]
    ]

-- | The recovery that an online payment order was made for.
findByPaymentOrderId ::
  BeamFlow m r =>
  Text ->
  m (Maybe DVR.VehicleRecovery)
findByPaymentOrderId orderId = findOneWithKV [Se.Is Beam.paymentOrderId $ Se.Eq (Just orderId)]

-- | Recoveries of one type (towing or clamping) of one city, newest first: of one parking place, or of every place when none is given;
-- optionally of one status, normalized plate, assigned agent and agency.
findRecoveries ::
  BeamFlow m r =>
  DVR.RecoveryType ->
  Text ->
  Maybe Text ->
  Maybe DVR.RecoveryStatus ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  m [DVR.VehicleRecovery]
findRecoveries recoveryType merchantOperatingCityId mbPlaceId mbStatus mbPlate mbAgentId mbAgencyId =
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is Beam.recoveryType $ Se.Eq recoveryType,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOperatingCityId
        ]
          <> [Se.Is Beam.ticketPlaceId $ Se.Eq (Just placeId) | Just placeId <- [mbPlaceId]]
          <> [Se.Is Beam.status $ Se.Eq status | Just status <- [mbStatus]]
          <> [Se.Is Beam.vehicleNumber $ Se.Eq plate | Just plate <- [mbPlate]]
          <> [Se.Is Beam.agentId $ Se.Eq (Just agentId) | Just agentId <- [mbAgentId]]
          <> [Se.Is Beam.agencyId $ Se.Eq (Just agencyId) | Just agencyId <- [mbAgencyId]]
    ]
    (Se.Desc Beam.createdAt)

-- | Unsettled towings and clampings of these plates that are still open, newest first.
findUnpaidByVehicleNumbers :: BeamFlow m r => [Text] -> m [DVR.VehicleRecovery]
findUnpaidByVehicleNumbers [] = pure []
findUnpaidByVehicleNumbers plates =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.vehicleNumber $ Se.In plates,
          Se.Is Beam.paymentStatus $ Se.Eq DVR.Unpaid,
          Se.Is Beam.status $ Se.In [DVR.Requested, DVR.Accepted, DVR.Assigned, DVR.EnRoute, DVR.OnSite, DVR.InTransit, DVR.Delivered, DVR.Clamped]
        ]
    ]
    (Se.Desc Beam.createdAt)
    (Just 50)
    Nothing
