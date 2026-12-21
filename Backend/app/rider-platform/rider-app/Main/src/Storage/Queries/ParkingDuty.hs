module Storage.Queries.ParkingDuty (findDutiesOfPlace) where

import qualified DashboardAlert.Domain.Types.DashboardAlert as DDA
import qualified DashboardAlert.Storage.Beam.DashboardAlert as Beam
import DashboardAlert.Storage.BeamFlow (BeamFlow)
import DashboardAlert.Storage.Queries.DashboardAlert ()
import qualified Domain.Types.Alert.AlertEntityType as DAET
import qualified Domain.Types.Alert.AlertRequestType as DART
import Kernel.Beam.Functions (findAllWithOptionsKV)
import Kernel.Prelude
import qualified Sequelize as Se

-- | Duties of a place created in [createdFrom, createdTo), optionally of one marshal. The shift times live in requestData, so the
-- caller narrows by shift; the created-at window keeps the scan bounded.
findDutiesOfPlace :: BeamFlow m r => Text -> Maybe Text -> UTCTime -> UTCTime -> m [DDA.DashboardAlert]
findDutiesOfPlace placeId mbMarshalId createdFrom createdTo =
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is Beam.requestType $ Se.Eq (Just DART.ParkingDutyAlert),
          Se.Is Beam.requesteeId $ Se.Eq placeId,
          Se.Is Beam.createdAt $ Se.GreaterThanOrEq createdFrom,
          Se.Is Beam.createdAt $ Se.LessThan createdTo
        ]
          <> concat [[Se.Is Beam.entityType $ Se.Eq (Just DAET.ParkingMarshalEntity), Se.Is Beam.entityId $ Se.Eq (Just marshalId)] | Just marshalId <- [mbMarshalId]]
    ]
    (Se.Asc Beam.createdAt)
    Nothing
    Nothing
