module Storage.Queries.ParkingViolation (findViolations, findApprovedByPlates) where

import qualified DashboardAlert.Domain.Types.DashboardAlert as DDA
import qualified DashboardAlert.Storage.Beam.DashboardAlert as Beam
import DashboardAlert.Storage.BeamFlow (BeamFlow)
import DashboardAlert.Storage.Queries.DashboardAlert ()
import qualified Domain.Types.Alert.AlertEntityType as DAET
import qualified Domain.Types.Alert.AlertRequestStatus as DARS
import qualified Domain.Types.Alert.AlertRequestType as DART
import Kernel.Beam.Functions (findAllWithOptionsKV)
import Kernel.Prelude
import qualified Sequelize as Se

-- | Parking violations of a city, newest first; optionally of one place, status, normalized plate and created-at range.
findViolations ::
  BeamFlow m r =>
  Text ->
  Maybe Text ->
  Maybe DARS.AlertRequestStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  m [DDA.DashboardAlert]
findViolations cityId mbPlaceId mbStatus mbFrom mbTo mbPlate limit offset =
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is Beam.requestType $ Se.Eq (Just DART.VehicleViolationAlert),
          Se.Is Beam.merchantOperatingCityId $ Se.Eq cityId
        ]
          <> [Se.Is Beam.requesteeId $ Se.Eq placeId | Just placeId <- [mbPlaceId]]
          <> [Se.Is Beam.status $ Se.Eq status | Just status <- [mbStatus]]
          <> [Se.Is Beam.createdAt $ Se.GreaterThanOrEq from | Just from <- [mbFrom]]
          <> [Se.Is Beam.createdAt $ Se.LessThanOrEq to | Just to <- [mbTo]]
          <> concat [[Se.Is Beam.entityType $ Se.Eq (Just DAET.VehiclePlateEntity), Se.Is Beam.entityId $ Se.Eq (Just plate)] | Just plate <- [mbPlate]]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

-- | Approved violations of any of these normalized plates in a city, newest first.
findApprovedByPlates :: BeamFlow m r => Text -> [Text] -> Int -> Int -> m [DDA.DashboardAlert]
findApprovedByPlates _ [] _ _ = pure []
findApprovedByPlates cityId plates limit offset =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.requestType $ Se.Eq (Just DART.VehicleViolationAlert),
          Se.Is Beam.merchantOperatingCityId $ Se.Eq cityId,
          Se.Is Beam.status $ Se.Eq DARS.ACCEPTED,
          Se.Is Beam.entityType $ Se.Eq (Just DAET.VehiclePlateEntity),
          Se.Is Beam.entityId $ Se.In (Just <$> plates)
        ]
    ]
    (Se.Desc Beam.createdAt)
    (Just limit)
    (Just offset)
