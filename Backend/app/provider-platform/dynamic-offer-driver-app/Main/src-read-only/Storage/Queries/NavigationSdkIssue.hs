{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.NavigationSdkIssue where

import qualified Domain.Types.NavigationSdkIssue
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.NavigationSdkIssue as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.NavigationSdkIssue.NavigationSdkIssue -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.NavigationSdkIssue.NavigationSdkIssue] -> m ()
createMany = traverse_ create

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.NavigationSdkIssue.NavigationSdkIssue -> m (Maybe Domain.Types.NavigationSdkIssue.NavigationSdkIssue)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.NavigationSdkIssue.NavigationSdkIssue -> m ()
updateByPrimaryKey (Domain.Types.NavigationSdkIssue.NavigationSdkIssue {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.description description,
      Se.Set Beam.driverId (Kernel.Types.Id.getId driverId),
      Se.Set Beam.issueType issueType,
      Se.Set Beam.lat lat,
      Se.Set Beam.lon lon,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.rideId (Kernel.Types.Id.getId <$> rideId),
      Se.Set Beam.roadName roadName,
      Se.Set Beam.routeGeometry routeGeometry,
      Se.Set Beam.segments segments,
      Se.Set Beam.status status,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.NavigationSdkIssue Domain.Types.NavigationSdkIssue.NavigationSdkIssue where
  fromTType' (Beam.NavigationSdkIssueT {..}) = do
    pure $
      Just
        Domain.Types.NavigationSdkIssue.NavigationSdkIssue
          { createdAt = createdAt,
            description = description,
            driverId = Kernel.Types.Id.Id driverId,
            id = Kernel.Types.Id.Id id,
            issueType = issueType,
            lat = lat,
            lon = lon,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            rideId = Kernel.Types.Id.Id <$> rideId,
            roadName = roadName,
            routeGeometry = routeGeometry,
            segments = segments,
            status = status,
            updatedAt = updatedAt
          }

instance ToTType' Beam.NavigationSdkIssue Domain.Types.NavigationSdkIssue.NavigationSdkIssue where
  toTType' (Domain.Types.NavigationSdkIssue.NavigationSdkIssue {..}) = do
    Beam.NavigationSdkIssueT
      { Beam.createdAt = createdAt,
        Beam.description = description,
        Beam.driverId = Kernel.Types.Id.getId driverId,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.issueType = issueType,
        Beam.lat = lat,
        Beam.lon = lon,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.rideId = Kernel.Types.Id.getId <$> rideId,
        Beam.roadName = roadName,
        Beam.routeGeometry = routeGeometry,
        Beam.segments = segments,
        Beam.status = status,
        Beam.updatedAt = updatedAt
      }
