{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.FRFSFleetBadge where

import qualified Data.Text
import qualified Domain.Types.FRFSFleetBadge
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.FRFSFleetBadge as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Domain.Types.FRFSFleetBadge.FRFSFleetBadge -> m ())
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => ([Domain.Types.FRFSFleetBadge.FRFSFleetBadge] -> m ())
createMany = traverse_ create

findByGtfsIdAndFleetNumberAndBadgeKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Data.Text.Text -> Data.Text.Text -> Data.Text.Text -> m (Maybe Domain.Types.FRFSFleetBadge.FRFSFleetBadge))
findByGtfsIdAndFleetNumberAndBadgeKey gtfsId fleetNumber badgeKey = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.gtfsId $ Se.Eq gtfsId,
          Se.Is Beam.fleetNumber $ Se.Eq fleetNumber,
          Se.Is Beam.badgeKey $ Se.Eq badgeKey
        ]
    ]

updateBadgeCount :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Prelude.Int -> Kernel.Types.Id.Id Domain.Types.FRFSFleetBadge.FRFSFleetBadge -> m ())
updateBadgeCount badgeCount id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.badgeCount badgeCount, Se.Set Beam.updatedAt _now] [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Types.Id.Id Domain.Types.FRFSFleetBadge.FRFSFleetBadge -> m (Maybe Domain.Types.FRFSFleetBadge.FRFSFleetBadge))
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Domain.Types.FRFSFleetBadge.FRFSFleetBadge -> m ())
updateByPrimaryKey (Domain.Types.FRFSFleetBadge.FRFSFleetBadge {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.badgeCount badgeCount,
      Se.Set Beam.badgeKey badgeKey,
      Se.Set Beam.fleetNumber fleetNumber,
      Se.Set Beam.gtfsId gtfsId,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId <$> merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId <$> merchantOperatingCityId),
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.FRFSFleetBadge Domain.Types.FRFSFleetBadge.FRFSFleetBadge where
  fromTType' (Beam.FRFSFleetBadgeT {..}) = do
    pure $
      Just
        Domain.Types.FRFSFleetBadge.FRFSFleetBadge
          { badgeCount = badgeCount,
            badgeKey = badgeKey,
            createdAt = createdAt,
            fleetNumber = fleetNumber,
            gtfsId = gtfsId,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id <$> merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id <$> merchantOperatingCityId,
            updatedAt = updatedAt
          }

instance ToTType' Beam.FRFSFleetBadge Domain.Types.FRFSFleetBadge.FRFSFleetBadge where
  toTType' (Domain.Types.FRFSFleetBadge.FRFSFleetBadge {..}) = do
    Beam.FRFSFleetBadgeT
      { Beam.badgeCount = badgeCount,
        Beam.badgeKey = badgeKey,
        Beam.createdAt = createdAt,
        Beam.fleetNumber = fleetNumber,
        Beam.gtfsId = gtfsId,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId <$> merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId <$> merchantOperatingCityId,
        Beam.updatedAt = updatedAt
      }
