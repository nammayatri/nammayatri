{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.DisplayTag where

import qualified Data.Aeson
import qualified Domain.Types.DisplayTag
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Storage.Beam.DisplayTag as Beam

instance FromTType' Beam.DisplayTag Domain.Types.DisplayTag.DisplayTag where
  fromTType' (Beam.DisplayTagT {..}) = do
    pure $
      Just
        Domain.Types.DisplayTag.DisplayTag
          { entityType = entityType,
            id = Kernel.Types.Id.Id id,
            label = label,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            style = (style >>= Kernel.Utils.JSON.valueToMaybe),
            tag = tag,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.DisplayTag Domain.Types.DisplayTag.DisplayTag where
  toTType' (Domain.Types.DisplayTag.DisplayTag {..}) = do
    Beam.DisplayTagT
      { Beam.entityType = entityType,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.label = label,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.style = (Data.Aeson.toJSON <$> style),
        Beam.tag = tag,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
