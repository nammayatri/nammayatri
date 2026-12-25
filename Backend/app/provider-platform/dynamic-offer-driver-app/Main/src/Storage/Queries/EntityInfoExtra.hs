module Storage.Queries.EntityInfoExtra where

import qualified Domain.Types.DocumentReminderHistory as DRH
import qualified Domain.Types.EntityInfo as DEI
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.EntityInfo as Beam
import Storage.Queries.EntityInfo ()

-- Extra code goes here --
findAllByEntityIdTypeAndOpCity ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (Text -> DRH.EntityType -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> m [DEI.EntityInfo])
findAllByEntityIdTypeAndOpCity entityId entityType merchantId merchantOpCityId = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.entityId $ Se.Eq entityId,
          Se.Is Beam.entityType $ Se.Eq entityType,
          Se.Is Beam.merchantId $ Se.Eq (getId merchantId),
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just $ getId merchantOpCityId)
        ]
    ]

-- Delete a single answer row. Used to drop stale questions only after the
-- replacement answers have been written, so a failed update cannot lose the
-- previously stored rows (or their mediaFileId references).
deleteByEntityIdTypeAndQuestionId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (Text -> DRH.EntityType -> Id DM.Merchant -> Text -> m ())
deleteByEntityIdTypeAndQuestionId entityId entityType merchantId questionId = do
  deleteWithKV
    [ Se.And
        [ Se.Is Beam.entityId $ Se.Eq entityId,
          Se.Is Beam.entityType $ Se.Eq entityType,
          Se.Is Beam.merchantId $ Se.Eq (getId merchantId),
          Se.Is Beam.questionId $ Se.Eq questionId
        ]
    ]

-- All rows for an entity, across merchants. The entity_info primary key is
-- (entityId, entityType, questionId), so a row stored by another merchant
-- occupies that question key: writers use this only to detect such a
-- conflict before writing (a create would otherwise fail on the key midway
-- through a replacement), never to return another merchant's answers.
findAllByEntityIdAndTypeAllMerchants ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (Text -> DRH.EntityType -> m [DEI.EntityInfo])
findAllByEntityIdAndTypeAllMerchants entityId entityType = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.entityId $ Se.Eq entityId,
          Se.Is Beam.entityType $ Se.Eq entityType
        ]
    ]
