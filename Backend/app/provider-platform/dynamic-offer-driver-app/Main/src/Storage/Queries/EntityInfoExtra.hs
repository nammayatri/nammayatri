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
