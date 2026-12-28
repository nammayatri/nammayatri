module Storage.Queries.PartnerOrgConfigExtra where

import Domain.Types.PartnerOrgConfig
import Domain.Types.PartnerOrganization
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.PartnerOrgConfig as Beam
import Storage.Queries.OrphanInstances.PartnerOrgConfig ()

-- Extra code goes here --

findByPartnerOrgIdAndConfigType :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id PartnerOrganization -> ConfigType -> m (Maybe PartnerOrgConfig)
findByPartnerOrgIdAndConfigType (Id partnerOrgId) configType = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.partnerOrgId $ Se.Eq partnerOrgId,
          Se.Is Beam.configType $ Se.Eq configType
        ]
    ]

-- | Writes the row for this partner and configuration type: updates it when it exists,
-- creates it otherwise. The primary key is (config_type, partner_org_id).
upsert :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id PartnerOrganization -> PartnerOrganizationConfig -> m ()
upsert partnerOrgId config = do
  now <- getCurrentTime
  let configType = getConfigType config
  findByPartnerOrgIdAndConfigType partnerOrgId configType >>= \case
    Just _ ->
      updateWithKV
        [ Se.Set Beam.configJSON (getConfigJSON config),
          Se.Set Beam.updatedAt now
        ]
        [ Se.And
            [ Se.Is Beam.partnerOrgId $ Se.Eq partnerOrgId.getId,
              Se.Is Beam.configType $ Se.Eq configType
            ]
        ]
    Nothing ->
      createWithKV
        PartnerOrgConfig
          { partnerOrgId,
            config,
            createdAt = now,
            updatedAt = now
          }
