module Storage.Queries.PartnerOrganizationExtra where

import qualified Domain.Types.Merchant as DM
import Domain.Types.PartnerOrganization
import Kernel.Beam.Functions
import Kernel.External.Encryption (DbHash)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.PartnerOrganization as Beam
import Storage.Queries.OrphanInstances.PartnerOrganization ()

-- Extra code goes here --

findByApiKeyHash :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DbHash -> m (Maybe PartnerOrganization)
findByApiKeyHash apiKeyHash = findOneWithKV [Se.Is Beam.apiKeyHash $ Se.Eq apiKeyHash]

findByOrgId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id PartnerOrganization -> m (Maybe PartnerOrganization)
findByOrgId orgId = findOneWithKV [Se.Is Beam.orgId $ Se.Eq orgId.getId]

-- | The table has one row per partner, so this list is short.
findAllByMerchantId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> m [PartnerOrganization]
findAllByMerchantId merchantId = findAllWithKV [Se.Is Beam.merchantId $ Se.Eq merchantId.getId]
