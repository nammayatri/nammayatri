{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.PartnerOfferEnrollment where

import qualified Domain.Types.PartnerOfferEnrollment
import qualified Domain.Types.PartnerOrganization
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.PartnerOfferEnrollment as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.PartnerOfferEnrollment.PartnerOfferEnrollment -> m ()
create = createWithKV

findByPartnerOrgIdAndRequestIdAndMobileNumberHash ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.PartnerOrganization.PartnerOrganization ->
  (Kernel.Prelude.Text -> (Kernel.External.Encryption.DbHash -> m (Maybe Domain.Types.PartnerOfferEnrollment.PartnerOfferEnrollment)))
findByPartnerOrgIdAndRequestIdAndMobileNumberHash partnerOrgId requestId mobileNumberHash = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.partnerOrgId $ Se.Eq (Kernel.Types.Id.getId partnerOrgId),
          Se.Is Beam.requestId $ Se.Eq requestId,
          Se.Is Beam.mobileNumberHash $ Se.Eq mobileNumberHash
        ]
    ]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.PartnerOfferEnrollment.PartnerOfferEnrollment ->
  m (Maybe Domain.Types.PartnerOfferEnrollment.PartnerOfferEnrollment)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.PartnerOfferEnrollment Domain.Types.PartnerOfferEnrollment.PartnerOfferEnrollment where
  fromTType' (Beam.PartnerOfferEnrollmentT {..}) = do
    pure $
      Just
        Domain.Types.PartnerOfferEnrollment.PartnerOfferEnrollment
          { createdAt = createdAt,
            externalRef = externalRef,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            mobileNumberHash = mobileNumberHash,
            offerCode = offerCode,
            outcome = outcome,
            partnerOrgId = Kernel.Types.Id.Id partnerOrgId,
            personId = Kernel.Types.Id.Id personId,
            requestId = requestId,
            tag = tag,
            tagExpiresAt = tagExpiresAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.PartnerOfferEnrollment Domain.Types.PartnerOfferEnrollment.PartnerOfferEnrollment where
  toTType' (Domain.Types.PartnerOfferEnrollment.PartnerOfferEnrollment {..}) = do
    Beam.PartnerOfferEnrollmentT
      { Beam.createdAt = createdAt,
        Beam.externalRef = externalRef,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.mobileNumberHash = mobileNumberHash,
        Beam.offerCode = offerCode,
        Beam.outcome = outcome,
        Beam.partnerOrgId = Kernel.Types.Id.getId partnerOrgId,
        Beam.personId = Kernel.Types.Id.getId personId,
        Beam.requestId = requestId,
        Beam.tag = tag,
        Beam.tagExpiresAt = tagExpiresAt,
        Beam.updatedAt = updatedAt
      }
