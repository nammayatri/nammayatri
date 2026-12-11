module Storage.Queries.RegistrationTokenExtra where

import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PartnerOrganization as DPOrg
import Domain.Types.Person
import Domain.Types.RegistrationToken
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified Storage.Beam.RegistrationToken as BeamRT
import Storage.Queries.OrphanInstances.RegistrationToken ()

-- Extra code goes here --

-- | Marks a token issued by the partner account link flow ('info' already carries such
-- markers, e.g. "businessEmailVerification"). FRFS partner tokens share medium and
-- createdViaPartnerOrgId with these, so only this marker tells them apart.
partnerAccountLinkTokenInfo :: Text
partnerAccountLinkTokenInfo = "partnerAccountLink"

-- | Ends the rider's other sessions when they log in to the app again, as before, with one
-- exception: a token the rider granted through the partner account link survives, so
-- logging in on a new phone does not silently disconnect a linked partner. FRFS partner
-- tokens still end here, unchanged. Logout ('deleteByPersonId') still ends everything.
deleteByPersonIdExceptNew :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Id RegistrationToken -> m ()
deleteByPersonIdExceptNew (Id personId) (Id newRT) =
  deleteWithKV
    [ Se.And
        [ Se.Is BeamRT.entityId (Se.Eq personId),
          Se.Is BeamRT.id (Se.Not $ Se.Eq newRT),
          -- Spelled out with Or: in SQL, NULL <> 'x' is not true, so a plain Not-Eq would
          -- keep every token whose info is NULL, which is nearly all of them.
          Se.Or
            [ Se.Is BeamRT.info (Se.Eq Nothing),
              Se.Is BeamRT.info (Se.Not $ Se.Eq (Just partnerAccountLinkTokenInfo))
            ]
        ]
    ]

-- | A partner holds one token per rider: a fresh link replaces the previous one.
deleteByPersonIdAndPartnerOrgIdExceptNew :: (MonadFlow m, EsqDBFlow m r) => Id Person -> Id DPOrg.PartnerOrganization -> Id RegistrationToken -> m ()
deleteByPersonIdAndPartnerOrgIdExceptNew (Id personId) (Id orgId) (Id newRT) =
  deleteWithKV
    [ Se.And
        [ Se.Is BeamRT.entityId (Se.Eq personId),
          Se.Is BeamRT.id (Se.Not $ Se.Eq newRT),
          Se.Is BeamRT.createdViaPartnerOrgId (Se.Eq (Just orgId))
        ]
    ]

findAllByPersonIdAndPartnerOrgId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> Id DPOrg.PartnerOrganization -> m [RegistrationToken]
findAllByPersonIdAndPartnerOrgId (Id personId) (Id orgId) =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamRT.entityId (Se.Eq personId),
          Se.Is BeamRT.createdViaPartnerOrgId (Se.Eq (Just orgId))
        ]
    ]

findByToken :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => RegToken -> m (Maybe RegistrationToken)
findByToken token = findOneWithKV [Se.Is BeamRT.token $ Se.Eq token]

deleteByPersonId :: (MonadFlow m, EsqDBFlow m r) => Id Person -> m ()
deleteByPersonId (Id personId) = deleteWithKV [Se.And [Se.Is BeamRT.entityId (Se.Eq personId)]]

findAllByPersonId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m [RegistrationToken]
findAllByPersonId personId = findAllWithKV [Se.Is BeamRT.entityId $ Se.Eq $ getId personId]

setDirectAuth :: (MonadFlow m, EsqDBFlow m r) => Id RegistrationToken -> Medium -> m ()
setDirectAuth (Id rtId) authMedium = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamRT.verified True,
      Se.Set BeamRT.authMedium authMedium,
      Se.Set BeamRT.authType DIRECT,
      Se.Set BeamRT.updatedAt now
    ]
    [Se.Is BeamRT.id (Se.Eq rtId)]

deleteByTokenCreatedViaPartnerOrgId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => RegToken -> Id DPOrg.PartnerOrganization -> m ()
deleteByTokenCreatedViaPartnerOrgId token (Id orgId) =
  deleteWithKV
    [ Se.And
        [ Se.Is BeamRT.token $ Se.Eq token,
          Se.Is BeamRT.createdViaPartnerOrgId $ Se.Eq (Just orgId)
        ]
    ]

updateOtpByIdForPartnerOrgId :: (MonadFlow m, EsqDBFlow m r) => Id RegistrationToken -> Id DPOrg.PartnerOrganization -> Text -> Int -> m ()
updateOtpByIdForPartnerOrgId (Id rtId) (Id orgId) authValueHash authExpiry = do
  now <- getCurrentTime
  updateOneWithKV
    [ Se.Set BeamRT.authValueHash authValueHash,
      Se.Set BeamRT.updatedAt now,
      Se.Set BeamRT.verified False,
      Se.Set BeamRT.authExpiry authExpiry
    ]
    [ Se.And
        [ Se.Is BeamRT.id (Se.Eq rtId),
          Se.Is BeamRT.createdViaPartnerOrgId $ Se.Eq (Just orgId)
        ]
    ]

updateMerchantOperatingCityIdByIds :: (MonadFlow m, EsqDBFlow m r) => [Id RegistrationToken] -> Id DMOC.MerchantOperatingCity -> m ()
updateMerchantOperatingCityIdByIds rtIds (Id merchantOperatingCityId) = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamRT.merchantOperatingCityId (Just merchantOperatingCityId),
      Se.Set BeamRT.updatedAt now
    ]
    [Se.Is BeamRT.id (Se.In $ getId <$> rtIds)]

updateOtpAndToken :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id RegistrationToken -> Text -> RegToken -> Int -> UTCTime -> m ()
updateOtpAndToken (Id rtId) newOtp newToken newAttempts now = do
  updateOneWithKV
    [ Se.Set BeamRT.authValueHash newOtp,
      Se.Set BeamRT.token newToken,
      Se.Set BeamRT.attempts newAttempts,
      Se.Set BeamRT.updatedAt now
    ]
    [Se.Is BeamRT.id (Se.Eq rtId)]
