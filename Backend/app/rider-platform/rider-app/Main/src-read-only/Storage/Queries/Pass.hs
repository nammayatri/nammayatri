{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.Pass (module Storage.Queries.Pass, module ReExport) where

import qualified Data.Aeson
import qualified Domain.Types.Pass
import qualified Domain.Types.PassOrganization
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.Pass as Beam
import Storage.Queries.PassExtra as ReExport

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.Pass.Pass -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.Pass.Pass] -> m ()
createMany = traverse_ create

findAllByPassOrganizationId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization) -> m [Domain.Types.Pass.Pass]
findAllByPassOrganizationId passOrganizationId = do findAllWithKV [Se.Is Beam.passOrganizationId $ Se.Eq (Kernel.Types.Id.getId <$> passOrganizationId)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Pass.Pass -> m (Maybe Domain.Types.Pass.Pass)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.Pass.Pass -> m ()
updateByPrimaryKey (Domain.Types.Pass.Pass {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.amount amount,
      Se.Set Beam.applicableVehicleServiceTiers applicableVehicleServiceTiers,
      Se.Set Beam.autoApply autoApply,
      Se.Set Beam.benefit benefit,
      Se.Set Beam.benefitDescription benefitDescription,
      Se.Set Beam.code code,
      Se.Set Beam.dayCountRecommendations dayCountRecommendations,
      Se.Set Beam.description description,
      Se.Set Beam.documentsRequired documentsRequired,
      Se.Set Beam.dynamicDayCount dynamicDayCount,
      Se.Set Beam.enable enable,
      Se.Set Beam.formVerificationConfig formVerificationConfig,
      Se.Set Beam.frfsCancelLimit frfsCancelLimit,
      Se.Set Beam.frfsPriceOverrideApplicable frfsPriceOverrideApplicable,
      Se.Set Beam.maxFare maxFare,
      Se.Set Beam.maxValidDays maxValidDays,
      Se.Set Beam.maxValidTrips maxValidTrips,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.minDaysToSuggestRenewal minDaysToSuggestRenewal,
      Se.Set Beam.minFare minFare,
      Se.Set Beam.minTripsAllowingOverlap minTripsAllowingOverlap,
      Se.Set Beam.name name,
      Se.Set Beam.order order,
      Se.Set Beam.overrideBenefitConfigJson (Data.Aeson.toJSON <$> overrideBenefitConfigJson),
      Se.Set Beam.maxSwitchCount (Domain.Types.Pass.maxSwitchCount <$> passConfig),
      Se.Set Beam.passOrganizationId (Kernel.Types.Id.getId <$> passOrganizationId),
      Se.Set Beam.passTypeId (Kernel.Types.Id.getId passTypeId),
      Se.Set Beam.pricingTiers pricingTiers,
      Se.Set Beam.purchaseEligibilityJsonLogic purchaseEligibilityJsonLogic,
      Se.Set Beam.redeemEligibilityJsonLogic redeemEligibilityJsonLogic,
      Se.Set Beam.rules (Data.Aeson.toJSON <$> rules),
      Se.Set Beam.tags tags,
      Se.Set Beam.termsUrl termsUrl,
      Se.Set Beam.timeOverlappingFrfsBookingsLimit timeOverlappingFrfsBookingsLimit,
      Se.Set Beam.vehicleType (Kernel.Prelude.Just vehicleType),
      Se.Set Beam.verificationValidity (Kernel.Prelude.Just verificationValidity),
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]
