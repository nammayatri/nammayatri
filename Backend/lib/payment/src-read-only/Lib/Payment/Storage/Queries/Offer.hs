{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Payment.Storage.Queries.Offer where

import qualified Data.Aeson
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Lib.Payment.Domain.Types.Offer
import qualified Lib.Payment.Storage.Beam.BeamFlow
import qualified Lib.Payment.Storage.Beam.Offer as Beam
import qualified Sequelize as Se

create :: (Lib.Payment.Storage.Beam.BeamFlow.BeamFlow m r) => (Lib.Payment.Domain.Types.Offer.Offer -> m ())
create = createWithKV

createMany :: (Lib.Payment.Storage.Beam.BeamFlow.BeamFlow m r) => ([Lib.Payment.Domain.Types.Offer.Offer] -> m ())
createMany = traverse_ create

findAllActiveByMerchant :: (Lib.Payment.Storage.Beam.BeamFlow.BeamFlow m r) => (Kernel.Prelude.Text -> Kernel.Prelude.Text -> Kernel.Prelude.Bool -> m [Lib.Payment.Domain.Types.Offer.Offer])
findAllActiveByMerchant merchantId merchantOperatingCityId isActive = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOperatingCityId,
          Se.Is Beam.isActive $ Se.Eq isActive
        ]
    ]

findById :: (Lib.Payment.Storage.Beam.BeamFlow.BeamFlow m r) => (Kernel.Types.Id.Id Lib.Payment.Domain.Types.Offer.Offer -> m (Maybe Lib.Payment.Domain.Types.Offer.Offer))
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByOfferCodeAndCity :: (Lib.Payment.Storage.Beam.BeamFlow.BeamFlow m r) => (Kernel.Prelude.Text -> Kernel.Prelude.Text -> m (Maybe Lib.Payment.Domain.Types.Offer.Offer))
findByOfferCodeAndCity offerCode merchantOperatingCityId = do findOneWithKV [Se.And [Se.Is Beam.offerCode $ Se.Eq offerCode, Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOperatingCityId]]

findByPrimaryKey :: (Lib.Payment.Storage.Beam.BeamFlow.BeamFlow m r) => (Kernel.Types.Id.Id Lib.Payment.Domain.Types.Offer.Offer -> m (Maybe Lib.Payment.Domain.Types.Offer.Offer))
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (Lib.Payment.Storage.Beam.BeamFlow.BeamFlow m r) => (Lib.Payment.Domain.Types.Offer.Offer -> m ())
updateByPrimaryKey (Lib.Payment.Domain.Types.Offer.Offer {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.autoApply autoApply,
      Se.Set Beam.budgetAmount budgetAmount,
      Se.Set Beam.currency currency,
      Se.Set Beam.description description,
      Se.Set Beam.discountType discountType,
      Se.Set Beam.discountValue discountValue,
      Se.Set Beam.driverMessages driverMessages,
      Se.Set Beam.driverRedemptionMethod driverRedemptionMethod,
      Se.Set Beam.fixedPriceIncludedCharges fixedPriceIncludedCharges,
      Se.Set Beam.frequencyType frequencyType,
      Se.Set Beam.isActive isActive,
      Se.Set Beam.isHidden isHidden,
      Se.Set Beam.maxApplyCount maxApplyCount,
      Se.Set Beam.maxDiscount maxDiscount,
      Se.Set Beam.merchantId merchantId,
      Se.Set Beam.merchantOperatingCityId merchantOperatingCityId,
      Se.Set Beam.minAppVersions (Data.Aeson.toJSON <$> minAppVersions),
      Se.Set Beam.minimumAmount minimumAmount,
      Se.Set Beam.offerCode offerCode,
      Se.Set Beam.offerEligibilityJsonLogic offerEligibilityJsonLogic,
      Se.Set Beam.offerType offerType,
      Se.Set Beam.showMilestoneCard showMilestoneCard,
      Se.Set Beam.sponsoredBy sponsoredBy,
      Se.Set Beam.title title,
      Se.Set Beam.tnc tnc,
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.validFrom validFrom,
      Se.Set Beam.validTill validTill
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.Offer Lib.Payment.Domain.Types.Offer.Offer where
  fromTType' (Beam.OfferT {..}) = do
    pure $
      Just
        Lib.Payment.Domain.Types.Offer.Offer
          { autoApply = autoApply,
            budgetAmount = budgetAmount,
            createdAt = createdAt,
            currency = currency,
            description = description,
            discountType = discountType,
            discountValue = discountValue,
            driverMessages = driverMessages,
            driverRedemptionMethod = driverRedemptionMethod,
            fixedPriceIncludedCharges = fixedPriceIncludedCharges,
            frequencyType = frequencyType,
            id = Kernel.Types.Id.Id id,
            isActive = isActive,
            isHidden = isHidden,
            maxApplyCount = maxApplyCount,
            maxDiscount = maxDiscount,
            merchantId = merchantId,
            merchantOperatingCityId = merchantOperatingCityId,
            minAppVersions = minAppVersions >>= Kernel.Utils.JSON.valueToMaybe,
            minimumAmount = minimumAmount,
            offerCode = offerCode,
            offerEligibilityJsonLogic = offerEligibilityJsonLogic,
            offerType = offerType,
            showMilestoneCard = showMilestoneCard,
            sponsoredBy = sponsoredBy,
            title = title,
            tnc = tnc,
            updatedAt = updatedAt,
            validFrom = validFrom,
            validTill = validTill
          }

instance ToTType' Beam.Offer Lib.Payment.Domain.Types.Offer.Offer where
  toTType' (Lib.Payment.Domain.Types.Offer.Offer {..}) = do
    Beam.OfferT
      { Beam.autoApply = autoApply,
        Beam.budgetAmount = budgetAmount,
        Beam.createdAt = createdAt,
        Beam.currency = currency,
        Beam.description = description,
        Beam.discountType = discountType,
        Beam.discountValue = discountValue,
        Beam.driverMessages = driverMessages,
        Beam.driverRedemptionMethod = driverRedemptionMethod,
        Beam.fixedPriceIncludedCharges = fixedPriceIncludedCharges,
        Beam.frequencyType = frequencyType,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.isActive = isActive,
        Beam.isHidden = isHidden,
        Beam.maxApplyCount = maxApplyCount,
        Beam.maxDiscount = maxDiscount,
        Beam.merchantId = merchantId,
        Beam.merchantOperatingCityId = merchantOperatingCityId,
        Beam.minAppVersions = Data.Aeson.toJSON <$> minAppVersions,
        Beam.minimumAmount = minimumAmount,
        Beam.offerCode = offerCode,
        Beam.offerEligibilityJsonLogic = offerEligibilityJsonLogic,
        Beam.offerType = offerType,
        Beam.showMilestoneCard = showMilestoneCard,
        Beam.sponsoredBy = sponsoredBy,
        Beam.title = title,
        Beam.tnc = tnc,
        Beam.updatedAt = updatedAt,
        Beam.validFrom = validFrom,
        Beam.validTill = validTill
      }
