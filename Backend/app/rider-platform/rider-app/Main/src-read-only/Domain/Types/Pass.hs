{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.Pass where

import qualified BecknV2.FRFS.Enums
import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.PassOrganization
import qualified Domain.Types.PassOverrideConfig
import qualified Domain.Types.PassType
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data Pass = Pass
  { amount :: Kernel.Types.Common.HighPrecMoney,
    applicableVehicleServiceTiers :: [BecknV2.FRFS.Enums.ServiceTierType],
    autoApply :: Kernel.Prelude.Bool,
    benefit :: Kernel.Prelude.Maybe Domain.Types.Pass.Benefit,
    benefitDescription :: Kernel.Prelude.Text,
    code :: Kernel.Prelude.Text,
    dayCountRecommendations :: Kernel.Prelude.Maybe [Kernel.Prelude.Int],
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentsRequired :: [Domain.Types.Pass.PassDocumentType],
    dynamicDayCount :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enable :: Kernel.Prelude.Bool,
    formVerificationConfig :: Kernel.Prelude.Maybe Data.Aeson.Value,
    frfsCancelLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    frfsPriceOverrideApplicable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    id :: Kernel.Types.Id.Id Domain.Types.Pass.Pass,
    maxFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    maxValidDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxValidTrips :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    minDaysToSuggestRenewal :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    minTripsAllowingOverlap :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    order :: Kernel.Prelude.Int,
    overrideBenefitConfigJson :: Kernel.Prelude.Maybe Domain.Types.PassOverrideConfig.OverrideBenefitConfig,
    passConfig :: Kernel.Prelude.Maybe Domain.Types.Pass.PassConfig,
    passOrganizationId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization),
    passTypeId :: Kernel.Types.Id.Id Domain.Types.PassType.PassType,
    pricingTiers :: Kernel.Prelude.Maybe Data.Aeson.Value,
    purchaseEligibilityJsonLogic :: [Data.Aeson.Value],
    redeemEligibilityJsonLogic :: [Data.Aeson.Value],
    rules :: Kernel.Prelude.Maybe [Domain.Types.Pass.PassRule],
    tags :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    termsUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    timeOverlappingFrfsBookingsLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleType :: BecknV2.FRFS.Enums.VehicleCategory,
    verificationValidity :: Kernel.Types.Common.Seconds,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data Benefit
  = FullSaving
  | FixedSaving Kernel.Types.Common.HighPrecMoney
  | PercentageSaving Kernel.Types.Common.HighPrecMoney
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data PassConfig = PassConfig {maxSwitchCount :: Kernel.Prelude.Int} deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data PassDocumentType
  = ProfilePicture
  | Aadhaar
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data PassRule = PassRule {description :: Kernel.Prelude.Text, key :: Kernel.Prelude.Maybe Kernel.Prelude.Text, title :: Kernel.Prelude.Text}
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList ''PassDocumentType)

$(Kernel.Utils.TH.mkFromHttpInstanceForEnum ''PassDocumentType)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList ''Benefit)

$(Kernel.Utils.TH.mkFromHttpInstanceForEnum ''Benefit)
