{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.Pass where

import qualified BecknV2.FRFS.Enums
import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.Pass
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Tools.Beam.UtilsTH

data PassT f = PassT
  { amount :: (B.C f Kernel.Types.Common.HighPrecMoney),
    applicableVehicleServiceTiers :: (B.C f [BecknV2.FRFS.Enums.ServiceTierType]),
    autoApply :: (B.C f Kernel.Prelude.Bool),
    benefit :: (B.C f (Kernel.Prelude.Maybe Domain.Types.Pass.Benefit)),
    benefitDescription :: (B.C f Kernel.Prelude.Text),
    code :: (B.C f Kernel.Prelude.Text),
    dayCountRecommendations :: (B.C f (Kernel.Prelude.Maybe [Kernel.Prelude.Int])),
    description :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    documentsRequired :: (B.C f [Domain.Types.Pass.PassDocumentType]),
    dynamicDayCount :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool)),
    enable :: (B.C f Kernel.Prelude.Bool),
    formVerificationConfig :: (B.C f (Kernel.Prelude.Maybe Data.Aeson.Value)),
    frfsCancelLimit :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    frfsPriceOverrideApplicable :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool)),
    id :: (B.C f Kernel.Prelude.Text),
    maxFare :: (B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney)),
    maxValidDays :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    maxValidTrips :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    minDaysToSuggestRenewal :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    minFare :: (B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney)),
    minTripsAllowingOverlap :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    name :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    order :: (B.C f Kernel.Prelude.Int),
    overrideBenefitConfigJson :: (B.C f (Kernel.Prelude.Maybe Data.Aeson.Value)),
    maxSwitchCount :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    passTypeId :: (B.C f Kernel.Prelude.Text),
    pricingTiers :: (B.C f (Kernel.Prelude.Maybe Data.Aeson.Value)),
    purchaseEligibilityJsonLogic :: (B.C f [Data.Aeson.Value]),
    redeemEligibilityJsonLogic :: (B.C f [Data.Aeson.Value]),
    rules :: (B.C f (Kernel.Prelude.Maybe Data.Aeson.Value)),
    tags :: (B.C f (Kernel.Prelude.Maybe [Kernel.Prelude.Text])),
    termsUrl :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    timeOverlappingFrfsBookingsLimit :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    vehicleType :: (B.C f (Kernel.Prelude.Maybe BecknV2.FRFS.Enums.VehicleCategory)),
    verificationValidity :: (B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.Seconds)),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table PassT where
  data PrimaryKey PassT f = PassId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = PassId . id

type Pass = PassT Identity

$(enableKVPG (''PassT) [('id)] [[('passTypeId)]])

$(mkTableInstances (''PassT) "pass")
