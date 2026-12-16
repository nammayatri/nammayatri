{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.DocumentOnboardingFlowConfig where

import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.VehicleCategory
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data DocumentOnboardingFlowConfigT f = DocumentOnboardingFlowConfigT
  { content :: B.C f Kernel.Prelude.Text,
    iconUrl :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    isHidden :: B.C f Kernel.Prelude.Bool,
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    onboardingType :: B.C f Domain.Types.FleetOwnership.OnboardingType,
    order :: B.C f Kernel.Prelude.Int,
    title :: B.C f Kernel.Prelude.Text,
    vehicleCategory :: B.C f Domain.Types.VehicleCategory.VehicleCategory,
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table DocumentOnboardingFlowConfigT where
  data PrimaryKey DocumentOnboardingFlowConfigT f
    = DocumentOnboardingFlowConfigId (B.C f Kernel.Prelude.Text) (B.C f Domain.Types.FleetOwnership.OnboardingType) (B.C f Domain.Types.VehicleCategory.VehicleCategory)
    deriving (Generic, B.Beamable)
  primaryKey = DocumentOnboardingFlowConfigId <$> merchantOperatingCityId <*> onboardingType <*> vehicleCategory

type DocumentOnboardingFlowConfig = DocumentOnboardingFlowConfigT Identity

$(enableKVPG ''DocumentOnboardingFlowConfigT ['merchantOperatingCityId, 'onboardingType, 'vehicleCategory] [])

$(mkTableInstances ''DocumentOnboardingFlowConfigT "document_onboarding_flow_config")
