{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.DriverPreferenceLock where

import Data.Aeson
import qualified Domain.Types.DriverPreferencePolicy
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data DriverPreferenceLock = DriverPreferenceLock
  { id :: Kernel.Types.Id.Id Domain.Types.DriverPreferenceLock.DriverPreferenceLock,
    lockerId :: Kernel.Prelude.Text,
    lockerType :: Domain.Types.DriverPreferenceLock.LockerType,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    policy :: Domain.Types.DriverPreferencePolicy.PreferencePolicy,
    priority :: Kernel.Prelude.Int,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data LockerType
  = Fleet
  | Campaign
  | CampaignAutoAssign
  | City
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''LockerType))
