{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.NavigationSdkIssue where

import Data.Aeson
import qualified Data.Text
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data NavigationSdkIssue = NavigationSdkIssue
  { createdAt :: Kernel.Prelude.UTCTime,
    description :: Kernel.Prelude.Maybe Data.Text.Text,
    driverId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    id :: Kernel.Types.Id.Id Domain.Types.NavigationSdkIssue.NavigationSdkIssue,
    issueType :: Domain.Types.NavigationSdkIssue.NavigationSdkIssueType,
    lat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    rideId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Ride.Ride),
    roadName :: Kernel.Prelude.Maybe Data.Text.Text,
    routeGeometry :: Kernel.Prelude.Maybe Data.Text.Text,
    segments :: Kernel.Prelude.Maybe [Data.Text.Text],
    status :: Domain.Types.NavigationSdkIssue.NavigationSdkIssueStatus,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data NavigationSdkIssueStatus
  = OPEN
  | RESOLVED
  | BLOCKED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data NavigationSdkIssueType
  = ROAD_ISSUE
  | WRITTEN_FEEDBACK
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''NavigationSdkIssueStatus))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''NavigationSdkIssueType))
