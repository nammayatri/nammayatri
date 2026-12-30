{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.NavigationSdkIssue where

import qualified Data.Text
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.NavigationSdkIssue
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data NavigationSdkIssueT f = NavigationSdkIssueT
  { createdAt :: (B.C f Kernel.Prelude.UTCTime),
    description :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    driverId :: (B.C f Data.Text.Text),
    id :: (B.C f Data.Text.Text),
    issueType :: (B.C f Domain.Types.NavigationSdkIssue.NavigationSdkIssueType),
    lat :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    lon :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    merchantId :: (B.C f Data.Text.Text),
    merchantOperatingCityId :: (B.C f Data.Text.Text),
    rideId :: (B.C f (Kernel.Prelude.Maybe (Data.Text.Text))),
    roadName :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    routeGeometry :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    segments :: (B.C f (Kernel.Prelude.Maybe [Data.Text.Text])),
    status :: (B.C f Domain.Types.NavigationSdkIssue.NavigationSdkIssueStatus),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table NavigationSdkIssueT where
  data PrimaryKey NavigationSdkIssueT f = NavigationSdkIssueId (B.C f Data.Text.Text) deriving (Generic, B.Beamable)
  primaryKey = NavigationSdkIssueId . id

type NavigationSdkIssue = NavigationSdkIssueT Identity

$(enableKVPG (''NavigationSdkIssueT) [('id)] [])

$(mkTableInstances (''NavigationSdkIssueT) "navigation_sdk_issues")
