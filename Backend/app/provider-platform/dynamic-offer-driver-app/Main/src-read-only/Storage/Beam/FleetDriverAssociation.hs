{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.FleetDriverAssociation where

import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.FleetDriverAssociation
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.VehicleCategory
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data FleetDriverAssociationT f = FleetDriverAssociationT
  { associatedOn :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    associatedTill :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    companyOwnership :: B.C f (Kernel.Prelude.Maybe Domain.Types.FleetOwnership.CompanyOwnership),
    consentGiven :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    docsVerificationStatusUpdatedAt :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    driverId :: B.C f Kernel.Prelude.Text,
    enableCashRide :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    fleetOwnerId :: B.C f Kernel.Prelude.Text,
    id :: B.C f Kernel.Prelude.Text,
    isActive :: B.C f Kernel.Prelude.Bool,
    merchantId :: B.C f (Kernel.Prelude.Maybe (Kernel.Prelude.Text)),
    merchantOperatingCityId :: B.C f (Kernel.Prelude.Maybe (Kernel.Prelude.Text)),
    onboardedOperatorId :: B.C f (Kernel.Prelude.Maybe (Kernel.Prelude.Text)),
    onboardingVehicleCategory :: B.C f (Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory),
    requestReason :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    requestedBy :: B.C f (Kernel.Prelude.Maybe Domain.Types.FleetDriverAssociation.RequestedBy),
    responseReason :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table FleetDriverAssociationT where
  data PrimaryKey FleetDriverAssociationT f = FleetDriverAssociationId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = FleetDriverAssociationId . id

type FleetDriverAssociation = FleetDriverAssociationT Identity

$(enableKVPG ''FleetDriverAssociationT ['id] [['driverId], ['fleetOwnerId]])

$(mkTableInstances ''FleetDriverAssociationT "fleet_driver_association")
