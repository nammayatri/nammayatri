{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.FleetDriverAssociation where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.VehicleCategory
import Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data FleetDriverAssociation = FleetDriverAssociation
  { associatedOn :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    associatedTill :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    consentStatus :: Kernel.Prelude.Maybe Domain.Types.FleetDriverAssociation.ConsentStatus,
    createdAt :: Kernel.Prelude.UTCTime,
    docsVerificationStatusUpdatedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    driverId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    enableCashRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    fleetOwnerId :: Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.FleetDriverAssociation.FleetDriverAssociation,
    initiatedBy :: Kernel.Prelude.Maybe Domain.Types.FleetDriverAssociation.AssociationInitiator,
    isActive :: Kernel.Prelude.Bool,
    merchantId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant),
    merchantOperatingCityId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity),
    onboardedOperatorId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    onboardingVehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory,
    requestReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    responseReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data AssociationInitiator
  = DRIVER_INITIATED
  | FLEET_INITIATED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data ConsentStatus
  = DRIVER_ACCEPTED
  | DRIVER_REJECTED
  | FLEET_ACCEPTED
  | FLEET_REJECTED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''AssociationInitiator)

$(mkHttpInstancesForEnum ''AssociationInitiator)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''ConsentStatus)

$(mkHttpInstancesForEnum ''ConsentStatus)
