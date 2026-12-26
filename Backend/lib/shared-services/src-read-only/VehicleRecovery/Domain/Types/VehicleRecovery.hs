{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module VehicleRecovery.Domain.Types.VehicleRecovery where

import qualified DashboardAlert.Domain.Types.Common
import Data.Aeson
import qualified Data.Text
import qualified Kernel.Beam.Lib.UtilsTH
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data VehicleRecovery = VehicleRecovery
  { acceptedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    agencyId :: Kernel.Prelude.Maybe Data.Text.Text,
    agentId :: Kernel.Prelude.Maybe Data.Text.Text,
    assignedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    assignedBy :: Kernel.Prelude.Maybe Data.Text.Text,
    cancelReason :: Kernel.Prelude.Maybe Data.Text.Text,
    cancelledAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    cashReceivedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    cashReceivedBy :: Kernel.Prelude.Maybe Data.Text.Text,
    closedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    createdAt :: Kernel.Prelude.UTCTime,
    deliveredAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    destinationLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    destinationLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    destinationName :: Kernel.Prelude.Maybe Data.Text.Text,
    id :: Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery,
    merchantId :: Kernel.Types.Id.Id DashboardAlert.Domain.Types.Common.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id DashboardAlert.Domain.Types.Common.MerchantOperatingCity,
    paidAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    parkingFine :: Kernel.Types.Common.HighPrecMoney,
    paymentOrderId :: Kernel.Prelude.Maybe Data.Text.Text,
    paymentStatus :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryPaymentStatus,
    photos :: [VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryPhoto],
    pickupLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    receiptNumber :: Kernel.Prelude.Maybe Data.Text.Text,
    recoveryType :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryType,
    releasedToIdNumberEncrypted :: Kernel.Prelude.Maybe Data.Text.Text,
    releasedToIdNumberHash :: Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash,
    releasedToIdType :: Kernel.Prelude.Maybe Data.Text.Text,
    releasedToName :: Kernel.Prelude.Maybe Data.Text.Text,
    releasedToPhoneEncrypted :: Kernel.Prelude.Maybe Data.Text.Text,
    releasedToPhoneHash :: Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash,
    releasedToRelation :: Kernel.Prelude.Maybe Data.Text.Text,
    sourceId :: Data.Text.Text,
    sourceType :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoverySourceType,
    status :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus,
    storageFeePerDay :: Kernel.Types.Common.HighPrecMoney,
    ticketPlaceId :: Kernel.Prelude.Maybe Data.Text.Text,
    totalFee :: Kernel.Types.Common.HighPrecMoney,
    towingFee :: Kernel.Types.Common.HighPrecMoney,
    truckRegistration :: Kernel.Prelude.Maybe Data.Text.Text,
    updatedAt :: Kernel.Prelude.UTCTime,
    vehicleNumber :: Data.Text.Text,
    vehicleType :: Kernel.Prelude.Maybe Data.Text.Text,
    waiveReason :: Kernel.Prelude.Maybe Data.Text.Text,
    waivedBy :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data RecoveryPaymentStatus
  = Unpaid
  | Paid
  | Waived
  | NotRequired
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema))

data RecoveryPhoto = RecoveryPhoto
  { caption :: Kernel.Prelude.Maybe Data.Text.Text,
    capturedAt :: Kernel.Prelude.UTCTime,
    capturedBy :: Data.Text.Text,
    lat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    mediaFileId :: Data.Text.Text,
    stage :: Data.Text.Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data RecoverySourceType
  = ViolationRequest
  | Trip
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema))

data RecoveryStatus
  = Requested
  | Accepted
  | Assigned
  | EnRoute
  | OnSite
  | InTransit
  | Delivered
  | Closed
  | Cancelled
  | Clamped
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema), (ToParamSchema))

data RecoveryType
  = Towing
  | BreakdownRecovery
  | Clamping
  deriving (Show, (Eq), (Ord), (Read), (Generic), (ToJSON), (FromJSON), (ToSchema))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''RecoveryType))

$(Kernel.Utils.TH.mkFromHttpInstanceForEnum (''RecoveryType))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''RecoverySourceType))

$(Kernel.Utils.TH.mkFromHttpInstanceForEnum (''RecoverySourceType))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''RecoveryStatus))

$(Kernel.Utils.TH.mkHttpInstancesForEnum (''RecoveryStatus))

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum (''RecoveryPaymentStatus))

$(Kernel.Utils.TH.mkFromHttpInstanceForEnum (''RecoveryPaymentStatus))
