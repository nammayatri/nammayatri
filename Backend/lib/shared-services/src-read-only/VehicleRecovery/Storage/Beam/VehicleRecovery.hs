{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module VehicleRecovery.Storage.Beam.VehicleRecovery where

import qualified Data.Aeson
import qualified Data.Text
import qualified Database.Beam as B
import Kernel.Beam.Lib.UtilsTH
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified VehicleRecovery.Domain.Types.VehicleRecovery

data VehicleRecoveryT f = VehicleRecoveryT
  { acceptedAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    agencyId :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    agentId :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    assignedAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    assignedBy :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    cancelReason :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    cancelledAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    cashReceivedAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    cashReceivedBy :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    closedAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    deliveredAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    destinationLat :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    destinationLon :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    destinationName :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    id :: (B.C f Data.Text.Text),
    merchantId :: (B.C f Data.Text.Text),
    merchantOperatingCityId :: (B.C f Data.Text.Text),
    paidAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    parkingFine :: (B.C f Kernel.Types.Common.HighPrecMoney),
    paymentOrderId :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    paymentStatus :: (B.C f VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryPaymentStatus),
    photos :: (B.C f Data.Aeson.Value),
    pickupLat :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    pickupLon :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    receiptNumber :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    recoveryType :: (B.C f VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryType),
    releasedToIdNumberEncrypted :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    releasedToIdNumberHash :: (B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash)),
    releasedToIdType :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    releasedToName :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    releasedToPhoneEncrypted :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    releasedToPhoneHash :: (B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash)),
    releasedToRelation :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    sourceId :: (B.C f Data.Text.Text),
    sourceType :: (B.C f VehicleRecovery.Domain.Types.VehicleRecovery.RecoverySourceType),
    status :: (B.C f VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus),
    storageFeePerDay :: (B.C f Kernel.Types.Common.HighPrecMoney),
    ticketPlaceId :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    totalFee :: (B.C f Kernel.Types.Common.HighPrecMoney),
    towingFee :: (B.C f Kernel.Types.Common.HighPrecMoney),
    truckRegistration :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime),
    vehicleNumber :: (B.C f Data.Text.Text),
    vehicleType :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    waiveReason :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text)),
    waivedBy :: (B.C f (Kernel.Prelude.Maybe Data.Text.Text))
  }
  deriving (Generic, B.Beamable)

instance B.Table VehicleRecoveryT where
  data PrimaryKey VehicleRecoveryT f = VehicleRecoveryId (B.C f Data.Text.Text) deriving (Generic, B.Beamable)
  primaryKey = VehicleRecoveryId . id

type VehicleRecovery = VehicleRecoveryT Identity

$(enableKVPG (''VehicleRecoveryT) [('id)] [[('agentId)], [('paymentOrderId)], [('sourceId)], [('ticketPlaceId)]])

$(mkTableInstancesGenericSchema (''VehicleRecoveryT) "vehicle_recovery")
