{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.FRFSOnboardTicket where

import qualified BecknV2.FRFS.Enums
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.FRFSOnboardTicket
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Tools.Beam.UtilsTH

data FRFSOnboardTicketT f = FRFSOnboardTicketT
  { bookingId :: (B.C f (Kernel.Prelude.Maybe (Kernel.Prelude.Text))),
    clientTxnId :: (B.C f Kernel.Prelude.Text),
    conductorId :: (B.C f Kernel.Prelude.Text),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    depotNo :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    deviceFare :: (B.C f Kernel.Types.Common.HighPrecMoney),
    deviceId :: (B.C f Kernel.Prelude.Text),
    driverId :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    driverName :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    fareMismatch :: (B.C f Kernel.Prelude.Bool),
    fromSource :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    fromStopCode :: (B.C f Kernel.Prelude.Text),
    fromStopName :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    id :: (B.C f Kernel.Prelude.Text),
    issuedAt :: (B.C f Kernel.Prelude.UTCTime),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    packVersion :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    payerPersonId :: (B.C f (Kernel.Prelude.Maybe (Kernel.Prelude.Text))),
    paymentMode :: (B.C f Domain.Types.FRFSOnboardTicket.OnboardPaymentMode),
    paymentReference :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    quantity :: (B.C f Kernel.Prelude.Int),
    receiptNo :: (B.C f Kernel.Prelude.Text),
    routeCode :: (B.C f Kernel.Prelude.Text),
    serverFare :: (B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney)),
    serviceTier :: (B.C f (Kernel.Prelude.Maybe BecknV2.FRFS.Enums.ServiceTierType)),
    status :: (B.C f Domain.Types.FRFSOnboardTicket.OnboardTicketStatus),
    syncedAt :: (B.C f Kernel.Prelude.UTCTime),
    toStopCode :: (B.C f Kernel.Prelude.Text),
    toStopName :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    tripId :: (B.C f Kernel.Prelude.Text),
    tripVerified :: (B.C f Kernel.Prelude.Bool),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime),
    vehicleNumber :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    voidFlagged :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool)),
    voidReason :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    voidedAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    waybillNo :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text))
  }
  deriving (Generic, B.Beamable)

instance B.Table FRFSOnboardTicketT where
  data PrimaryKey FRFSOnboardTicketT f = FRFSOnboardTicketId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = FRFSOnboardTicketId . id

type FRFSOnboardTicket = FRFSOnboardTicketT Identity

$(enableKVPG (''FRFSOnboardTicketT) [('id)] [[('clientTxnId)], [('paymentReference)]])

$(mkTableInstances (''FRFSOnboardTicketT) "frfs_onboard_ticket")
