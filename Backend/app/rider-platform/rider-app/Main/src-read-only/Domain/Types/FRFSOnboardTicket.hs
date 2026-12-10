{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.FRFSOnboardTicket where

import qualified BecknV2.FRFS.Enums
import Data.Aeson
import qualified Domain.Types.FRFSTicketBooking
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data FRFSOnboardTicket = FRFSOnboardTicket
  { bookingId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking),
    clientTxnId :: Kernel.Prelude.Text,
    conductorId :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    depotNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    deviceFare :: Kernel.Types.Common.HighPrecMoney,
    deviceId :: Kernel.Prelude.Text,
    driverId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fareMismatch :: Kernel.Prelude.Bool,
    fromSource :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromStopCode :: Kernel.Prelude.Text,
    fromStopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.FRFSOnboardTicket.FRFSOnboardTicket,
    issuedAt :: Kernel.Prelude.UTCTime,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    packVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payerPersonId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    paymentMode :: Domain.Types.FRFSOnboardTicket.OnboardPaymentMode,
    paymentReference :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    quantity :: Kernel.Prelude.Int,
    receiptNo :: Kernel.Prelude.Text,
    routeCode :: Kernel.Prelude.Text,
    serverFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    serviceTier :: Kernel.Prelude.Maybe BecknV2.FRFS.Enums.ServiceTierType,
    status :: Domain.Types.FRFSOnboardTicket.OnboardTicketStatus,
    syncedAt :: Kernel.Prelude.UTCTime,
    toStopCode :: Kernel.Prelude.Text,
    toStopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Text,
    tripVerified :: Kernel.Prelude.Bool,
    updatedAt :: Kernel.Prelude.UTCTime,
    vehicleNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    voidFlagged :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    voidReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    voidedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    waybillNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data OnboardPaymentMode
  = CASH
  | UPI
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data OnboardTicketStatus
  = ISSUED
  | VOIDED
  | PAYMENT_PENDING
  | PAYMENT_FAILED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''OnboardPaymentMode))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''OnboardTicketStatus))
