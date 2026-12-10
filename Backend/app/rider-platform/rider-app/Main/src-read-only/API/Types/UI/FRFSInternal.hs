{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.FRFSInternal where

import qualified BecknV2.FRFS.Enums
import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Servant
import Tools.Auth

data IssueOnboardTicketsReq = IssueOnboardTicketsReq {sales :: [OnboardSaleReq]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IssueOnboardTicketsResp = IssueOnboardTicketsResp {results :: [OnboardSaleResult]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NotifyBusApproachingReq = NotifyBusApproachingReq
  { crossedStopId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    distanceMeters :: Kernel.Prelude.Double,
    etaSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    gtfsId :: Kernel.Prelude.Text,
    routeId :: Kernel.Prelude.Text,
    thresholdType :: Kernel.Prelude.Text,
    vehicleNumber :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardDutyPackReq = OnboardDutyPackReq {conductorId :: Kernel.Prelude.Text, routeId :: Kernel.Prelude.Text, tripId :: Kernel.Prelude.Text, vehicleNumber :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardDutyPackResp = OnboardDutyPackResp
  { fares :: [OnboardPackFare],
    packVersion :: Kernel.Prelude.Text,
    routeId :: Kernel.Prelude.Text,
    serverTime :: Kernel.Prelude.UTCTime,
    serviceTier :: BecknV2.FRFS.Enums.ServiceTierType,
    stops :: [OnboardPackStop],
    tripId :: Kernel.Prelude.Text,
    voidWindowSeconds :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardPackFare = OnboardPackFare {fare :: Kernel.Types.Common.HighPrecMoney, fromIndex :: Kernel.Prelude.Int, toIndex :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardPackStop = OnboardPackStop {stage :: Kernel.Prelude.Maybe Kernel.Prelude.Int, stopCode :: Kernel.Prelude.Text, stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardSaleReq = OnboardSaleReq
  { clientTxnId :: Kernel.Prelude.Text,
    conductorId :: Kernel.Prelude.Text,
    depotNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    deviceFare :: Kernel.Types.Common.HighPrecMoney,
    deviceId :: Kernel.Prelude.Text,
    driverId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromSource :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromStopCode :: Kernel.Prelude.Text,
    fromStopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issuedAt :: Kernel.Prelude.UTCTime,
    packVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    quantity :: Kernel.Prelude.Int,
    receiptNo :: Kernel.Prelude.Text,
    routeCode :: Kernel.Prelude.Text,
    serviceTier :: Kernel.Prelude.Maybe BecknV2.FRFS.Enums.ServiceTierType,
    toStopCode :: Kernel.Prelude.Text,
    toStopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripId :: Kernel.Prelude.Text,
    vehicleNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardSaleResult = OnboardSaleResult {clientTxnId :: Kernel.Prelude.Text, reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text, result :: Kernel.Prelude.Text, ticketId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardVoidReq = OnboardVoidReq {clientTxnId :: Kernel.Prelude.Text, conductorId :: Kernel.Prelude.Text, reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text, voidedAt :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardVoidResult = OnboardVoidResult {clientTxnId :: Kernel.Prelude.Text, result :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpiSaleResp = UpiSaleResp
  { amount :: Kernel.Types.Common.HighPrecMoney,
    clientTxnId :: Kernel.Prelude.Text,
    paymentOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentWebLink :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Kernel.Prelude.Text,
    ticketId :: Kernel.Prelude.Text,
    upiDeepLink :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpiSaleStatusReq = UpiSaleStatusReq {clientTxnId :: Kernel.Prelude.Text, conductorId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VoidOnboardTicketsReq = VoidOnboardTicketsReq {voids :: [OnboardVoidReq]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VoidOnboardTicketsResp = VoidOnboardTicketsResp {results :: [OnboardVoidResult]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
