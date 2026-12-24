{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.ParkingBooking where

import Data.OpenApi (ToSchema)
import qualified Data.Text
import qualified Domain.Types.Alert.AlertRequestStatus
import qualified Domain.Types.Alert.VehicleViolation
import qualified Domain.Types.Person
import qualified Domain.Types.ServiceCategory
import qualified Domain.Types.TicketBooking
import qualified Domain.Types.TicketBookingService
import qualified Domain.Types.TicketPlace
import qualified Domain.Types.TicketService
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Domain.Types.MediaFile
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Lib.Payment.Domain.Types.PaymentOrder
import Servant
import Tools.Auth
import qualified VehicleRecovery.Domain.Types.VehicleRecovery

data MarshalPersonReq = MarshalPersonReq
  { email :: Kernel.Prelude.Maybe Data.Text.Text,
    firstName :: Kernel.Prelude.Maybe Data.Text.Text,
    lastName :: Kernel.Prelude.Maybe Data.Text.Text,
    merchantShortId :: Data.Text.Text,
    mobileCountryCode :: Data.Text.Text,
    mobileNumber :: Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype MarshalPersonResp = MarshalPersonResp {customerId :: Kernel.Types.Id.Id Domain.Types.Person.Person}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingBookingReq = ParkingBookingReq
  { amount :: Kernel.Types.Common.HighPrecMoney,
    customerId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    entityId :: Data.Text.Text,
    parkingEndTime :: Kernel.Prelude.UTCTime,
    parkingStartTime :: Kernel.Prelude.UTCTime,
    slotNumber :: Data.Text.Text,
    vehicleNumber :: Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingBookingResponse = ParkingBookingResponse
  { orderId :: Kernel.Types.Id.Id Lib.Payment.Domain.Types.PaymentOrder.PaymentOrder,
    orderShortId :: Data.Text.Text,
    parkingLotId :: Data.Text.Text,
    paymentLink :: Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingExtendReq = ParkingExtendReq {durationMinutes :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingRiderViolation = ParkingRiderViolation
  { detail :: Kernel.Prelude.Maybe ParkingViolationDetail,
    feeLines :: [ParkingViolationFeeLine],
    fineAmount :: Kernel.Types.Common.HighPrecMoney,
    placeId :: Data.Text.Text,
    placeName :: Kernel.Prelude.Maybe Data.Text.Text,
    recovery :: Kernel.Prelude.Maybe ParkingViolationRecovery,
    reportedAt :: Kernel.Prelude.UTCTime,
    stage :: ParkingViolationStage,
    status :: Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus,
    vehicleNumber :: Data.Text.Text,
    vehicleType :: Kernel.Prelude.Maybe Data.Text.Text,
    violationId :: Data.Text.Text,
    violationType :: Domain.Types.Alert.VehicleViolation.VehicleViolationType,
    zoneName :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingStayResp = ParkingStayResp
  { amount :: Kernel.Types.Common.HighPrecMoney,
    bookingServiceId :: Kernel.Types.Id.Id Domain.Types.TicketBookingService.TicketBookingService,
    categoryId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory),
    endTime :: Kernel.Prelude.UTCTime,
    placeId :: Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace,
    placeName :: Data.Text.Text,
    serviceId :: Kernel.Types.Id.Id Domain.Types.TicketService.TicketService,
    slotName :: Kernel.Prelude.Maybe Data.Text.Text,
    startTime :: Kernel.Prelude.UTCTime,
    status :: ParkingStayStatus,
    ticketBookingShortId :: Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking,
    vehicleNumber :: Data.Text.Text,
    vehicleType :: Kernel.Prelude.Maybe Data.Text.Text,
    vendorBookingId :: Kernel.Prelude.Maybe Data.Text.Text,
    vendorId :: Kernel.Prelude.Maybe Data.Text.Text,
    zoneName :: Data.Text.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingStayStatus
  = Reserved
  | PendingPayment
  | Active
  | Ended
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingStopResp = ParkingStopResp {durationMinutes :: Kernel.Prelude.Int, finalAmount :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingViolationDetail = ParkingViolationDetail
  { pickupLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    steps :: [ParkingViolationStep],
    yardLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    yardLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    yardName :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingViolationFeeKind
  = Fine
  | TowingFee
  | Storage
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingViolationFeeLine = ParkingViolationFeeLine {amount :: Kernel.Types.Common.HighPrecMoney, kind :: ParkingViolationFeeKind, quantity :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingViolationRecovery = ParkingViolationRecovery
  { amount :: Kernel.Types.Common.HighPrecMoney,
    closedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    paidAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    payable :: Kernel.Prelude.Bool,
    paymentStatus :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryPaymentStatus,
    recoveryId :: Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery,
    recoveryType :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryType,
    status :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingViolationReportReq = ParkingViolationReportReq
  { location :: Kernel.External.Maps.Types.LatLong,
    mediaFileIds :: [Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile],
    serviceId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService),
    vehicleNumber :: Data.Text.Text,
    vehicleType :: Kernel.Prelude.Maybe Data.Text.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingViolationReportResp = ParkingViolationReportResp {violationId :: Data.Text.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingViolationStage
  = Requested
  | Rejected
  | Warned
  | Approved
  | Assigned
  | EnRoute
  | OnSite
  | InTransit
  | Delivered
  | Clamped
  | Waived
  | Paid
  | Closed
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingViolationStep = ParkingViolationStep {stage :: ParkingViolationStage, time :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
