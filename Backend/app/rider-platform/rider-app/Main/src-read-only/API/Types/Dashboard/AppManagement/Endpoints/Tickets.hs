{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.Tickets where

import qualified "this" API.Types.UI.TicketService
import qualified Dashboard.Common
import qualified "shared-services" DashboardAlert.Domain.Types.DashboardAlert
import Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified Domain.Types.Alert.AlertRequestStatus
import qualified Domain.Types.Alert.VehicleViolation
import qualified "this" Domain.Types.BusinessHour
import qualified "this" Domain.Types.MerchantOnboarding
import qualified "this" Domain.Types.ServiceCategory
import qualified "this" Domain.Types.ServicePeopleCategory
import qualified "this" Domain.Types.TicketBooking
import qualified "this" Domain.Types.TicketBookingService
import qualified "this" Domain.Types.TicketDashboard
import qualified "this" Domain.Types.TicketMerchantDetails
import qualified "this" Domain.Types.TicketPlace
import qualified "this" Domain.Types.TicketService
import qualified Domain.Types.TicketSubPlace
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id, state)
import qualified "shared-services" IssueManagement.Common.UI.Issue
import qualified "shared-services" IssueManagement.Domain.Types.MediaFile
import qualified Kernel.External.Maps.Types
import qualified Kernel.External.Payment.Interface.Types
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import Servant
import qualified VehicleRecovery.Domain.Types.VehicleRecovery

data ParkingDuty = ParkingDuty
  { assignedBy :: Kernel.Prelude.Text,
    attendance :: ParkingDutyAttendance,
    checkInAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    checkInLocation :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    checkInMediaFileId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile),
    checkOutAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    createdAt :: Kernel.Prelude.UTCTime,
    id :: Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert,
    marshalId :: Kernel.Prelude.Text,
    marshalName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    marshalPhone :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    placeId :: Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace,
    serviceId :: Kernel.Types.Id.Id Domain.Types.TicketService.TicketService,
    shiftEnd :: Kernel.Prelude.UTCTime,
    shiftStart :: Kernel.Prelude.UTCTime,
    zoneName :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingDutyAssign = ParkingDutyAssign {marshalId :: Kernel.Prelude.Text, serviceId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ParkingDutyAssign where
  hideSecrets = Kernel.Prelude.identity

data ParkingDutyAttendance
  = Upcoming
  | NotFilled
  | Present
  | Late
  | Leave
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data ParkingDutyCheckInReq = ParkingDutyCheckInReq {location :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong, mediaFileId :: Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ParkingDutyCheckInReq where
  hideSecrets = Kernel.Prelude.identity

data ParkingDutyCheckOutReq = ParkingDutyCheckOutReq {location :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ParkingDutyCheckOutReq where
  hideSecrets = Kernel.Prelude.identity

data ParkingDutyCreateReq = ParkingDutyCreateReq {marshals :: [ParkingDutyAssign], shiftEnd :: Kernel.Prelude.UTCTime, shiftStart :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ParkingDutyCreateReq where
  hideSecrets = Kernel.Prelude.identity

data ParkingDutyMarshal = ParkingDutyMarshal {id :: Kernel.Prelude.Text, name :: Kernel.Prelude.Text, phone :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingDutyOptions = ParkingDutyOptions {marshals :: [ParkingDutyMarshal], zones :: [ParkingDutyZone]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingDutyUpdateReq = ParkingDutyUpdateReq
  { leave :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    serviceId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService),
    shiftEnd :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    shiftStart :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ParkingDutyUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data ParkingDutyZone = ParkingDutyZone {id :: Kernel.Types.Id.Id Domain.Types.TicketService.TicketService, name :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingPlateOcrReq = ParkingPlateOcrReq {image :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ParkingPlateOcrReq where
  hideSecrets = Kernel.Prelude.identity

data ParkingPlateOcrResp = ParkingPlateOcrResp {confidence :: Kernel.Prelude.Maybe Kernel.Prelude.Double, plateNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingViolation = ParkingViolation
  { clampingId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery),
    createdAt :: Kernel.Prelude.UTCTime,
    currency :: Kernel.Types.Common.Currency,
    fineAmount :: Kernel.Types.Common.HighPrecMoney,
    id :: Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert,
    location :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    mediaFileIds :: [Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile],
    paidBookingServiceId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketBookingService.TicketBookingService),
    photos :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    placeId :: Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace,
    reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reportedBy :: Kernel.Prelude.Text,
    reporterType :: DashboardAlert.Domain.Types.DashboardAlert.RequestorType,
    serviceId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService),
    source :: Domain.Types.Alert.VehicleViolation.ViolationSource,
    status :: Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus,
    stayPaid :: Kernel.Prelude.Bool,
    towingId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery),
    updatedAt :: Kernel.Prelude.UTCTime,
    vehicleNumber :: Kernel.Prelude.Text,
    vehicleType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    violationType :: Domain.Types.Alert.VehicleViolation.VehicleViolationType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ParkingViolationReq = ParkingViolationReq
  { location :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    mediaFileIds :: [Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile],
    serviceId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService),
    vehicleNumber :: Kernel.Prelude.Text,
    vehicleType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    violationType :: Domain.Types.Alert.VehicleViolation.VehicleViolationType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ParkingViolationReq where
  hideSecrets = Kernel.Prelude.identity

data ParkingViolationRespondReq = ParkingViolationRespondReq {reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text, status :: Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ParkingViolationRespondReq where
  hideSecrets = Kernel.Prelude.identity

data RecoveryAgenciesResp = RecoveryAgenciesResp {agencies :: [RecoveryAgencyView]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryAgencyReq = RecoveryAgencyReq {agencyId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RecoveryAgencyReq where
  hideSecrets = Kernel.Prelude.identity

data RecoveryAgencyView = RecoveryAgencyView {coversPlace :: Kernel.Prelude.Bool, id :: Kernel.Prelude.Text, name :: Kernel.Prelude.Text, unrestricted :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryAgentView = RecoveryAgentView {id :: Kernel.Prelude.Text, name :: Kernel.Prelude.Text, phone :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryDetail = RecoveryDetail
  { assignedBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancelReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    destinationLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    destinationLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    fee :: RecoveryFeeView,
    payment :: RecoveryPaymentView,
    photoViews :: [RecoveryPhotoView],
    pickupLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    release :: Kernel.Prelude.Maybe RecoveryReleaseView,
    request :: RecoverySummary,
    timeline :: [RecoveryTimelineEntry],
    violation :: Kernel.Prelude.Maybe ParkingViolation
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryFeeView = RecoveryFeeView
  { parkingFine :: Kernel.Types.Common.HighPrecMoney,
    storageDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    storageFeePerDay :: Kernel.Types.Common.HighPrecMoney,
    total :: Kernel.Types.Common.HighPrecMoney,
    towingFee :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryFieldReq = RecoveryFieldReq {newPhotos :: [RecoveryPhotoReq], status :: Kernel.Prelude.Maybe VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RecoveryFieldReq where
  hideSecrets = Kernel.Prelude.identity

data RecoveryFieldResp = RecoveryFieldResp {photosAdded :: Kernel.Prelude.Int, request :: RecoverySummary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryListResp = RecoveryListResp {agents :: Kernel.Prelude.Maybe [RecoveryAgentView], requests :: [RecoverySummary], summary :: Dashboard.Common.Summary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryManageAction
  = Accept
  | Assign
  | Cancel
  | Pay
  | Release
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data RecoveryManageReq = RecoveryManageReq
  { action :: RecoveryManageAction,
    agentId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    destinationLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    destinationLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    destinationName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payerPhone :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentMethod :: Kernel.Prelude.Maybe RecoveryPaymentMethod,
    reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    receiptNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    receiverIdNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    receiverIdType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    receiverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    receiverPhone :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    receiverRelation :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    truckRegistration :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RecoveryManageReq where
  hideSecrets = Kernel.Prelude.identity

data RecoveryManageResp = RecoveryManageResp {orderResponse :: Kernel.Prelude.Maybe Kernel.External.Payment.Interface.Types.CreateOrderResp, request :: RecoverySummary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryPaymentMethod
  = Online
  | Cash
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data RecoveryPaymentView = RecoveryPaymentView
  { cashReceivedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    cashReceivedBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    receiptNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryPaymentStatus,
    waiveReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    waivedBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryPhotoReq = RecoveryPhotoReq
  { caption :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    mediaFileId :: Kernel.Prelude.Text,
    stage :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryPhotoView = RecoveryPhotoView
  { caption :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    capturedAt :: Kernel.Prelude.UTCTime,
    capturedBy :: Kernel.Prelude.Text,
    content :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    mediaFileId :: Kernel.Prelude.Text,
    stage :: Kernel.Prelude.Text,
    url :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryReleaseView = RecoveryReleaseView
  { idNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    idType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    name :: Kernel.Prelude.Text,
    phone :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    relation :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryResp = RecoveryResp {request :: RecoverySummary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoverySummary = RecoverySummary
  { agencyId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    agentId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    deliveredAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    destinationName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery,
    paymentStatus :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryPaymentStatus,
    placeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    recoveryType :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryType,
    status :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus,
    ticketPlaceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    totalFee :: Kernel.Types.Common.HighPrecMoney,
    truckRegistration :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNumber :: Kernel.Prelude.Text,
    vehicleType :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryTimelineEntry = RecoveryTimelineEntry {label :: Domain.Types.TranslationKey.TranslatedText, time :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RecoveryWaiveReq = RecoveryWaiveReq {reason :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RecoveryWaiveReq where
  hideSecrets = Kernel.Prelude.identity

data SendVerifyOtpReq = SendVerifyOtpReq {mobileNumber :: Kernel.Prelude.Text, mobileCountryCode :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketCategoryOccupancy = TicketCategoryOccupancy
  { businessHourId :: Kernel.Types.Id.Id Domain.Types.BusinessHour.BusinessHour,
    capacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    categoryId :: Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory,
    heldUnpaid :: Kernel.Prelude.Int,
    name :: Kernel.Prelude.Text,
    occupiedNow :: Kernel.Prelude.Int,
    peopleCategoryId :: Kernel.Types.Id.Id Domain.Types.ServicePeopleCategory.ServicePeopleCategory,
    vehicleType :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketDashboardAgreementTemplateResp = TicketDashboardAgreementTemplateResp {template :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketDashboardLoginReq = TicketDashboardLoginReq {mobileNumber :: Kernel.Prelude.Text, mobileCountryCode :: Kernel.Prelude.Text, otp :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketDashboardLoginResp = TicketDashboardLoginResp {authToken :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketDashboardRegisterReq = TicketDashboardRegisterReq
  { firstName :: Kernel.Prelude.Text,
    lastName :: Kernel.Prelude.Text,
    mobileNumber :: Kernel.Prelude.Text,
    mobileCountryCode :: Kernel.Prelude.Text,
    merchantId :: Kernel.Prelude.Text,
    city :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    email :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    otp :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketDashboardRegisterResp = TicketDashboardRegisterResp {success :: Kernel.Prelude.Bool, message :: Kernel.Prelude.Maybe Kernel.Prelude.Text, id :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketDashboardUserInfo = TicketDashboardUserInfo
  { firstName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lastName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    role :: Domain.Types.MerchantOnboarding.RequestorRole,
    registeredNumber :: Kernel.Prelude.Text,
    agreementLetter :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankAccountNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankAccountType :: Kernel.Prelude.Maybe Domain.Types.TicketMerchantDetails.BankAccountType,
    bankBeneficiaryName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankIfsc :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    contactDetails :: Kernel.Prelude.Maybe Domain.Types.TicketMerchantDetails.ContactDetails,
    docCancelledCheque :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    docPan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    gstin :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    orgAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    orgName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    pan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    state :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketServiceOccupancyResp = TicketServiceOccupancyResp
  { name :: Kernel.Prelude.Text,
    serviceId :: Kernel.Types.Id.Id Domain.Types.TicketService.TicketService,
    stays :: [TicketServiceStay],
    vehicleTypes :: [TicketCategoryOccupancy]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketServiceRevenue = TicketServiceRevenue
  { cashAmount :: Kernel.Types.Common.HighPrecMoney,
    name :: Kernel.Prelude.Text,
    onlineAmount :: Kernel.Types.Common.HighPrecMoney,
    paidBookings :: Kernel.Prelude.Int,
    paidExtensions :: Kernel.Prelude.Int,
    placeId :: Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace,
    serviceId :: Kernel.Types.Id.Id Domain.Types.TicketService.TicketService,
    totalAmount :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TicketServiceStay = TicketServiceStay
  { amountPaid :: Kernel.Types.Common.HighPrecMoney,
    bookingServiceId :: Kernel.Types.Id.Id Domain.Types.TicketBookingService.TicketBookingService,
    categoryId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory),
    endTime :: Kernel.Prelude.UTCTime,
    paymentMethod :: Kernel.Prelude.Maybe Domain.Types.TicketBooking.PaymentMethod,
    startTime :: Kernel.Prelude.UTCTime,
    vehicleNumber :: Kernel.Prelude.Text,
    verificationCount :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type PostTicketsVerify =
  "tickets" :> Capture "personServiceId" (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)
    :> Capture
         "ticketBookingShortId"
         (Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService)
    :> "verify"
    :> QueryParam
         "fleetOwnerId"
         Kernel.Prelude.Text
    :> QueryParam
         "vehicleId"
         Kernel.Prelude.Text
    :> Post
         ('[JSON])
         API.Types.UI.TicketService.TicketServiceVerificationResp

type PostTicketsServices =
  Capture "ticketPlaceId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "services" :> QueryParam "date" Data.Time.Day
    :> QueryParam
         "subPlaceId"
         (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace)
    :> Post
         ('[JSON])
         [API.Types.UI.TicketService.TicketServiceResp]

type GetTicketsPlaces = "places" :> Get ('[JSON]) [Domain.Types.TicketPlace.TicketPlace]

type PostTicketsUpdate = "update" :> ReqBody ('[JSON]) API.Types.UI.TicketService.TicketBookingUpdateSeatsReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess

type PostTicketsBookingsCancel = "bookings" :> "cancel" :> ReqBody ('[JSON]) API.Types.UI.TicketService.TicketBookingCancelReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess

type PostTicketsServiceCancel = "service" :> "cancel" :> ReqBody ('[JSON]) API.Types.UI.TicketService.TicketServiceCancelReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess

type GetTicketsBookingDetails =
  "booking" :> Capture "ticketBookingShortId" (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking) :> "details"
    :> Get
         ('[JSON])
         API.Types.UI.TicketService.TicketBookingDetails

type PostTicketsTicketdashboardRegister = "ticketdashboard" :> "register" :> ReqBody ('[JSON]) TicketDashboardRegisterReq :> Post ('[JSON]) TicketDashboardRegisterResp

type PostTicketsTicketdashboardLoginAuth = "ticketdashboard" :> "login" :> "auth" :> ReqBody ('[JSON]) TicketDashboardLoginReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess

type PostTicketsTicketdashboardLoginVerify = "ticketdashboard" :> "login" :> "verify" :> ReqBody ('[JSON]) TicketDashboardLoginReq :> Post ('[JSON]) TicketDashboardLoginResp

type GetTicketsTicketdashboardAgreement = "ticketdashboard" :> "agreement" :> Capture "templateName" Kernel.Prelude.Text :> Get ('[JSON]) TicketDashboardAgreementTemplateResp

type GetTicketsTicketdashboardUserInfo =
  "ticketdashboard" :> "user" :> "info" :> QueryParam "requestorId" Kernel.Prelude.Text
    :> QueryParam
         "userRole"
         Domain.Types.MerchantOnboarding.RequestorRole
    :> QueryParam "requestorRole" Domain.Types.MerchantOnboarding.RequestorRole
    :> Get
         ('[JSON])
         TicketDashboardUserInfo

type GetTicketsTicketdashboardFile =
  "ticketdashboard" :> "file" :> Capture "fileId" Kernel.Prelude.Text :> QueryParam "requestorId" Kernel.Prelude.Text
    :> QueryParam
         "requestorRole"
         Domain.Types.MerchantOnboarding.RequestorRole
    :> Get ('[JSON]) Domain.Types.MerchantOnboarding.GetFileResponse

type PostTicketsTicketdashboardSendverifyotp = "ticketdashboard" :> "sendverifyotp" :> ReqBody ('[JSON]) SendVerifyOtpReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess

type GetTicketsTicketdashboardTicketplaceInfo =
  "ticketdashboard" :> "ticketplace"
    :> Capture
         "ticketPlaceId"
         (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
    :> "info"
    :> QueryParam "requestorId" Kernel.Prelude.Text
    :> QueryParam
         "requestorRole"
         Domain.Types.MerchantOnboarding.RequestorRole
    :> Get
         ('[JSON])
         Domain.Types.TicketDashboard.TicketPlaceDashboardDetails

type PostTicketsTicketdashboardTicketplaceUpdate =
  "ticketdashboard" :> "ticketplace" :> "update" :> QueryParam "requestorId" Kernel.Prelude.Text
    :> QueryParam
         "requestorRole"
         Domain.Types.MerchantOnboarding.RequestorRole
    :> ReqBody
         ('[JSON])
         Domain.Types.TicketDashboard.TicketPlaceDashboardDetails
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess

type GetTicketsTicketdashboardTicketplaces =
  "ticketdashboard" :> "ticketplaces" :> QueryParam "status" Kernel.Prelude.Text
    :> QueryParam
         "requestorId"
         Kernel.Prelude.Text
    :> QueryParam "requestorRole" Domain.Types.MerchantOnboarding.RequestorRole
    :> Get ('[JSON]) [Domain.Types.TicketPlace.TicketPlace]

type GetTicketsTicketdashboardTicketplaceSubPlaces =
  "ticketdashboard" :> "ticketplace"
    :> Capture
         "ticketPlaceId"
         (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
    :> "subPlaces"
    :> Get ('[JSON]) [Domain.Types.TicketSubPlace.TicketSubPlace]

type PostTicketsTicketdashboardTicketplaceUpdateSubPlaces =
  "ticketdashboard" :> "ticketplace"
    :> Capture
         "ticketPlaceId"
         (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
    :> "updateSubPlaces"
    :> ReqBody ('[JSON]) [Domain.Types.TicketSubPlace.TicketSubPlace]
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess

type GetTicketFleetVehicles =
  "ticket" :> "places"
    :> Capture
         "placeId"
         (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
    :> "fleet"
    :> "VehicleAssociation"
    :> "list"
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "searchString"
         Kernel.Prelude.Text
    :> Get
         ('[JSON])
         [API.Types.UI.TicketService.TicketFleetVehicleResp]

type GetTicketFleetVehiclesV2 =
  "ticket" :> "places"
    :> Capture
         "placeId"
         (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
    :> "fleet"
    :> "VehicleAssociation"
    :> "list"
    :> "v2"
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "searchString"
         Kernel.Prelude.Text
    :> Get
         ('[JSON])
         [API.Types.UI.TicketService.TicketFleetVehicleResp]

type PostTicketBookingsVerifyV2 =
  "tickets" :> Capture "personServiceId" (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)
    :> Capture
         "ticketServiceShortId"
         (Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService)
    :> "verify"
    :> "v2"
    :> ReqBody
         ('[JSON])
         API.Types.UI.TicketService.TicketServiceVerificationReq
    :> Post
         ('[JSON])
         API.Types.UI.TicketService.TicketServiceVerificationResp

type PostTicketPlacesBook =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "book"
    :> ReqBody
         ('[JSON])
         API.Types.UI.TicketService.TicketBookingReq
    :> Post ('[JSON]) Kernel.External.Payment.Interface.Types.CreateOrderResp

type GetTicketPlaces = "ticket" :> "places" :> QueryParam "placeType" Domain.Types.TicketPlace.PlaceType :> Get ('[JSON]) [Domain.Types.TicketPlace.TicketPlace]

type GetTicketPlaceServices =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "services"
    :> QueryParam
         "date"
         Data.Time.Day
    :> QueryParam "subPlaceId" (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace)
    :> Get
         ('[JSON])
         [API.Types.UI.TicketService.TicketServiceResp]

type GetTicketBookingDetails =
  "ticket" :> "booking" :> Capture "bookingShortId" (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking)
    :> Get
         ('[JSON])
         API.Types.UI.TicketService.TicketBookingDetails

type GetTicketsDashboardBookingStatus =
  "dashboard" :> "booking" :> Capture "userPhoneNumber" Kernel.Prelude.Text
    :> Capture
         "bookingShortId"
         (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking)
    :> "status"
    :> Get ('[JSON]) Domain.Types.TicketBooking.BookingStatus

type GetAllTicketBookings =
  "ticket" :> "bookings" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int
    :> QueryParam
         "status"
         Domain.Types.TicketBooking.BookingStatus
    :> Get ('[JSON]) [API.Types.UI.TicketService.TicketBookingAPIEntityV2]

type PostTicketBookingCashCollect =
  "ticket" :> "booking" :> Capture "bookingShortId" (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking) :> "cashCollect"
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess

type PostTicketPlacesDirectBook =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "directBook"
    :> ReqBody
         ('[JSON])
         API.Types.UI.TicketService.DirectTicketBookingReq
    :> Post ('[JSON]) API.Types.UI.TicketService.DirectTicketBookingResp

type GetTicketPlaceBookings =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "bookings" :> "list"
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam "offset" Kernel.Prelude.Int
    :> QueryParam "from" Kernel.Prelude.UTCTime
    :> QueryParam
         "to"
         Kernel.Prelude.UTCTime
    :> QueryParam
         "serviceId"
         (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)
    :> QueryParam
         "entryStatus"
         API.Types.UI.TicketService.ParkingEntryStatus
    :> QueryParam
         "vehicleNumber"
         Kernel.Prelude.Text
    :> QueryParam
         "categoryId"
         (Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory)
    :> QueryParam
         "live"
         Kernel.Prelude.Bool
    :> MandatoryQueryParam
         "status"
         Domain.Types.TicketBooking.BookingStatus
    :> Get
         ('[JSON])
         API.Types.UI.TicketService.TicketPlaceBookingList

type GetTicketServiceOccupancy =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "services"
    :> Capture
         "serviceId"
         (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)
    :> "occupancy"
    :> Get ('[JSON]) TicketServiceOccupancyResp

type GetTicketPlaceRevenue =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "revenue"
    :> MandatoryQueryParam
         "from"
         Data.Time.Day
    :> MandatoryQueryParam "to" Data.Time.Day
    :> Get ('[JSON]) [TicketServiceRevenue]

type GetTicketCityRevenue =
  "ticket" :> "revenue" :> QueryParam "placeType" Domain.Types.TicketPlace.PlaceType :> MandatoryQueryParam "from" Data.Time.Day
    :> MandatoryQueryParam
         "to"
         Data.Time.Day
    :> Get ('[JSON]) [TicketServiceRevenue]

type PostTicketPlacePlateOcr =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "plateOcr"
    :> ReqBody
         ('[JSON])
         ParkingPlateOcrReq
    :> Post ('[JSON]) ParkingPlateOcrResp

type PostTicketPlaceViolationMedia =
  "ticket" :> "places"
    :> Capture
         "placeId"
         (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
    :> "violations"
    :> "media"
    :> Kernel.ServantMultipart.MultipartForm
         Kernel.ServantMultipart.Tmp
         IssueManagement.Common.UI.Issue.IssueMediaUploadReq
    :> Post
         ('[JSON])
         IssueManagement.Common.UI.Issue.IssueMediaUploadRes

type PostTicketPlaceViolations =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "violations"
    :> ReqBody
         ('[JSON])
         ParkingViolationReq
    :> Post ('[JSON]) ParkingViolation

type GetTicketPlaceViolations =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "violations"
    :> QueryParam
         "status"
         Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus
    :> QueryParam "from" Kernel.Prelude.UTCTime
    :> QueryParam
         "to"
         Kernel.Prelude.UTCTime
    :> QueryParam
         "serviceId"
         (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)
    :> QueryParam
         "vehicleNumber"
         Kernel.Prelude.Text
    :> QueryParam
         "violationType"
         Domain.Types.Alert.VehicleViolation.VehicleViolationType
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get
         ('[JSON])
         [ParkingViolation]

type GetTicketPlaceViolation =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "violations"
    :> Capture
         "violationId"
         (Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert)
    :> Get ('[JSON]) ParkingViolation

type PostTicketPlaceViolationRespond =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "violations"
    :> Capture
         "violationId"
         (Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert)
    :> "respond"
    :> ReqBody
         ('[JSON])
         ParkingViolationRespondReq
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess

type GetTicketCityViolations =
  "ticket" :> "violations" :> QueryParam "status" Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus
    :> QueryParam
         "from"
         Kernel.Prelude.UTCTime
    :> QueryParam "to" Kernel.Prelude.UTCTime
    :> QueryParam "vehicleNumber" Kernel.Prelude.Text
    :> QueryParam
         "violationType"
         Domain.Types.Alert.VehicleViolation.VehicleViolationType
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get
         ('[JSON])
         [ParkingViolation]

type PostTicketPlaceDuties =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "duties"
    :> ReqBody
         ('[JSON])
         ParkingDutyCreateReq
    :> Post ('[JSON]) [ParkingDuty]

type GetTicketPlaceDuties =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "duties"
    :> MandatoryQueryParam
         "from"
         Kernel.Prelude.UTCTime
    :> MandatoryQueryParam "to" Kernel.Prelude.UTCTime
    :> Get ('[JSON]) [ParkingDuty]

type GetTicketPlaceDutyOptions =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "duties" :> "options"
    :> Get
         ('[JSON])
         ParkingDutyOptions

type PostTicketPlaceDutyUpdate =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "duties"
    :> Capture
         "dutyId"
         (Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert)
    :> "update"
    :> ReqBody
         ('[JSON])
         ParkingDutyUpdateReq
    :> Post
         ('[JSON])
         ParkingDuty

type PostTicketPlaceDutyCheckIn =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "duties"
    :> Capture
         "dutyId"
         (Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert)
    :> "checkIn"
    :> ReqBody
         ('[JSON])
         ParkingDutyCheckInReq
    :> Post
         ('[JSON])
         ParkingDuty

type PostTicketPlaceDutyCheckOut =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "duties"
    :> Capture
         "dutyId"
         (Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert)
    :> "checkOut"
    :> ReqBody
         ('[JSON])
         ParkingDutyCheckOutReq
    :> Post
         ('[JSON])
         ParkingDuty

type GetTicketPlaceTowings =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "towing"
    :> QueryParam
         "status"
         VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus
    :> QueryParam "vehicleNumber" Kernel.Prelude.Text
    :> QueryParam
         "agentId"
         Kernel.Prelude.Text
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "withAgents"
         Kernel.Prelude.Bool
    :> Get
         ('[JSON])
         RecoveryListResp

type GetTicketPlaceTowingAgencies =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "towing" :> "agencies"
    :> Get
         ('[JSON])
         RecoveryAgenciesResp

type GetTicketPlaceTowing =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "towing"
    :> Capture
         "recoveryId"
         (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
    :> Get ('[JSON]) RecoveryDetail

type PostTicketPlaceTowingManage =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "towing"
    :> Capture
         "recoveryId"
         (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
    :> "manage"
    :> ReqBody
         ('[JSON])
         RecoveryManageReq
    :> Post
         ('[JSON])
         RecoveryManageResp

type PostTicketPlaceTowingAgency =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "towing"
    :> Capture
         "recoveryId"
         (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
    :> "agency"
    :> ReqBody
         ('[JSON])
         RecoveryAgencyReq
    :> Post
         ('[JSON])
         RecoveryResp

type PostTicketPlaceTowingField =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "towing"
    :> Capture
         "recoveryId"
         (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
    :> "field"
    :> ReqBody
         ('[JSON])
         RecoveryFieldReq
    :> Post
         ('[JSON])
         RecoveryFieldResp

type PostTicketPlaceTowingWaiveFee =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "towing"
    :> Capture
         "recoveryId"
         (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
    :> "waiveFee"
    :> ReqBody
         ('[JSON])
         RecoveryWaiveReq
    :> Post
         ('[JSON])
         RecoveryResp

type GetTicketPlaceClampings =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "clamping"
    :> QueryParam
         "status"
         VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus
    :> QueryParam "vehicleNumber" Kernel.Prelude.Text
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get
         ('[JSON])
         RecoveryListResp

type GetTicketPlaceClamping =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "clamping"
    :> Capture
         "recoveryId"
         (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
    :> Get ('[JSON]) RecoveryDetail

type PostTicketPlaceClampingManage =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "clamping"
    :> Capture
         "recoveryId"
         (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
    :> "manage"
    :> ReqBody
         ('[JSON])
         RecoveryManageReq
    :> Post
         ('[JSON])
         RecoveryManageResp

type PostTicketPlaceClampingField =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "clamping"
    :> Capture
         "recoveryId"
         (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
    :> "field"
    :> ReqBody
         ('[JSON])
         RecoveryFieldReq
    :> Post
         ('[JSON])
         RecoveryFieldResp

type PostTicketPlaceClampingWaiveFee =
  "ticket" :> "places" :> Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace) :> "clamping"
    :> Capture
         "recoveryId"
         (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
    :> "waiveFee"
    :> ReqBody
         ('[JSON])
         RecoveryWaiveReq
    :> Post
         ('[JSON])
         RecoveryResp

data TicketsUserActionType
  = POST_TICKETS_VERIFY
  | POST_TICKETS_SERVICES
  | GET_TICKETS_PLACES
  | POST_TICKETS_UPDATE
  | POST_TICKETS_BOOKINGS_CANCEL
  | POST_TICKETS_SERVICE_CANCEL
  | GET_TICKETS_BOOKING_DETAILS
  | POST_TICKETS_TICKETDASHBOARD_REGISTER
  | POST_TICKETS_TICKETDASHBOARD_LOGIN_AUTH
  | POST_TICKETS_TICKETDASHBOARD_LOGIN_VERIFY
  | GET_TICKETS_TICKETDASHBOARD_AGREEMENT
  | GET_TICKETS_TICKETDASHBOARD_USER_INFO
  | GET_TICKETS_TICKETDASHBOARD_FILE
  | POST_TICKETS_TICKETDASHBOARD_SENDVERIFYOTP
  | GET_TICKETS_TICKETDASHBOARD_TICKETPLACE_INFO
  | POST_TICKETS_TICKETDASHBOARD_TICKETPLACE_UPDATE
  | GET_TICKETS_TICKETDASHBOARD_TICKETPLACES
  | GET_TICKETS_TICKETDASHBOARD_TICKETPLACE_SUB_PLACES
  | POST_TICKETS_TICKETDASHBOARD_TICKETPLACE_UPDATE_SUB_PLACES
  | GET_TICKET_FLEET_VEHICLES
  | GET_TICKET_FLEET_VEHICLES_V2
  | POST_TICKET_BOOKINGS_VERIFY_V2
  | POST_TICKET_PLACES_BOOK
  | GET_TICKET_PLACES
  | GET_TICKET_PLACE_SERVICES
  | GET_TICKET_BOOKING_DETAILS
  | GET_TICKETS_DASHBOARD_BOOKING_STATUS
  | GET_ALL_TICKET_BOOKINGS
  | POST_TICKET_BOOKING_CASH_COLLECT
  | POST_TICKET_PLACES_DIRECT_BOOK
  | GET_TICKET_PLACE_BOOKINGS
  | GET_TICKET_SERVICE_OCCUPANCY
  | GET_TICKET_PLACE_REVENUE
  | GET_TICKET_CITY_REVENUE
  | POST_TICKET_PLACE_PLATE_OCR
  | POST_TICKET_PLACE_VIOLATION_MEDIA
  | POST_TICKET_PLACE_VIOLATIONS
  | GET_TICKET_PLACE_VIOLATIONS
  | GET_TICKET_PLACE_VIOLATION
  | POST_TICKET_PLACE_VIOLATION_RESPOND
  | GET_TICKET_CITY_VIOLATIONS
  | POST_TICKET_PLACE_DUTIES
  | GET_TICKET_PLACE_DUTIES
  | GET_TICKET_PLACE_DUTY_OPTIONS
  | POST_TICKET_PLACE_DUTY_UPDATE
  | POST_TICKET_PLACE_DUTY_CHECK_IN
  | POST_TICKET_PLACE_DUTY_CHECK_OUT
  | GET_TICKET_PLACE_TOWINGS
  | GET_TICKET_PLACE_TOWING_AGENCIES
  | GET_TICKET_PLACE_TOWING
  | POST_TICKET_PLACE_TOWING_MANAGE
  | POST_TICKET_PLACE_TOWING_AGENCY
  | POST_TICKET_PLACE_TOWING_FIELD
  | POST_TICKET_PLACE_TOWING_WAIVE_FEE
  | GET_TICKET_PLACE_CLAMPINGS
  | GET_TICKET_PLACE_CLAMPING
  | POST_TICKET_PLACE_CLAMPING_MANAGE
  | POST_TICKET_PLACE_CLAMPING_FIELD
  | POST_TICKET_PLACE_CLAMPING_WAIVE_FEE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum (''ParkingDutyAttendance))

$(mkHttpInstancesForEnum (''RecoveryManageAction))

$(mkHttpInstancesForEnum (''RecoveryPaymentMethod))

$(Data.Singletons.TH.genSingletons [(''TicketsUserActionType)])
