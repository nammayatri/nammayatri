{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.Tickets where

import qualified "this" API.Types.UI.TicketService
import qualified Dashboard.Common
import qualified "shared-services" DashboardAlert.Domain.Types.DashboardAlert
import Data.Aeson
import qualified Data.ByteString.Lazy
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
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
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
import Servant.Client
import qualified VehicleRecovery.Domain.Types.VehicleRecovery

data ParkingViolation = ParkingViolation
  { createdAt :: Kernel.Prelude.UTCTime,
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
    peopleCategoryId :: Kernel.Types.Id.Id Domain.Types.ServicePeopleCategory.ServicePeopleCategory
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

data TowingAgenciesResp = TowingAgenciesResp {agencies :: [TowingAgencyView]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingAgencyReq = TowingAgencyReq {agencyId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets TowingAgencyReq where
  hideSecrets = Kernel.Prelude.identity

data TowingAgencyView = TowingAgencyView {coversPlace :: Kernel.Prelude.Bool, id :: Kernel.Prelude.Text, name :: Kernel.Prelude.Text, unrestricted :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingDetail = TowingDetail
  { assignedBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancelReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    destinationLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    destinationLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    fee :: TowingFeeView,
    payment :: TowingPaymentView,
    photoViews :: [TowingPhotoView],
    pickupLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    release :: Kernel.Prelude.Maybe TowingReleaseView,
    request :: TowingSummary,
    timeline :: [TowingTimelineEntry],
    violation :: Kernel.Prelude.Maybe ParkingViolation
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingFeeView = TowingFeeView
  { parkingFine :: Kernel.Types.Common.HighPrecMoney,
    storageDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    storageFeePerDay :: Kernel.Types.Common.HighPrecMoney,
    total :: Kernel.Types.Common.HighPrecMoney,
    towingFee :: Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingFieldReq = TowingFieldReq {newPhotos :: [TowingPhotoReq], status :: Kernel.Prelude.Maybe VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets TowingFieldReq where
  hideSecrets = Kernel.Prelude.identity

data TowingFieldResp = TowingFieldResp {photosAdded :: Kernel.Prelude.Int, request :: TowingSummary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingListResp = TowingListResp {requests :: [TowingSummary], summary :: Dashboard.Common.Summary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingManageAction
  = Accept
  | Assign
  | Cancel
  | Pay
  | Release
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data TowingManageReq = TowingManageReq
  { action :: TowingManageAction,
    agentId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    destinationLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    destinationLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    destinationName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    payerPhone :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentMethod :: Kernel.Prelude.Maybe TowingPaymentMethod,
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

instance Kernel.Types.HideSecrets.HideSecrets TowingManageReq where
  hideSecrets = Kernel.Prelude.identity

data TowingManageResp = TowingManageResp {orderResponse :: Kernel.Prelude.Maybe Kernel.External.Payment.Interface.Types.CreateOrderResp, request :: TowingSummary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingPaymentMethod
  = Online
  | Cash
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data TowingPaymentView = TowingPaymentView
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

data TowingPhotoReq = TowingPhotoReq
  { caption :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    lon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    mediaFileId :: Kernel.Prelude.Text,
    stage :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingPhotoView = TowingPhotoView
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

data TowingReleaseView = TowingReleaseView
  { idNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    idType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    name :: Kernel.Prelude.Text,
    phone :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    relation :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingResp = TowingResp {request :: TowingSummary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingSummary = TowingSummary
  { agencyId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    agentId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    deliveredAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    destinationName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery,
    paymentStatus :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryPaymentStatus,
    status :: VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus,
    totalFee :: Kernel.Types.Common.HighPrecMoney,
    truckRegistration :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNumber :: Kernel.Prelude.Text,
    vehicleType :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingTimelineEntry = TowingTimelineEntry {label :: Kernel.Prelude.Text, time :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TowingWaiveReq = TowingWaiveReq {reason :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets TowingWaiveReq where
  hideSecrets = Kernel.Prelude.identity

type API = (PostTicketsVerify :<|> (PostTicketsServices :<|> (GetTicketsPlaces :<|> (PostTicketsUpdate :<|> (PostTicketsBookingsCancel :<|> (PostTicketsServiceCancel :<|> (GetTicketsBookingDetails :<|> (PostTicketsTicketdashboardRegister :<|> (PostTicketsTicketdashboardLoginAuth :<|> (PostTicketsTicketdashboardLoginVerify :<|> (GetTicketsTicketdashboardAgreement :<|> (GetTicketsTicketdashboardUserInfo :<|> (GetTicketsTicketdashboardFile :<|> (PostTicketsTicketdashboardSendverifyotp :<|> (GetTicketsTicketdashboardTicketplaceInfo :<|> (PostTicketsTicketdashboardTicketplaceUpdate :<|> (GetTicketsTicketdashboardTicketplaces :<|> (GetTicketsTicketdashboardTicketplaceSubPlaces :<|> (PostTicketsTicketdashboardTicketplaceUpdateSubPlaces :<|> (GetTicketFleetVehicles :<|> (GetTicketFleetVehiclesV2 :<|> (PostTicketBookingsVerifyV2 :<|> (PostTicketPlacesBookHelper :<|> (GetTicketPlaces :<|> (GetTicketPlaceServices :<|> (GetTicketBookingDetails :<|> (GetTicketsDashboardBookingStatus :<|> (GetAllTicketBookings :<|> (PostTicketBookingCashCollect :<|> (PostTicketPlacesDirectBookHelper :<|> (GetTicketPlaceBookings :<|> (GetTicketServiceOccupancy :<|> (GetTicketPlaceRevenue :<|> (GetTicketCityRevenue :<|> (PostTicketPlaceViolationMedia :<|> (PostTicketPlaceViolationsHelper :<|> (GetTicketPlaceViolations :<|> (GetTicketPlaceViolation :<|> (PostTicketPlaceViolationRespondHelper :<|> (GetTicketCityViolations :<|> (GetTicketPlaceTowingsHelper :<|> (GetTicketPlaceTowingsMineHelper :<|> (GetTicketPlaceTowingAgencies :<|> (GetTicketPlaceTowingHelper :<|> (PostTicketPlaceTowingManageHelper :<|> (PostTicketPlaceTowingAgencyHelper :<|> (PostTicketPlaceTowingMedia :<|> (PostTicketPlaceTowingFieldHelper :<|> PostTicketPlaceTowingWaiveFeeHelper))))))))))))))))))))))))))))))))))))))))))))))))

type PostTicketsVerify =
  "tickets"
    :> ( Capture "personServiceId" (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)
           :> ( Capture
                  "ticketBookingShortId"
                  (Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService)
                  :> ( "verify"
                         :> ( QueryParam
                                "fleetOwnerId"
                                Kernel.Prelude.Text
                                :> ( QueryParam
                                       "vehicleId"
                                       Kernel.Prelude.Text
                                       :> Post
                                            ('[JSON])
                                            API.Types.UI.TicketService.TicketServiceVerificationResp
                                   )
                            )
                     )
              )
       )

type PostTicketsServices =
  Capture "ticketPlaceId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
    :> ( "services"
           :> ( QueryParam "date" Data.Time.Day
                  :> ( QueryParam
                         "subPlaceId"
                         (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace)
                         :> Post
                              ('[JSON])
                              [API.Types.UI.TicketService.TicketServiceResp]
                     )
              )
       )

type GetTicketsPlaces = "places" :> Get ('[JSON]) [Domain.Types.TicketPlace.TicketPlace]

type PostTicketsUpdate = "update" :> (ReqBody ('[JSON]) API.Types.UI.TicketService.TicketBookingUpdateSeatsReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)

type PostTicketsBookingsCancel = "bookings" :> ("cancel" :> (ReqBody ('[JSON]) API.Types.UI.TicketService.TicketBookingCancelReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type PostTicketsServiceCancel = "service" :> ("cancel" :> (ReqBody ('[JSON]) API.Types.UI.TicketService.TicketServiceCancelReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type GetTicketsBookingDetails =
  "booking"
    :> ( Capture "ticketBookingShortId" (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking)
           :> ( "details"
                  :> Get
                       ('[JSON])
                       API.Types.UI.TicketService.TicketBookingDetails
              )
       )

type PostTicketsTicketdashboardRegister = "ticketdashboard" :> ("register" :> (ReqBody ('[JSON]) TicketDashboardRegisterReq :> Post ('[JSON]) TicketDashboardRegisterResp))

type PostTicketsTicketdashboardLoginAuth = "ticketdashboard" :> ("login" :> ("auth" :> (ReqBody ('[JSON]) TicketDashboardLoginReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)))

type PostTicketsTicketdashboardLoginVerify = "ticketdashboard" :> ("login" :> ("verify" :> (ReqBody ('[JSON]) TicketDashboardLoginReq :> Post ('[JSON]) TicketDashboardLoginResp)))

type GetTicketsTicketdashboardAgreement = "ticketdashboard" :> ("agreement" :> (Capture "templateName" Kernel.Prelude.Text :> Get ('[JSON]) TicketDashboardAgreementTemplateResp))

type GetTicketsTicketdashboardUserInfo =
  "ticketdashboard"
    :> ( "user"
           :> ( "info"
                  :> ( QueryParam "requestorId" Kernel.Prelude.Text
                         :> ( QueryParam
                                "userRole"
                                Domain.Types.MerchantOnboarding.RequestorRole
                                :> ( QueryParam "requestorRole" Domain.Types.MerchantOnboarding.RequestorRole
                                       :> Get
                                            ('[JSON])
                                            TicketDashboardUserInfo
                                   )
                            )
                     )
              )
       )

type GetTicketsTicketdashboardFile =
  "ticketdashboard"
    :> ( "file"
           :> ( Capture "fileId" Kernel.Prelude.Text
                  :> ( QueryParam "requestorId" Kernel.Prelude.Text
                         :> ( QueryParam
                                "requestorRole"
                                Domain.Types.MerchantOnboarding.RequestorRole
                                :> Get ('[JSON]) Domain.Types.MerchantOnboarding.GetFileResponse
                            )
                     )
              )
       )

type PostTicketsTicketdashboardSendverifyotp = "ticketdashboard" :> ("sendverifyotp" :> (ReqBody ('[JSON]) SendVerifyOtpReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type GetTicketsTicketdashboardTicketplaceInfo =
  "ticketdashboard"
    :> ( "ticketplace"
           :> ( Capture
                  "ticketPlaceId"
                  (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "info"
                         :> ( QueryParam "requestorId" Kernel.Prelude.Text
                                :> ( QueryParam
                                       "requestorRole"
                                       Domain.Types.MerchantOnboarding.RequestorRole
                                       :> Get
                                            ('[JSON])
                                            Domain.Types.TicketDashboard.TicketPlaceDashboardDetails
                                   )
                            )
                     )
              )
       )

type PostTicketsTicketdashboardTicketplaceUpdate =
  "ticketdashboard"
    :> ( "ticketplace"
           :> ( "update"
                  :> ( QueryParam "requestorId" Kernel.Prelude.Text
                         :> ( QueryParam
                                "requestorRole"
                                Domain.Types.MerchantOnboarding.RequestorRole
                                :> ( ReqBody
                                       ('[JSON])
                                       Domain.Types.TicketDashboard.TicketPlaceDashboardDetails
                                       :> Post
                                            ('[JSON])
                                            Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

type GetTicketsTicketdashboardTicketplaces =
  "ticketdashboard"
    :> ( "ticketplaces"
           :> ( QueryParam "status" Kernel.Prelude.Text
                  :> ( QueryParam
                         "requestorId"
                         Kernel.Prelude.Text
                         :> (QueryParam "requestorRole" Domain.Types.MerchantOnboarding.RequestorRole :> Get ('[JSON]) [Domain.Types.TicketPlace.TicketPlace])
                     )
              )
       )

type GetTicketsTicketdashboardTicketplaceSubPlaces =
  "ticketdashboard"
    :> ( "ticketplace"
           :> ( Capture
                  "ticketPlaceId"
                  (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ("subPlaces" :> Get ('[JSON]) [Domain.Types.TicketSubPlace.TicketSubPlace])
              )
       )

type PostTicketsTicketdashboardTicketplaceUpdateSubPlaces =
  "ticketdashboard"
    :> ( "ticketplace"
           :> ( Capture
                  "ticketPlaceId"
                  (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "updateSubPlaces"
                         :> ( ReqBody ('[JSON]) [Domain.Types.TicketSubPlace.TicketSubPlace]
                                :> Post
                                     ('[JSON])
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type GetTicketFleetVehicles =
  "ticket"
    :> ( "places"
           :> ( Capture
                  "placeId"
                  (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "fleet"
                         :> ( "VehicleAssociation"
                                :> ( "list"
                                       :> ( QueryParam "limit" Kernel.Prelude.Int
                                              :> ( QueryParam
                                                     "offset"
                                                     Kernel.Prelude.Int
                                                     :> ( QueryParam
                                                            "searchString"
                                                            Kernel.Prelude.Text
                                                            :> Get
                                                                 ('[JSON])
                                                                 [API.Types.UI.TicketService.TicketFleetVehicleResp]
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetTicketFleetVehiclesV2 =
  "ticket"
    :> ( "places"
           :> ( Capture
                  "placeId"
                  (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "fleet"
                         :> ( "VehicleAssociation"
                                :> ( "list"
                                       :> ( "v2"
                                              :> ( QueryParam "limit" Kernel.Prelude.Int
                                                     :> ( QueryParam
                                                            "offset"
                                                            Kernel.Prelude.Int
                                                            :> ( QueryParam
                                                                   "searchString"
                                                                   Kernel.Prelude.Text
                                                                   :> Get
                                                                        ('[JSON])
                                                                        [API.Types.UI.TicketService.TicketFleetVehicleResp]
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostTicketBookingsVerifyV2 =
  "tickets"
    :> ( Capture "personServiceId" (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)
           :> ( Capture
                  "ticketServiceShortId"
                  (Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService)
                  :> ( "verify"
                         :> ( "v2"
                                :> ( ReqBody
                                       ('[JSON])
                                       API.Types.UI.TicketService.TicketServiceVerificationReq
                                       :> Post
                                            ('[JSON])
                                            API.Types.UI.TicketService.TicketServiceVerificationResp
                                   )
                            )
                     )
              )
       )

type PostTicketPlacesBook =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "book"
                         :> ( ReqBody
                                ('[JSON])
                                API.Types.UI.TicketService.TicketBookingReq
                                :> Post ('[JSON]) Kernel.External.Payment.Interface.Types.CreateOrderResp
                            )
                     )
              )
       )

type PostTicketPlacesBookHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "book"
                         :> ( QueryParam
                                "requestorId"
                                Kernel.Prelude.Text
                                :> ( ReqBody ('[JSON]) API.Types.UI.TicketService.TicketBookingReq
                                       :> Post
                                            ('[JSON])
                                            Kernel.External.Payment.Interface.Types.CreateOrderResp
                                   )
                            )
                     )
              )
       )

type GetTicketPlaces = "ticket" :> ("places" :> (QueryParam "placeType" Domain.Types.TicketPlace.PlaceType :> Get ('[JSON]) [Domain.Types.TicketPlace.TicketPlace]))

type GetTicketPlaceServices =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "services"
                         :> ( QueryParam
                                "date"
                                Data.Time.Day
                                :> ( QueryParam "subPlaceId" (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace)
                                       :> Get
                                            ('[JSON])
                                            [API.Types.UI.TicketService.TicketServiceResp]
                                   )
                            )
                     )
              )
       )

type GetTicketBookingDetails =
  "ticket"
    :> ( "booking"
           :> ( Capture "bookingShortId" (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking)
                  :> Get
                       ('[JSON])
                       API.Types.UI.TicketService.TicketBookingDetails
              )
       )

type GetTicketsDashboardBookingStatus =
  "dashboard"
    :> ( "booking"
           :> ( Capture "userPhoneNumber" Kernel.Prelude.Text
                  :> ( Capture
                         "bookingShortId"
                         (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking)
                         :> ("status" :> Get ('[JSON]) Domain.Types.TicketBooking.BookingStatus)
                     )
              )
       )

type GetAllTicketBookings =
  "ticket"
    :> ( "bookings"
           :> ( QueryParam "limit" Kernel.Prelude.Int
                  :> ( QueryParam "offset" Kernel.Prelude.Int
                         :> ( QueryParam
                                "status"
                                Domain.Types.TicketBooking.BookingStatus
                                :> Get ('[JSON]) [API.Types.UI.TicketService.TicketBookingAPIEntityV2]
                            )
                     )
              )
       )

type PostTicketBookingCashCollect =
  "ticket"
    :> ( "booking"
           :> ( Capture "bookingShortId" (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking)
                  :> ( "cashCollect"
                         :> Post
                              ('[JSON])
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostTicketPlacesDirectBook =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "directBook"
                         :> ( ReqBody
                                ('[JSON])
                                API.Types.UI.TicketService.DirectTicketBookingReq
                                :> Post ('[JSON]) API.Types.UI.TicketService.DirectTicketBookingResp
                            )
                     )
              )
       )

type PostTicketPlacesDirectBookHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "directBook"
                         :> ( QueryParam
                                "requestorId"
                                Kernel.Prelude.Text
                                :> ( ReqBody ('[JSON]) API.Types.UI.TicketService.DirectTicketBookingReq
                                       :> Post
                                            ('[JSON])
                                            API.Types.UI.TicketService.DirectTicketBookingResp
                                   )
                            )
                     )
              )
       )

type GetTicketPlaceBookings =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "bookings"
                         :> ( "list"
                                :> ( QueryParam
                                       "limit"
                                       Kernel.Prelude.Int
                                       :> ( QueryParam "offset" Kernel.Prelude.Int
                                              :> ( QueryParam "from" Kernel.Prelude.UTCTime
                                                     :> ( QueryParam
                                                            "to"
                                                            Kernel.Prelude.UTCTime
                                                            :> ( QueryParam
                                                                   "serviceId"
                                                                   (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)
                                                                   :> ( QueryParam
                                                                          "entryStatus"
                                                                          API.Types.UI.TicketService.ParkingEntryStatus
                                                                          :> ( MandatoryQueryParam
                                                                                 "status"
                                                                                 Domain.Types.TicketBooking.BookingStatus
                                                                                 :> Get
                                                                                      ('[JSON])
                                                                                      API.Types.UI.TicketService.TicketPlaceBookingList
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetTicketServiceOccupancy =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "services"
                         :> ( Capture
                                "serviceId"
                                (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)
                                :> ("occupancy" :> Get ('[JSON]) TicketServiceOccupancyResp)
                            )
                     )
              )
       )

type GetTicketPlaceRevenue =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "revenue"
                         :> ( MandatoryQueryParam
                                "from"
                                Data.Time.Day
                                :> (MandatoryQueryParam "to" Data.Time.Day :> Get ('[JSON]) [TicketServiceRevenue])
                            )
                     )
              )
       )

type GetTicketCityRevenue =
  "ticket"
    :> ( "revenue"
           :> ( QueryParam "placeType" Domain.Types.TicketPlace.PlaceType
                  :> ( MandatoryQueryParam "from" Data.Time.Day
                         :> ( MandatoryQueryParam
                                "to"
                                Data.Time.Day
                                :> Get ('[JSON]) [TicketServiceRevenue]
                            )
                     )
              )
       )

type PostTicketPlaceViolationMedia =
  "ticket"
    :> ( "places"
           :> ( Capture
                  "placeId"
                  (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "violations"
                         :> ( "media"
                                :> ( Kernel.ServantMultipart.MultipartForm
                                       Kernel.ServantMultipart.Tmp
                                       IssueManagement.Common.UI.Issue.IssueMediaUploadReq
                                       :> Post
                                            ('[JSON])
                                            IssueManagement.Common.UI.Issue.IssueMediaUploadRes
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceViolations =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "violations"
                         :> ( ReqBody
                                ('[JSON])
                                ParkingViolationReq
                                :> Post ('[JSON]) ParkingViolation
                            )
                     )
              )
       )

type PostTicketPlaceViolationsHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "violations"
                         :> ( QueryParam
                                "requestorId"
                                Kernel.Prelude.Text
                                :> (ReqBody ('[JSON]) ParkingViolationReq :> Post ('[JSON]) ParkingViolation)
                            )
                     )
              )
       )

type GetTicketPlaceViolations =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "violations"
                         :> ( QueryParam
                                "status"
                                Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus
                                :> ( QueryParam "from" Kernel.Prelude.UTCTime
                                       :> ( QueryParam
                                              "to"
                                              Kernel.Prelude.UTCTime
                                              :> ( QueryParam
                                                     "serviceId"
                                                     (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService)
                                                     :> ( QueryParam
                                                            "vehicleNumber"
                                                            Kernel.Prelude.Text
                                                            :> ( QueryParam
                                                                   "violationType"
                                                                   Domain.Types.Alert.VehicleViolation.VehicleViolationType
                                                                   :> ( QueryParam
                                                                          "limit"
                                                                          Kernel.Prelude.Int
                                                                          :> ( QueryParam
                                                                                 "offset"
                                                                                 Kernel.Prelude.Int
                                                                                 :> Get
                                                                                      ('[JSON])
                                                                                      [ParkingViolation]
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetTicketPlaceViolation =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "violations"
                         :> ( Capture
                                "violationId"
                                (Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert)
                                :> Get ('[JSON]) ParkingViolation
                            )
                     )
              )
       )

type PostTicketPlaceViolationRespond =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "violations"
                         :> ( Capture
                                "violationId"
                                (Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert)
                                :> ( "respond"
                                       :> ( ReqBody
                                              ('[JSON])
                                              ParkingViolationRespondReq
                                              :> Post
                                                   ('[JSON])
                                                   Kernel.Types.APISuccess.APISuccess
                                          )
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceViolationRespondHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "violations"
                         :> ( Capture
                                "violationId"
                                (Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert)
                                :> ( "respond"
                                       :> ( QueryParam
                                              "requestorId"
                                              Kernel.Prelude.Text
                                              :> ( ReqBody
                                                     ('[JSON])
                                                     ParkingViolationRespondReq
                                                     :> Post
                                                          ('[JSON])
                                                          Kernel.Types.APISuccess.APISuccess
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetTicketCityViolations =
  "ticket"
    :> ( "violations"
           :> ( QueryParam "status" Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus
                  :> ( QueryParam
                         "from"
                         Kernel.Prelude.UTCTime
                         :> ( QueryParam "to" Kernel.Prelude.UTCTime
                                :> ( QueryParam "vehicleNumber" Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "violationType"
                                              Domain.Types.Alert.VehicleViolation.VehicleViolationType
                                              :> ( QueryParam
                                                     "limit"
                                                     Kernel.Prelude.Int
                                                     :> ( QueryParam
                                                            "offset"
                                                            Kernel.Prelude.Int
                                                            :> Get
                                                                 ('[JSON])
                                                                 [ParkingViolation]
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetTicketPlaceTowings =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( QueryParam
                                "status"
                                VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus
                                :> ( QueryParam "vehicleNumber" Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "agentId"
                                              Kernel.Prelude.Text
                                              :> ( QueryParam
                                                     "limit"
                                                     Kernel.Prelude.Int
                                                     :> ( QueryParam
                                                            "offset"
                                                            Kernel.Prelude.Int
                                                            :> Get
                                                                 ('[JSON])
                                                                 TowingListResp
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetTicketPlaceTowingsHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( QueryParam
                                "status"
                                VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus
                                :> ( QueryParam "vehicleNumber" Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "agentId"
                                              Kernel.Prelude.Text
                                              :> ( QueryParam
                                                     "limit"
                                                     Kernel.Prelude.Int
                                                     :> ( QueryParam
                                                            "offset"
                                                            Kernel.Prelude.Int
                                                            :> ( QueryParam
                                                                   "requestorId"
                                                                   Kernel.Prelude.Text
                                                                   :> Get
                                                                        ('[JSON])
                                                                        TowingListResp
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetTicketPlaceTowingsMine =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( "mine"
                                :> ( QueryParam
                                       "status"
                                       VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus
                                       :> ( QueryParam "limit" Kernel.Prelude.Int
                                              :> ( QueryParam
                                                     "offset"
                                                     Kernel.Prelude.Int
                                                     :> Get
                                                          ('[JSON])
                                                          TowingListResp
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetTicketPlaceTowingsMineHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( "mine"
                                :> ( QueryParam
                                       "status"
                                       VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus
                                       :> ( QueryParam
                                              "limit"
                                              Kernel.Prelude.Int
                                              :> ( QueryParam
                                                     "offset"
                                                     Kernel.Prelude.Int
                                                     :> ( QueryParam
                                                            "requestorId"
                                                            Kernel.Prelude.Text
                                                            :> Get
                                                                 ('[JSON])
                                                                 TowingListResp
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetTicketPlaceTowingAgencies =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( "agencies"
                                :> Get
                                     ('[JSON])
                                     TowingAgenciesResp
                            )
                     )
              )
       )

type GetTicketPlaceTowing =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( Capture
                                "recoveryId"
                                (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
                                :> Get ('[JSON]) TowingDetail
                            )
                     )
              )
       )

type GetTicketPlaceTowingHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( Capture
                                "recoveryId"
                                (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
                                :> ( QueryParam
                                       "requestorId"
                                       Kernel.Prelude.Text
                                       :> Get
                                            ('[JSON])
                                            TowingDetail
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceTowingManage =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( Capture
                                "recoveryId"
                                (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
                                :> ( "manage"
                                       :> ( ReqBody
                                              ('[JSON])
                                              TowingManageReq
                                              :> Post
                                                   ('[JSON])
                                                   TowingManageResp
                                          )
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceTowingManageHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( Capture
                                "recoveryId"
                                (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
                                :> ( "manage"
                                       :> ( QueryParam
                                              "requestorId"
                                              Kernel.Prelude.Text
                                              :> ( ReqBody
                                                     ('[JSON])
                                                     TowingManageReq
                                                     :> Post
                                                          ('[JSON])
                                                          TowingManageResp
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceTowingAgency =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( Capture
                                "recoveryId"
                                (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
                                :> ( "agency"
                                       :> ( ReqBody
                                              ('[JSON])
                                              TowingAgencyReq
                                              :> Post
                                                   ('[JSON])
                                                   TowingResp
                                          )
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceTowingAgencyHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( Capture
                                "recoveryId"
                                (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
                                :> ( "agency"
                                       :> ( QueryParam
                                              "requestorId"
                                              Kernel.Prelude.Text
                                              :> ( ReqBody
                                                     ('[JSON])
                                                     TowingAgencyReq
                                                     :> Post
                                                          ('[JSON])
                                                          TowingResp
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceTowingMedia =
  "ticket"
    :> ( "places"
           :> ( Capture
                  "placeId"
                  (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( "media"
                                :> ( Kernel.ServantMultipart.MultipartForm
                                       Kernel.ServantMultipart.Tmp
                                       IssueManagement.Common.UI.Issue.IssueMediaUploadReq
                                       :> Post
                                            ('[JSON])
                                            IssueManagement.Common.UI.Issue.IssueMediaUploadRes
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceTowingField =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( Capture
                                "recoveryId"
                                (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
                                :> ( "field"
                                       :> ( ReqBody
                                              ('[JSON])
                                              TowingFieldReq
                                              :> Post
                                                   ('[JSON])
                                                   TowingFieldResp
                                          )
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceTowingFieldHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( Capture
                                "recoveryId"
                                (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
                                :> ( "field"
                                       :> ( QueryParam
                                              "requestorId"
                                              Kernel.Prelude.Text
                                              :> ( ReqBody
                                                     ('[JSON])
                                                     TowingFieldReq
                                                     :> Post
                                                          ('[JSON])
                                                          TowingFieldResp
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceTowingWaiveFee =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( Capture
                                "recoveryId"
                                (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
                                :> ( "waiveFee"
                                       :> ( ReqBody
                                              ('[JSON])
                                              TowingWaiveReq
                                              :> Post
                                                   ('[JSON])
                                                   TowingResp
                                          )
                                   )
                            )
                     )
              )
       )

type PostTicketPlaceTowingWaiveFeeHelper =
  "ticket"
    :> ( "places"
           :> ( Capture "placeId" (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
                  :> ( "towing"
                         :> ( Capture
                                "recoveryId"
                                (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery)
                                :> ( "waiveFee"
                                       :> ( QueryParam
                                              "requestorId"
                                              Kernel.Prelude.Text
                                              :> ( ReqBody
                                                     ('[JSON])
                                                     TowingWaiveReq
                                                     :> Post
                                                          ('[JSON])
                                                          TowingResp
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

data TicketsAPIs = TicketsAPIs
  { postTicketsVerify :: (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> (Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient API.Types.UI.TicketService.TicketServiceVerificationResp)))),
    postTicketsServices :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (Data.Time.Day) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace) -> EulerHS.Types.EulerClient [API.Types.UI.TicketService.TicketServiceResp]))),
    getTicketsPlaces :: (EulerHS.Types.EulerClient [Domain.Types.TicketPlace.TicketPlace]),
    postTicketsUpdate :: (API.Types.UI.TicketService.TicketBookingUpdateSeatsReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postTicketsBookingsCancel :: (API.Types.UI.TicketService.TicketBookingCancelReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postTicketsServiceCancel :: (API.Types.UI.TicketService.TicketServiceCancelReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getTicketsBookingDetails :: (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> EulerHS.Types.EulerClient API.Types.UI.TicketService.TicketBookingDetails),
    postTicketsTicketdashboardRegister :: (TicketDashboardRegisterReq -> EulerHS.Types.EulerClient TicketDashboardRegisterResp),
    postTicketsTicketdashboardLoginAuth :: (TicketDashboardLoginReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postTicketsTicketdashboardLoginVerify :: (TicketDashboardLoginReq -> EulerHS.Types.EulerClient TicketDashboardLoginResp),
    getTicketsTicketdashboardAgreement :: (Kernel.Prelude.Text -> EulerHS.Types.EulerClient TicketDashboardAgreementTemplateResp),
    getTicketsTicketdashboardUserInfo :: (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Domain.Types.MerchantOnboarding.RequestorRole) -> (Kernel.Prelude.Maybe (Domain.Types.MerchantOnboarding.RequestorRole) -> EulerHS.Types.EulerClient TicketDashboardUserInfo))),
    getTicketsTicketdashboardFile :: (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Domain.Types.MerchantOnboarding.RequestorRole) -> EulerHS.Types.EulerClient Domain.Types.MerchantOnboarding.GetFileResponse))),
    postTicketsTicketdashboardSendverifyotp :: (SendVerifyOtpReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getTicketsTicketdashboardTicketplaceInfo :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Domain.Types.MerchantOnboarding.RequestorRole) -> EulerHS.Types.EulerClient Domain.Types.TicketDashboard.TicketPlaceDashboardDetails))),
    postTicketsTicketdashboardTicketplaceUpdate :: (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Domain.Types.MerchantOnboarding.RequestorRole) -> (Domain.Types.TicketDashboard.TicketPlaceDashboardDetails -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess))),
    getTicketsTicketdashboardTicketplaces :: (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Domain.Types.MerchantOnboarding.RequestorRole) -> EulerHS.Types.EulerClient [Domain.Types.TicketPlace.TicketPlace]))),
    getTicketsTicketdashboardTicketplaceSubPlaces :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> EulerHS.Types.EulerClient [Domain.Types.TicketSubPlace.TicketSubPlace]),
    postTicketsTicketdashboardTicketplaceUpdateSubPlaces :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> ([Domain.Types.TicketSubPlace.TicketSubPlace] -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    getTicketFleetVehicles :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient [API.Types.UI.TicketService.TicketFleetVehicleResp])))),
    getTicketFleetVehiclesV2 :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient [API.Types.UI.TicketService.TicketFleetVehicleResp])))),
    postTicketBookingsVerifyV2 :: (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> (Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService -> (API.Types.UI.TicketService.TicketServiceVerificationReq -> EulerHS.Types.EulerClient API.Types.UI.TicketService.TicketServiceVerificationResp))),
    postTicketPlacesBook :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.TicketService.TicketBookingReq -> EulerHS.Types.EulerClient Kernel.External.Payment.Interface.Types.CreateOrderResp))),
    getTicketPlaces :: (Kernel.Prelude.Maybe (Domain.Types.TicketPlace.PlaceType) -> EulerHS.Types.EulerClient [Domain.Types.TicketPlace.TicketPlace]),
    getTicketPlaceServices :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (Data.Time.Day) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace) -> EulerHS.Types.EulerClient [API.Types.UI.TicketService.TicketServiceResp]))),
    getTicketBookingDetails :: (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> EulerHS.Types.EulerClient API.Types.UI.TicketService.TicketBookingDetails),
    getTicketsDashboardBookingStatus :: (Kernel.Prelude.Text -> (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> EulerHS.Types.EulerClient Domain.Types.TicketBooking.BookingStatus)),
    getAllTicketBookings :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Domain.Types.TicketBooking.BookingStatus) -> EulerHS.Types.EulerClient [API.Types.UI.TicketService.TicketBookingAPIEntityV2]))),
    postTicketBookingCashCollect :: (Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postTicketPlacesDirectBook :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.TicketService.DirectTicketBookingReq -> EulerHS.Types.EulerClient API.Types.UI.TicketService.DirectTicketBookingResp))),
    getTicketPlaceBookings :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService) -> (Kernel.Prelude.Maybe (API.Types.UI.TicketService.ParkingEntryStatus) -> (Domain.Types.TicketBooking.BookingStatus -> EulerHS.Types.EulerClient API.Types.UI.TicketService.TicketPlaceBookingList)))))))),
    getTicketServiceOccupancy :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> EulerHS.Types.EulerClient TicketServiceOccupancyResp)),
    getTicketPlaceRevenue :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Data.Time.Day -> (Data.Time.Day -> EulerHS.Types.EulerClient [TicketServiceRevenue]))),
    getTicketCityRevenue :: (Kernel.Prelude.Maybe (Domain.Types.TicketPlace.PlaceType) -> (Data.Time.Day -> (Data.Time.Day -> EulerHS.Types.EulerClient [TicketServiceRevenue]))),
    postTicketPlaceViolationMedia ::
      ( Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
        ( ( Data.ByteString.Lazy.ByteString,
            IssueManagement.Common.UI.Issue.IssueMediaUploadReq
          ) ->
          EulerHS.Types.EulerClient IssueManagement.Common.UI.Issue.IssueMediaUploadRes
        )
      ),
    postTicketPlaceViolations :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (ParkingViolationReq -> EulerHS.Types.EulerClient ParkingViolation))),
    getTicketPlaceViolations :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Domain.Types.Alert.VehicleViolation.VehicleViolationType) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> EulerHS.Types.EulerClient [ParkingViolation]))))))))),
    getTicketPlaceViolation :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert -> EulerHS.Types.EulerClient ParkingViolation)),
    postTicketPlaceViolationRespond :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (ParkingViolationRespondReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)))),
    getTicketCityViolations :: (Kernel.Prelude.Maybe (Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Domain.Types.Alert.VehicleViolation.VehicleViolationType) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> EulerHS.Types.EulerClient [ParkingViolation]))))))),
    getTicketPlaceTowings :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient TowingListResp))))))),
    getTicketPlaceTowingsMine :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Prelude.Maybe (VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient TowingListResp))))),
    getTicketPlaceTowingAgencies :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> EulerHS.Types.EulerClient TowingAgenciesResp),
    getTicketPlaceTowing :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient TowingDetail))),
    postTicketPlaceTowingManage :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (TowingManageReq -> EulerHS.Types.EulerClient TowingManageResp)))),
    postTicketPlaceTowingAgency :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (TowingAgencyReq -> EulerHS.Types.EulerClient TowingResp)))),
    postTicketPlaceTowingMedia ::
      ( Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
        ( ( Data.ByteString.Lazy.ByteString,
            IssueManagement.Common.UI.Issue.IssueMediaUploadReq
          ) ->
          EulerHS.Types.EulerClient IssueManagement.Common.UI.Issue.IssueMediaUploadRes
        )
      ),
    postTicketPlaceTowingField :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (TowingFieldReq -> EulerHS.Types.EulerClient TowingFieldResp)))),
    postTicketPlaceTowingWaiveFee :: (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> (Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (TowingWaiveReq -> EulerHS.Types.EulerClient TowingResp))))
  }

mkTicketsAPIs :: Client EulerHS.Types.EulerClient API -> TicketsAPIs
mkTicketsAPIs ticketsClient = (TicketsAPIs {..})
  where
    postTicketsVerify :<|> postTicketsServices :<|> getTicketsPlaces :<|> postTicketsUpdate :<|> postTicketsBookingsCancel :<|> postTicketsServiceCancel :<|> getTicketsBookingDetails :<|> postTicketsTicketdashboardRegister :<|> postTicketsTicketdashboardLoginAuth :<|> postTicketsTicketdashboardLoginVerify :<|> getTicketsTicketdashboardAgreement :<|> getTicketsTicketdashboardUserInfo :<|> getTicketsTicketdashboardFile :<|> postTicketsTicketdashboardSendverifyotp :<|> getTicketsTicketdashboardTicketplaceInfo :<|> postTicketsTicketdashboardTicketplaceUpdate :<|> getTicketsTicketdashboardTicketplaces :<|> getTicketsTicketdashboardTicketplaceSubPlaces :<|> postTicketsTicketdashboardTicketplaceUpdateSubPlaces :<|> getTicketFleetVehicles :<|> getTicketFleetVehiclesV2 :<|> postTicketBookingsVerifyV2 :<|> postTicketPlacesBook :<|> getTicketPlaces :<|> getTicketPlaceServices :<|> getTicketBookingDetails :<|> getTicketsDashboardBookingStatus :<|> getAllTicketBookings :<|> postTicketBookingCashCollect :<|> postTicketPlacesDirectBook :<|> getTicketPlaceBookings :<|> getTicketServiceOccupancy :<|> getTicketPlaceRevenue :<|> getTicketCityRevenue :<|> postTicketPlaceViolationMedia :<|> postTicketPlaceViolations :<|> getTicketPlaceViolations :<|> getTicketPlaceViolation :<|> postTicketPlaceViolationRespond :<|> getTicketCityViolations :<|> getTicketPlaceTowings :<|> getTicketPlaceTowingsMine :<|> getTicketPlaceTowingAgencies :<|> getTicketPlaceTowing :<|> postTicketPlaceTowingManage :<|> postTicketPlaceTowingAgency :<|> postTicketPlaceTowingMedia :<|> postTicketPlaceTowingField :<|> postTicketPlaceTowingWaiveFee = ticketsClient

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
  | POST_TICKET_PLACE_VIOLATION_MEDIA
  | POST_TICKET_PLACE_VIOLATIONS
  | GET_TICKET_PLACE_VIOLATIONS
  | GET_TICKET_PLACE_VIOLATION
  | POST_TICKET_PLACE_VIOLATION_RESPOND
  | GET_TICKET_CITY_VIOLATIONS
  | GET_TICKET_PLACE_TOWINGS
  | GET_TICKET_PLACE_TOWINGS_MINE
  | GET_TICKET_PLACE_TOWING_AGENCIES
  | GET_TICKET_PLACE_TOWING
  | POST_TICKET_PLACE_TOWING_MANAGE
  | POST_TICKET_PLACE_TOWING_AGENCY
  | POST_TICKET_PLACE_TOWING_MEDIA
  | POST_TICKET_PLACE_TOWING_FIELD
  | POST_TICKET_PLACE_TOWING_WAIVE_FEE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum (''TowingManageAction))

$(mkHttpInstancesForEnum (''TowingPaymentMethod))

$(Data.Singletons.TH.genSingletons [(''TicketsUserActionType)])
