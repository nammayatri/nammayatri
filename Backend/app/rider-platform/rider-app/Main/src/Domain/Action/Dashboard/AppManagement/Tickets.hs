module Domain.Action.Dashboard.AppManagement.Tickets
  ( postTicketsVerify,
    postTicketsServices,
    getTicketsPlaces,
    getTicketFleetVehicles,
    getTicketFleetVehiclesV2,
    postTicketsUpdate,
    postTicketsBookingsCancel,
    postTicketsServiceCancel,
    getTicketsBookingDetails,
    postTicketsTicketdashboardRegister,
    postTicketsTicketdashboardLoginAuth,
    postTicketsTicketdashboardLoginVerify,
    getTicketsTicketdashboardAgreement,
    getTicketsTicketdashboardUserInfo,
    getTicketsTicketdashboardFile,
    postTicketsTicketdashboardSendverifyotp,
    getTicketsTicketdashboardTicketplaceInfo,
    postTicketsTicketdashboardTicketplaceUpdate,
    getTicketsTicketdashboardTicketplaces,
    getTicketsTicketdashboardTicketplaceSubPlaces,
    postTicketsTicketdashboardTicketplaceUpdateSubPlaces,
    postTicketBookingsVerifyV2,
    postTicketPlacesBook,
    getTicketPlaces,
    getTicketPlaceServices,
    getTicketBookingDetails,
    getAllTicketBookings,
    postTicketBookingCashCollect,
    postTicketPlacesDirectBook,
    getTicketsDashboardBookingStatus,
    getTicketPlaceBookings,
    getTicketServiceOccupancy,
    getTicketPlaceRevenue,
    getTicketCityRevenue,
    postTicketPlacePlateOcr,
    postTicketPlaceViolationMedia,
    postTicketPlaceViolations,
    postTicketPlaceDuties,
    getTicketPlaceDuties,
    getTicketPlaceDutyOptions,
    postTicketPlaceDutyUpdate,
    postTicketPlaceDutyCheckIn,
    postTicketPlaceDutyCheckOut,
    getTicketPlaceViolations,
    getTicketPlaceViolation,
    postTicketPlaceViolationRespond,
    getTicketCityViolations,
    getTicketPlaceTowings,
    getTicketPlaceTowingAgencies,
    postTicketPlaceTowingAgency,
    getTicketPlaceTowing,
    postTicketPlaceTowingManage,
    postTicketPlaceTowingField,
    postTicketPlaceTowingWaiveFee,
    getTicketPlaceClampings,
    getTicketPlaceClamping,
    postTicketPlaceClampingManage,
    postTicketPlaceClampingField,
    postTicketPlaceClampingWaiveFee,
  )
where

import qualified API.Types.Dashboard.AppManagement.Tickets
import qualified API.Types.Dashboard.AppManagement.Tickets as API
import qualified "this" API.Types.UI.TicketService
import qualified DashboardAlert.Domain.Types.DashboardAlert
import qualified DashboardAlert.Domain.Types.DashboardAlert as DDA
import Data.List (nub, partition)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Time
import qualified Data.Time.Calendar
import qualified Domain.Action.UI.TicketDashboard
import qualified Domain.Action.UI.TicketService
import qualified Domain.Types.Alert.AlertRequestStatus
import qualified Domain.Types.Alert.AlertRequestStatus as DARS
import qualified Domain.Types.Alert.VehicleViolation as DVV
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.MerchantOnboarding
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ServiceCategory
import qualified "this" Domain.Types.TicketBooking
import qualified "this" Domain.Types.TicketBooking as DTTB
import qualified "this" Domain.Types.TicketBookingService
import qualified "this" Domain.Types.TicketBookingService as DTB
import qualified "this" Domain.Types.TicketDashboard
import qualified "this" Domain.Types.TicketPlace
import qualified "this" Domain.Types.TicketPlace as DTP
import qualified "this" Domain.Types.TicketService
import qualified "this" Domain.Types.TicketService as DTS
import qualified "this" Domain.Types.TicketSubPlace
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Common.UI.Issue
import qualified Kernel.External.Payment.Interface.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.ParkingDuty as Duty
import qualified SharedLogic.ParkingViolation as PV
import qualified SharedLogic.PlateOcr as PlateOcr
import qualified SharedLogic.Towing as Towing
import qualified SharedLogic.TowingAgency as TA
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.TicketBooking as QTB
import qualified Storage.Queries.TicketBookingService as QTBS
import qualified Storage.Queries.TicketPlace as QTicketPlace
import qualified Storage.Queries.TicketService as QTicketService
import Tools.Error
import qualified VehicleRecovery.Domain.Types.VehicleRecovery as DVR

postTicketsVerify ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketService.TicketService ->
  Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService ->
  Maybe Text ->
  Maybe Text ->
  Environment.Flow API.Types.UI.TicketService.TicketServiceVerificationResp
postTicketsVerify merchantShortId _opCity personServiceId ticketBookingServiceShortId mbFleetOwnerId mbVehicleId = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.postTicketBookingsVerify (Nothing, m.id) personServiceId ticketBookingServiceShortId mbFleetOwnerId mbVehicleId

postTicketsServices ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Kernel.Prelude.Maybe Data.Time.Calendar.Day ->
  Kernel.Prelude.Maybe
    (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace) ->
  Environment.Flow
    [API.Types.UI.TicketService.TicketServiceResp]
postTicketsServices merchantShortId _opCity ticketPlaceId date ticketSubPlaceId = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketPlacesServices (Nothing, m.id) ticketPlaceId date Nothing Nothing ticketSubPlaceId

getTicketsPlaces ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Environment.Flow [Domain.Types.TicketPlace.TicketPlace]
getTicketsPlaces merchantShortId _opCity = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketPlaces (Nothing, m.id)

getTicketFleetVehicles ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Environment.Flow [API.Types.UI.TicketService.TicketFleetVehicleResp]
getTicketFleetVehicles merchantShortId _opCity placeId mbLimit mbOffset mbSearchString = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketFleetVehicles (Nothing, m.id) placeId mbLimit mbOffset mbSearchString

postTicketsUpdate ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  API.Types.UI.TicketService.TicketBookingUpdateSeatsReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketsUpdate merchantShortId _opCity req = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.postTicketBookingsUpdateSeats (Nothing, m.id) req

postTicketsBookingsCancel ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  API.Types.UI.TicketService.TicketBookingCancelReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketsBookingsCancel merchantShortId _opCity req = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.postTicketBookingCancel (Nothing, m.id) req

postTicketsServiceCancel ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  API.Types.UI.TicketService.TicketServiceCancelReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketsServiceCancel merchantShortId _opCity req = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.postTicketServiceCancel (Nothing, m.id) req

getTicketsBookingDetails ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking ->
  Environment.Flow API.Types.UI.TicketService.TicketBookingDetails
getTicketsBookingDetails merchantShortId _opCity ticketBookingShortId = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketBookingsDetails (Nothing, m.id) ticketBookingShortId

postTicketsTicketdashboardRegister ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  API.Types.Dashboard.AppManagement.Tickets.TicketDashboardRegisterReq ->
  Environment.Flow API.Types.Dashboard.AppManagement.Tickets.TicketDashboardRegisterResp
postTicketsTicketdashboardRegister merchantShortId _opCity req = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.postTicketDashboardRegister m req

postTicketsTicketdashboardLoginAuth ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  API.Types.Dashboard.AppManagement.Tickets.TicketDashboardLoginReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketsTicketdashboardLoginAuth merchantShortId _opCity req = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.postTicketDashboardLoginAuth m req

postTicketsTicketdashboardLoginVerify ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  API.Types.Dashboard.AppManagement.Tickets.TicketDashboardLoginReq ->
  Environment.Flow API.Types.Dashboard.AppManagement.Tickets.TicketDashboardLoginResp
postTicketsTicketdashboardLoginVerify merchantShortId _opCity req = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.postTicketDashboardLoginVerify m req

getTicketsTicketdashboardAgreement ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Environment.Flow API.Types.Dashboard.AppManagement.Tickets.TicketDashboardAgreementTemplateResp
getTicketsTicketdashboardAgreement merchantShortId _opCity templateName = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketDashboardAgreement m templateName

getTicketsTicketdashboardUserInfo ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole ->
  Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole ->
  Environment.Flow API.Types.Dashboard.AppManagement.Tickets.TicketDashboardUserInfo
getTicketsTicketdashboardUserInfo _merchantShortId _opCity mbuserId mbuserRole _ = do
  userId <- mbuserId & fromMaybeM (InvalidRequest "User ID is required")
  userRole <- mbuserRole & fromMaybeM (InvalidRequest "User Role is required")
  Domain.Action.UI.TicketDashboard.getTicketDashboardUserInfo userId userRole

getTicketsTicketdashboardFile ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole ->
  Environment.Flow Domain.Types.MerchantOnboarding.GetFileResponse
getTicketsTicketdashboardFile _merchantShortId _opCity fileId _requestorId _requestorRole = do
  Domain.Action.UI.TicketDashboard.getTicketDashboardFile fileId

postTicketsTicketdashboardSendverifyotp ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  API.Types.Dashboard.AppManagement.Tickets.SendVerifyOtpReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketsTicketdashboardSendverifyotp merchantShortId _opCity req = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.postTicketDashboardSendVerifyOtp m req

getTicketsTicketdashboardTicketplaceInfo ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole ->
  Environment.Flow Domain.Types.TicketDashboard.TicketPlaceDashboardDetails
getTicketsTicketdashboardTicketplaceInfo _merchantShortId _opCity ticketPlaceId _requestorId' _requestorRole = do
  Domain.Action.UI.TicketDashboard.getTicketPlaceDashboardDetails ticketPlaceId _requestorId' _requestorRole

postTicketsTicketdashboardTicketplaceUpdate ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole ->
  Domain.Types.TicketDashboard.TicketPlaceDashboardDetails ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketsTicketdashboardTicketplaceUpdate _merchantShortId opCity _requestorId' _requestorRole req = do
  m <- findMerchantByShortId _merchantShortId
  -- The city a new place, and the rows under it, are created in. A PARKING cluster goes to the city of the URL (the one the
  -- dashboard user's login is authorised for) and must be one the merchant has. Every other kind of ticket place keeps the old
  -- rule, the merchant's default city, so other ticket places behave exactly as before.
  let city = if req.placeType == Domain.Types.TicketPlace.Parking then opCity else m.defaultCity
  moCity <- CQMOC.findByMerchantIdAndCity m.id city >>= fromMaybeM (MerchantOperatingCityNotFound $ "City " <> show city <> " is not set up for merchant " <> _merchantShortId.getShortId)
  void $ Domain.Action.UI.TicketDashboard.postUpsertTicketPlaceDashboardDetails (m.id, moCity.id) req _requestorId' _requestorRole
  return Kernel.Types.APISuccess.Success

getTicketsTicketdashboardTicketplaces ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole ->
  Environment.Flow [Domain.Types.TicketPlace.TicketPlace]
getTicketsTicketdashboardTicketplaces _merchantShortId _opCity _status _requestorId _requestorRole = do
  status <- _status & fromMaybeM (InvalidRequest "Status query param is required")
  Domain.Action.UI.TicketDashboard.getTicketPlaceDashboardList status _requestorId _requestorRole

getTicketsTicketdashboardTicketplaceSubPlaces ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Environment.Flow [Domain.Types.TicketSubPlace.TicketSubPlace]
getTicketsTicketdashboardTicketplaceSubPlaces _merchantShortId _opCity ticketPlaceId = do
  Domain.Action.UI.TicketDashboard.getTicketPlaceDashboardSubPlaces ticketPlaceId

postTicketsTicketdashboardTicketplaceUpdateSubPlaces ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  [Domain.Types.TicketSubPlace.TicketSubPlace] ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketsTicketdashboardTicketplaceUpdateSubPlaces _merchantShortId _opCity ticketPlaceId req = do
  Domain.Action.UI.TicketDashboard.postUpsertTicketPlaceDashboardSubPlaces ticketPlaceId req

postTicketBookingsVerifyV2 ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketService.TicketService ->
  Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService ->
  API.Types.UI.TicketService.TicketServiceVerificationReq ->
  Environment.Flow API.Types.UI.TicketService.TicketServiceVerificationResp
postTicketBookingsVerifyV2 merchantShortId _opCity personServiceId ticketBookingServiceShortId req = do
  void $ findMerchantByShortId merchantShortId
  -- dashboard staff check parking tickets here too (any cluster); the rider-app route keeps refusing them
  Domain.Action.UI.TicketService.verifyTicketBookingV2 True personServiceId ticketBookingServiceShortId req

-- New dashboard handlers for ticket booking flow

postTicketPlacesBook ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  API.Types.UI.TicketService.TicketBookingReq ->
  Environment.Flow Kernel.External.Payment.Interface.Types.CreateOrderResp
postTicketPlacesBook merchantShortId _opCity placeId _mbRequestorId req = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.rejectParkingPlace placeId
  Domain.Action.UI.TicketService.postTicketPlacesBook (Nothing, m.id) placeId req

getTicketPlaces ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Domain.Types.TicketPlace.PlaceType ->
  Environment.Flow [Domain.Types.TicketPlace.TicketPlace]
getTicketPlaces merchantShortId opCity mbPlaceType = do
  merchantOpCity <- operatingCity merchantShortId opCity
  case mbPlaceType of
    Nothing -> Domain.Action.UI.TicketService.getTicketPlacesByOpCity merchantOpCity.id
    -- staff list: every place of the type in this city, drafts included
    Just placeType -> filter ((== placeType) . (.placeType)) <$> QTicketPlace.getTicketPlaces merchantOpCity.id

getTicketPlaceServices ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Kernel.Prelude.Maybe Data.Time.Calendar.Day ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace) ->
  Environment.Flow [API.Types.UI.TicketService.TicketServiceResp]
getTicketPlaceServices merchantShortId _opCity placeId date subPlaceId = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketPlacesServices (Nothing, m.id) placeId date Nothing Nothing subPlaceId

getTicketBookingDetails ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking ->
  Environment.Flow API.Types.UI.TicketService.TicketBookingDetails
getTicketBookingDetails merchantShortId _opCity bookingShortId = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketBookingsDetails (Nothing, m.id) bookingShortId

getTicketsDashboardBookingStatus ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking ->
  Environment.Flow Domain.Types.TicketBooking.BookingStatus
getTicketsDashboardBookingStatus merchantShortId _opCity userPhoneNumber bookingShortId = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketsDashboardBookingStatus (Nothing, m.id) userPhoneNumber bookingShortId

getAllTicketBookings ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Domain.Types.TicketBooking.BookingStatus ->
  Environment.Flow [API.Types.UI.TicketService.TicketBookingAPIEntityV2]
getAllTicketBookings merchantShortId _opCity mbLimit mbOffset mbStatus = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketBookingsV2 (Nothing, m.id) mbLimit mbOffset Nothing mbStatus Nothing

postTicketBookingCashCollect ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketBookingCashCollect merchantShortId _opCity bookingShortId = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.postTicketBookingsCashCollect (Nothing, m.id) bookingShortId

postTicketPlacesDirectBook ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Maybe Text ->
  API.Types.UI.TicketService.DirectTicketBookingReq ->
  Environment.Flow API.Types.UI.TicketService.DirectTicketBookingResp
postTicketPlacesDirectBook merchantShortId opCity placeId requestorId req = do
  m <- findMerchantByShortId merchantShortId
  place <- QTicketPlace.findById placeId >>= fromMaybeM (TicketPlaceNotFound placeId.getId)
  -- place staff are scoped by the placeId in the path, so a parking booking must stay in this city and in this place's zones
  when (Domain.Action.UI.TicketService.isParkingPlace place) $ do
    city <- operatingCity merchantShortId opCity
    void $ placeInCity city placeId
    forM_ req.services $ \s -> do
      zone <- serviceInPlace place s.serviceId
      unless (zone.bookingMode == DTS.TimeWindow) $ throwError $ InvalidRequest "Every service in a parking booking must be a parking zone"
  Domain.Action.UI.TicketService.postTicketPlacesDirectBook (Nothing, m.id) requestorId placeId req

getTicketFleetVehiclesV2 ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Environment.Flow [API.Types.UI.TicketService.TicketFleetVehicleResp]
getTicketFleetVehiclesV2 merchantShortId _opCity placeId mbLimit mbOffset mbSearchString = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketFleetVehiclesV2 (Nothing, m.id) placeId mbLimit mbOffset mbSearchString

getTicketPlaceBookings ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  Maybe Int ->
  Maybe Int ->
  Maybe Kernel.Prelude.UTCTime ->
  Maybe Kernel.Prelude.UTCTime ->
  Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService) ->
  Maybe API.Types.UI.TicketService.ParkingEntryStatus ->
  Maybe Kernel.Prelude.Text ->
  Maybe (Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory) ->
  Maybe Kernel.Prelude.Bool ->
  Domain.Types.TicketBooking.BookingStatus ->
  Environment.Flow API.Types.UI.TicketService.TicketPlaceBookingList
getTicketPlaceBookings merchantShortId opCity placeId mbLimit mbOffset mbFrom mbTo mbZoneId mbEntry mbVehicleNumber mbCategoryId mbLive status = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.TicketService.getTicketPlaceBookingsDashboard m.id merchantShortId opCity placeId mbLimit mbOffset mbFrom mbTo mbZoneId mbEntry mbVehicleNumber mbCategoryId mbLive status

operatingCity :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.Flow DMOC.MerchantOperatingCity
operatingCity merchantShortId opCity =
  CQMOC.findByMerchantShortIdAndCity merchantShortId opCity
    >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)

-- | The path's placeId is what the dashboard scoped the caller to, so it must be a place of the request's city.
placeInCity :: DMOC.MerchantOperatingCity -> Kernel.Types.Id.Id DTP.TicketPlace -> Environment.Flow DTP.TicketPlace
placeInCity city placeId = do
  place <- QTicketPlace.findById placeId >>= fromMaybeM (TicketPlaceNotFound placeId.getId)
  unless (place.merchantOperatingCityId == city.id) $ throwError $ TicketPlaceNotFound placeId.getId
  pure place

serviceInPlace :: DTP.TicketPlace -> Kernel.Types.Id.Id DTS.TicketService -> Environment.Flow DTS.TicketService
serviceInPlace place serviceId = do
  service <- QTicketService.findById serviceId >>= fromMaybeM (TicketServiceNotFound serviceId.getId)
  unless (service.placesId == place.id.getId) $ throwError $ InvalidRequest "Service not found in this place"
  pure service

timeWindowServicesOf :: DTP.TicketPlace -> Environment.Flow [DTS.TicketService]
timeWindowServicesOf place = filter ((== DTS.TimeWindow) . (.bookingMode)) <$> QTicketService.getTicketServicesByPlaceId place.id.getId

-- | A time-window service (a parking zone) right now: per vehicle type, spaces taken by paid stays and by unpaid holds,
-- and the stays covering now.
getTicketServiceOccupancy ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id DTP.TicketPlace ->
  Kernel.Types.Id.Id DTS.TicketService ->
  Environment.Flow API.TicketServiceOccupancyResp
getTicketServiceOccupancy merchantShortId opCity placeId serviceId = do
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  zone <- serviceInPlace place serviceId
  unless (zone.bookingMode == DTS.TimeWindow) $ throwError $ InvalidRequest "Occupancy is kept only for time-window services"
  now <- getCurrentTime
  rows <- QTBS.findTimeWindowOverlapping zone.id now (addUTCTime 1 now)
  hold <- Domain.Action.UI.TicketService.cityParkingHold city.id
  let (unpaid, paid) = partition ((== DTB.Pending) . (.status)) rows
      held = filter ((> addUTCTime (negate hold) now) . (.createdAt)) unpaid
  vehicleTypes <- Domain.Action.UI.TicketService.parkingVehicleTypes zone
  let perType =
        [ API.TicketCategoryOccupancy
            { categoryId = category.id,
              name = category.name,
              capacity = category.availableSeats,
              occupiedNow = length (filter inType paid),
              heldUnpaid = length (filter inType held),
              businessHourId,
              peopleCategoryId,
              vehicleType = Just (Domain.Action.UI.TicketService.categoryVehicleType category)
            }
          | (businessHourId, category, peopleCategoryId) <- vehicleTypes,
            let inType r = r.serviceCategoryId == Just category.id
        ]
  stays <- fmap catMaybes . forM (nub [fromMaybe r.id r.parentBookingServiceId | r <- paid]) $ \rootId -> do
    root <- QTBS.findById rootId >>= fromMaybeM (InternalError $ "Parking booking missing: " <> rootId.getId)
    booking <- QTB.findById root.ticketBookingId >>= fromMaybeM (InternalError $ "Ticket booking missing: " <> root.ticketBookingId.getId)
    mbStay <- Domain.Action.UI.TicketService.parkingStay root
    pure $ do
      Domain.Action.UI.TicketService.ParkingStay {stayStart, stayEnd, stayPaid} <- mbStay
      vehicleNumber <- root.vehicleNumber
      pure
        API.TicketServiceStay
          { bookingServiceId = root.id,
            categoryId = root.serviceCategoryId,
            vehicleNumber,
            startTime = stayStart,
            endTime = stayEnd,
            amountPaid = stayPaid,
            paymentMethod = booking.paymentMethod,
            verificationCount = root.verificationCount
          }
  pure API.TicketServiceOccupancyResp {serviceId = zone.id, name = zone.service, vehicleTypes = perType, stays}

getTicketPlaceRevenue ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id DTP.TicketPlace ->
  Data.Time.Day ->
  Data.Time.Day ->
  Environment.Flow [API.TicketServiceRevenue]
getTicketPlaceRevenue merchantShortId opCity placeId from to = do
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  timeWindowRevenue from to [place]

getTicketCityRevenue ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe DTP.PlaceType ->
  Data.Time.Day ->
  Data.Time.Day ->
  Environment.Flow [API.TicketServiceRevenue]
getTicketCityRevenue merchantShortId opCity mbPlaceType from to = do
  city <- operatingCity merchantShortId opCity
  places <- filter (\place -> maybe True (== place.placeType) mbPlaceType) <$> QTicketPlace.getTicketPlaces city.id
  timeWindowRevenue from to places

-- | Paid time-window bookings per service for stays starting on [from, to] (city-local dates), extensions included,
-- split by payment method. Places without time-window services add no rows.
timeWindowRevenue :: Data.Time.Day -> Data.Time.Day -> [DTP.TicketPlace] -> Environment.Flow [API.TicketServiceRevenue]
timeWindowRevenue from to places = do
  when (to < from || Data.Time.diffDays to from > 30) $ throwError $ InvalidRequest "from..to must be a range of at most 31 days"
  fmap concat . forM places $ \place -> do
    zones <- timeWindowServicesOf place
    forM zones $ \zone -> do
      paid <- filter ((/= DTB.Pending) . (.status)) <$> QTBS.findTimeWindowCandidatesByServiceId zone.id [from .. to]
      bookings <- if null paid then pure [] else QTB.findByIds (nub ((.ticketBookingId) <$> paid))
      let methods = Map.fromList [(b.id, b.paymentMethod) | b <- bookings]
      let total rows = sum ((.amount.amount) <$> rows)
          cash = filter (\r -> Map.lookup r.ticketBookingId methods == Just (Just DTTB.CASH)) paid
      pure
        API.TicketServiceRevenue
          { serviceId = zone.id,
            name = zone.service,
            placeId = place.id,
            paidBookings = length (filter (isNothing . (.parentBookingServiceId)) paid),
            paidExtensions = length (filter (isJust . (.parentBookingServiceId)) paid),
            onlineAmount = total paid - total cash,
            cashAmount = total cash,
            totalAmount = total paid
          }

postTicketPlacePlateOcr :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> API.ParkingPlateOcrReq -> Environment.Flow API.ParkingPlateOcrResp
postTicketPlacePlateOcr merchantShortId opCity placeId req = do
  city <- operatingCity merchantShortId opCity
  _ <- placeInCity city placeId
  config <- getConfig (RiderConfigDimensions {merchantOperatingCityId = city.id.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist city.id.getId)
  url <- (DRC.parkingConfig config >>= DRC.plateOcrUrl) & fromMaybeM (InvalidRequest "Plate reading is not set up for this city")
  (plateNumber, confidence) <- PlateOcr.readPlate url req.image
  pure API.ParkingPlateOcrResp {plateNumber, confidence}

postTicketPlaceViolationMedia :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> IssueManagement.Common.UI.Issue.IssueMediaUploadReq -> Environment.Flow IssueManagement.Common.UI.Issue.IssueMediaUploadRes
postTicketPlaceViolationMedia merchantShortId opCity placeId req = do
  merchant <- findMerchantByShortId merchantShortId
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  PV.uploadMedia merchant place req

postTicketPlaceViolations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.ParkingViolationReq -> Environment.Flow API.ParkingViolation
postTicketPlaceViolations merchantShortId opCity placeId mbRequestorId req = do
  requestorId <- mbRequestorId & fromMaybeM (InvalidRequest "requestorId is required")
  merchant <- findMerchantByShortId merchantShortId
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  violation <-
    PV.prepare merchant.id place $
      PV.RaiseReq
        { serviceId = req.serviceId,
          vehicleNumber = req.vehicleNumber,
          violationType = req.violationType,
          vehicleType = req.vehicleType,
          mediaFileIds = req.mediaFileIds,
          location = req.location,
          source = DVV.Staff,
          reporterId = requestorId,
          reporterType = DDA.StaffGenerated
        }
  PV.create violation
  PV.toView violation & fromMaybeM (InternalError "Parking violation view") >>= PV.withTowing

getTicketPlaceViolations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Prelude.Maybe Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id DTS.TicketService) -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe DVV.VehicleViolationType -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.Flow [API.ParkingViolation]
getTicketPlaceViolations merchantShortId opCity placeId status from to serviceId vehicleNumber violationType limit offset = do
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  PV.list city.id (Just place.id) status from to serviceId vehicleNumber violationType limit offset

getTicketPlaceViolation :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DDA.DashboardAlert -> Environment.Flow API.ParkingViolation
getTicketPlaceViolation merchantShortId opCity placeId violationId = do
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  violation <- PV.getOfPlace place violationId
  details <- PV.toView violation & fromMaybeM (InvalidRequest "Violation not found") >>= PV.withTowing
  photos <- PV.fetchPhotos place.id details.mediaFileIds
  pure details {API.photos = Just photos}

-- | Approve (ACCEPTED) or reject (REJECTED, with a reason) a violation awaiting approval.
postTicketPlaceViolationRespond :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DDA.DashboardAlert -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.ParkingViolationRespondReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postTicketPlaceViolationRespond merchantShortId opCity placeId violationId _mbRequestorId req = do
  reason <- case req.status of
    DARS.ACCEPTED -> pure Nothing
    DARS.REJECTED -> Just <$> (mfilter (not . T.null . T.strip) req.reason & fromMaybeM (InvalidRequest "reason is required to reject"))
    _ -> throwError $ InvalidRequest "status must be ACCEPTED or REJECTED"
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  alert <- PV.getOfPlace place violationId
  if req.status == DARS.ACCEPTED && alert.status == DARS.ACCEPTED && isJust (Towing.recoveryTypeOf alert)
    then -- approved earlier, but its towing or clamping was not created: make it now
      Towing.createFromViolation city place alert
    else do
      when (req.status == DARS.ACCEPTED) $ Towing.checkReady place alert
      PV.decide place violationId req.status reason
      when (req.status == DARS.ACCEPTED) $ Towing.createFromViolation city place alert
  pure Kernel.Types.APISuccess.Success

getTicketCityViolations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Prelude.Maybe Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe DVV.VehicleViolationType -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.Flow [API.ParkingViolation]
getTicketCityViolations merchantShortId opCity status from to vehicleNumber violationType limit offset = do
  city <- operatingCity merchantShortId opCity
  PV.list city.id Nothing status from to Nothing vehicleNumber violationType limit offset

-- | Towings (vehicle_recovery rows) of one place, or of every place of the city for "*". An agency lists only the towings given to it
-- and an agent only its own; withAgents also gives an agency its own tow agents.
getTicketPlaceTowings :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Prelude.Maybe DVR.RecoveryStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.Flow API.RecoveryListResp
getTicketPlaceTowings merchantShortId opCity placeId status vehicleNumber agentId limit offset withAgents mbRequestorId = do
  (resp, caller, requestorId) <- recoveries DVR.Towing merchantShortId opCity placeId status vehicleNumber agentId limit offset mbRequestorId
  if withAgents == Just True && caller == TA.CallerAgency
    then do
      agents <- TA.agentsOfAgency requestorId
      pure resp {API.agents = Just [API.RecoveryAgentView {id = agent.agentId, name = agent.agentName, phone = agent.agentPhone} | agent <- agents]}
    else pure resp

-- | Clampings of one place, or of every place of the city for "*".
getTicketPlaceClampings :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Prelude.Maybe DVR.RecoveryStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.Flow API.RecoveryListResp
getTicketPlaceClampings merchantShortId opCity placeId status vehicleNumber limit offset mbRequestorId =
  (\(resp, _, _) -> resp) <$> recoveries DVR.Clamping merchantShortId opCity placeId status vehicleNumber Nothing limit offset mbRequestorId

recoveries :: DVR.RecoveryType -> Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Prelude.Maybe DVR.RecoveryStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.Flow (API.RecoveryListResp, TA.TowingCaller, Text)
recoveries recoveryType merchantShortId opCity placeId status vehicleNumber agentId limit offset mbRequestorId = do
  requestorId <- mbRequestorId & fromMaybeM (InvalidRequest "requestorId is required")
  city <- operatingCity merchantShortId opCity
  -- "*" lists every place of the city, so a tow agent or agency sees all its jobs without knowing the places.
  mbPlace <- if placeId.getId == allPlaces then pure Nothing else Just <$> placeInCity city placeId
  caller <- TA.callerKind requestorId
  resp <- Towing.list recoveryType city.id mbPlace caller requestorId status vehicleNumber agentId limit offset
  pure (resp, caller, requestorId)
  where
    allPlaces = "*"

-- | Loads a recovery of the place, of the route's type, and checks that an agency or agent caller is the one it was given to.
recoveryFor :: DVR.RecoveryType -> Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.Flow (DMOC.MerchantOperatingCity, DTP.TicketPlace, DVR.VehicleRecovery, TA.TowingCaller, Text)
recoveryFor recoveryType merchantShortId opCity placeId recoveryId mbRequestorId = do
  requestorId <- mbRequestorId & fromMaybeM (InvalidRequest "requestorId is required")
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  recovery <- Towing.getOfPlace place recoveryId
  unless (recovery.recoveryType == recoveryType) $ throwError $ InvalidRequest (show recoveryType <> " not found")
  caller <- TA.callerKind requestorId
  Towing.checkVisible caller requestorId recovery
  pure (city, place, recovery, caller, requestorId)

getTicketPlaceTowing :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.Flow API.RecoveryDetail
getTicketPlaceClamping :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.Flow API.RecoveryDetail
getTicketPlaceTowing = recoveryDetail DVR.Towing

getTicketPlaceClamping = recoveryDetail DVR.Clamping

recoveryDetail :: DVR.RecoveryType -> Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.Flow API.RecoveryDetail
recoveryDetail recoveryType merchantShortId opCity placeId recoveryId mbRequestorId = do
  (_, _, recovery, _, _) <- recoveryFor recoveryType merchantShortId opCity placeId recoveryId mbRequestorId
  Towing.detail recovery

-- | The agencies the city manager can choose from for a towing of this place.
getTicketPlaceTowingAgencies :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Environment.Flow API.RecoveryAgenciesResp
getTicketPlaceTowingAgencies merchantShortId opCity placeId = do
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  Towing.agencies city place

-- | The city manager gives a towing that has no agency to one agency.
postTicketPlaceTowingAgency :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.RecoveryAgencyReq -> Environment.Flow API.RecoveryResp
postTicketPlaceTowingAgency merchantShortId opCity placeId recoveryId mbRequestorId req = do
  (city, place, recovery, _, _) <- recoveryFor DVR.Towing merchantShortId opCity placeId recoveryId mbRequestorId
  updated <- Towing.assignAgency city place recovery req.agencyId
  pure API.RecoveryResp {request = Towing.toSummary updated}

-- | Towing: accept, assign an agent, cancel, pay or release. Clamping: cancel before it is clamped, pay (cash or online), or release
-- (unclamp) once the fine is settled.
postTicketPlaceTowingManage :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.RecoveryManageReq -> Environment.Flow API.RecoveryManageResp
postTicketPlaceClampingManage :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.RecoveryManageReq -> Environment.Flow API.RecoveryManageResp
postTicketPlaceTowingManage = recoveryManage DVR.Towing

postTicketPlaceClampingManage = recoveryManage DVR.Clamping

recoveryManage :: DVR.RecoveryType -> Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.RecoveryManageReq -> Environment.Flow API.RecoveryManageResp
recoveryManage recoveryType merchantShortId opCity placeId recoveryId mbRequestorId req = do
  (city, place, recovery, _, requestorId) <- recoveryFor recoveryType merchantShortId opCity placeId recoveryId mbRequestorId
  when (recovery.recoveryType == DVR.Clamping && req.action `elem` [API.Accept, API.Assign]) $
    throwError $ InvalidRequest "A clamping can only be cancelled, paid or released"
  (updated, orderResponse) <- case req.action of
    API.Accept -> (\r -> (r, Nothing)) <$> Towing.accept recovery requestorId
    API.Assign -> (\r -> (r, Nothing)) <$> Towing.assign recovery requestorId req
    API.Cancel -> (\r -> (r, Nothing)) <$> Towing.cancel recovery req
    API.Pay -> Towing.pay city place recovery requestorId req
    API.Release -> (\r -> (r, Nothing)) <$> Towing.release recovery req
  pure API.RecoveryManageResp {request = Towing.toSummary updated, orderResponse = orderResponse}

-- | Field steps and photos: a towing's agent moves it on; a marshal clamps a clamping (Clamped, with a Clamp photo).
postTicketPlaceTowingField :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.RecoveryFieldReq -> Environment.Flow API.RecoveryFieldResp
postTicketPlaceClampingField :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.RecoveryFieldReq -> Environment.Flow API.RecoveryFieldResp
postTicketPlaceTowingField = recoveryField DVR.Towing

postTicketPlaceClampingField = recoveryField DVR.Clamping

recoveryField :: DVR.RecoveryType -> Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.RecoveryFieldReq -> Environment.Flow API.RecoveryFieldResp
recoveryField recoveryType merchantShortId opCity placeId recoveryId mbRequestorId req = do
  (_, place, recovery, caller, requestorId) <- recoveryFor recoveryType merchantShortId opCity placeId recoveryId mbRequestorId
  (updated, photosAdded) <- Towing.field place caller recovery requestorId req
  pure API.RecoveryFieldResp {request = Towing.toSummary updated, photosAdded = photosAdded}

postTicketPlaceTowingWaiveFee :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.RecoveryWaiveReq -> Environment.Flow API.RecoveryResp
postTicketPlaceClampingWaiveFee :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.RecoveryWaiveReq -> Environment.Flow API.RecoveryResp
postTicketPlaceTowingWaiveFee = recoveryWaive DVR.Towing

postTicketPlaceClampingWaiveFee = recoveryWaive DVR.Clamping

recoveryWaive :: DVR.RecoveryType -> Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id DTP.TicketPlace -> Kernel.Types.Id.Id DVR.VehicleRecovery -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.RecoveryWaiveReq -> Environment.Flow API.RecoveryResp
recoveryWaive recoveryType merchantShortId opCity placeId recoveryId mbRequestorId req = do
  (_, _, recovery, _, requestorId) <- recoveryFor recoveryType merchantShortId opCity placeId recoveryId mbRequestorId
  updated <- Towing.waive recovery requestorId req
  pure API.RecoveryResp {request = Towing.toSummary updated}

-- | Marshal duties (approval_request rows, see SharedLogic/ParkingDuty.hs). Zones without a marshal named are spread at random.
postTicketPlaceDuties :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.Types.Dashboard.AppManagement.Tickets.ParkingDutyCreateReq -> Environment.Flow [API.Types.Dashboard.AppManagement.Tickets.ParkingDuty]
postTicketPlaceDuties merchantShortId opCity placeId mbRequestorId req = do
  requestorId <- mbRequestorId & fromMaybeM (InvalidRequest "requestorId is required")
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  Duty.create city place requestorId req

getTicketPlaceDutyOptions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Environment.Flow API.Types.Dashboard.AppManagement.Tickets.ParkingDutyOptions
getTicketPlaceDutyOptions merchantShortId opCity placeId = do
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  Duty.options city place

-- | Every duty of the place for a manager; a marshal gets only their own.
getTicketPlaceDuties :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.UTCTime -> Kernel.Prelude.UTCTime -> Environment.Flow [API.Types.Dashboard.AppManagement.Tickets.ParkingDuty]
getTicketPlaceDuties merchantShortId opCity placeId mbRequestorId from to = do
  requestorId <- mbRequestorId & fromMaybeM (InvalidRequest "requestorId is required")
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  Duty.list place requestorId from to

postTicketPlaceDutyUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.Types.Dashboard.AppManagement.Tickets.ParkingDutyUpdateReq -> Environment.Flow API.Types.Dashboard.AppManagement.Tickets.ParkingDuty
postTicketPlaceDutyUpdate merchantShortId opCity placeId dutyId _requestorId req = do
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  Duty.update place dutyId req

postTicketPlaceDutyCheckIn :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.Types.Dashboard.AppManagement.Tickets.ParkingDutyCheckInReq -> Environment.Flow API.Types.Dashboard.AppManagement.Tickets.ParkingDuty
postTicketPlaceDutyCheckIn merchantShortId opCity placeId dutyId mbRequestorId req = do
  requestorId <- mbRequestorId & fromMaybeM (InvalidRequest "requestorId is required")
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  Duty.checkIn place requestorId dutyId req

postTicketPlaceDutyCheckOut :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.Types.Dashboard.AppManagement.Tickets.ParkingDutyCheckOutReq -> Environment.Flow API.Types.Dashboard.AppManagement.Tickets.ParkingDuty
postTicketPlaceDutyCheckOut merchantShortId opCity placeId dutyId mbRequestorId req = do
  requestorId <- mbRequestorId & fromMaybeM (InvalidRequest "requestorId is required")
  city <- operatingCity merchantShortId opCity
  place <- placeInCity city placeId
  Duty.checkOut place requestorId dutyId req
