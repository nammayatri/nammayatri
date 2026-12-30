module API.UI.Booking
  ( DBooking.BookingListRes,
    API,
    handler,
    bookingStatus,
    bookingList,
  )
where

import qualified Domain.Action.UI.Booking as DBooking
import qualified Domain.Action.UI.FareBreakup as DFareBreakup
import qualified Domain.Action.UI.InvoiceGeneration as DInvoice
import qualified Domain.Action.UI.Payment as DPayment
import qualified Domain.Action.UI.Ride as DRide
import qualified Domain.Types.Booking as SRB
import Domain.Types.Booking.API (BookingAPIEntity, BookingRequestType, BookingStatusAPIEntity)
import qualified Domain.Types.BookingStatus as SRB
import qualified Domain.Types.Client as DC
import qualified Domain.Types.Journey as DJ
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PassType
import qualified Domain.Types.Person as Person
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified SharedLogic.Type as SLT
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo as ActorInfo
import Tools.Auth
import Tools.FlowHandling (withFlowHandlerAPIPersonId)
import Tools.NoOwnershipCheck (NoOwnershipCheck)

type API =
  "rideBooking"
    :> ( Capture "rideBookingId" (Id SRB.Booking)
           -- a shared-route seat's booking lists its fellow riders, whose bookings belong to other riders
           :> NoOwnershipCheck
           :> TokenAuth
           :> QueryParam "dontNeedFareBreakup" Bool
           :> Post '[JSON] BookingAPIEntity
           :<|> "v2"
             :> Capture "rideBookingId" (Id SRB.Booking)
             :> TokenAuth
             :> Get '[JSON] BookingStatusAPIEntity
           :<|> "list"
             :> NoOwnershipCheck
             :> TokenAuth
             :> QueryParam "limit" Integer
             :> QueryParam "offset" Integer
             :> QueryParam "onlyActive" Bool
             :> QueryParam "status" SRB.BookingStatus
             :> QueryParam "clientId" (Id DC.Client)
             :> QueryParam "fromDate" Integer
             :> QueryParam "toDate" Integer
             :> QueryParams "rideStatus" SRB.BookingStatus
             :> QueryParam "merchantOperatingCityId" (Id DMOC.MerchantOperatingCity)
             :> QueryParam "dontNeedFareBreakup" Bool
             :> Get '[JSON] DBooking.BookingListRes
           :<|> "listV2"
             :> NoOwnershipCheck
             :> TokenAuth
             :> QueryParam "limit" Integer
             :> QueryParam "offset" Integer
             :> QueryParam "bookingOffset" Integer
             :> QueryParam "journeyOffset" Integer
             :> QueryParam "passOffset" Integer
             :> QueryParam "fromDate" Integer
             :> QueryParam "toDate" Integer
             :> QueryParams "billingCategory" SLT.BillingCategory
             :> QueryParams "rideType" SLT.RideType
             :> QueryParams "rideStatus" SRB.BookingStatus
             :> QueryParams "journeyStatus" DJ.JourneyStatus
             :> QueryParam "isPaymentSuccess" Bool
             :> QueryParam "bookingRequestType" BookingRequestType
             :> QueryParam "sendEligiblePassIfAvailable" Bool
             :> QueryParams "passTypes" Domain.Types.PassType.PassEnum
             :> QueryParam "dontNeedFareBreakup" Bool
             :> Get '[JSON] DBooking.BookingListResV2
           :<|> "favourites"
             :> "list"
             :> TokenAuth
             :> QueryParam "limit" Integer
             :> QueryParam "offset" Integer
             :> QueryParam "onlyActive" Bool
             :> QueryParam "status" SRB.BookingStatus
             :> QueryParam "clientId" (Id DC.Client)
             :> ReqBody '[JSON] DBooking.DriverNo
             :> Post '[JSON] DBooking.FavouriteBookingListRes
           -- Stops. Rentals: as before. Dynamic and OTP one-way rides with enableOneWayStopEdits: each call prices a stop
           -- change and answers with a bookingUpdateRequestId for the edit-result screens.
           --   addStop     adds a stop after the stops still to reach, just before the drop.
           --   editStop    replaces the stop with the given locationId, or the NEXT stop still to reach when
           --               none is sent. A stop already reached fails with STOP_ALREADY_REACHED.
           --   updateStops the full list of stops still to reach: reorder, remove, add, replace.
           -- A new stop closer than minDistanceBetweenStops (10 m when not set) to the point before or after it fails with STOP_TOO_CLOSE.
           :<|> Capture "rideBookingId" (Id SRB.Booking)
             :> TokenAuth
             :> "addStop"
             :> ReqBody '[JSON] DBooking.StopReq
             :> Post '[JSON] DBooking.StopChangeResp
           :<|> Capture "rideBookingId" (Id SRB.Booking)
             :> TokenAuth
             :> "editStop"
             :> ReqBody '[JSON] DBooking.EditStopReq
             :> Post '[JSON] DBooking.StopChangeResp
           :<|> Capture "rideBookingId" (Id SRB.Booking)
             :> TokenAuth
             :> "updateStops"
             :> ReqBody '[JSON] DBooking.UpdateStopsReq
             :> Post '[JSON] DBooking.StopChangeResp
           :<|> Capture "rideBookingId" (Id SRB.Booking)
             :> TokenAuth
             :> "edit"
             :> "location"
             :> ReqBody '[JSON] DRide.EditLocationReq
             :> Post '[JSON] DRide.EditLocationResp
           :<|> "invoice"
             :> "generate"
             :> TokenAuth
             :> ReqBody '[JSON] DInvoice.GenerateInvoiceReq
             :> Post '[JSON] DInvoice.GenerateInvoiceRes
           :<|> Capture "rideBookingId" (Id SRB.Booking)
             :> "paymentStatus"
             :> TokenAuth
             :> Get '[JSON] DPayment.PaymentStatusResp
           :<|> "fareBreakup"
             :> TokenAuth
             :> MandatoryQueryParam "entityId" Text
             :> QueryParam "entityType" DFareBreakup.FareBreakupEntity
             :> Get '[JSON] DFareBreakup.BookingFareBreakupRes
       )

handler :: FlowServer API
handler =
  bookingStatus
    :<|> bookingStatusPolling
    :<|> bookingList
    :<|> bookingListV2
    :<|> favouriteBookingList
    :<|> addStop
    :<|> editStop
    :<|> updateStops
    :<|> editLocationForBooking
    :<|> generateInvoice
    :<|> getRideBookingPaymentStatus
    :<|> getBookingFareBreakup

bookingStatus :: Id SRB.Booking -> (Id Person.Person, Id Merchant.Merchant) -> Maybe Bool -> FlowHandler BookingAPIEntity
bookingStatus bookingId (personId, merchantId) mbDontNeedFareBreakup = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DBooking.bookingStatus bookingId (personId, merchantId) mbDontNeedFareBreakup

bookingStatusPolling :: Id SRB.Booking -> (Id Person.Person, Id Merchant.Merchant) -> FlowHandler BookingStatusAPIEntity
bookingStatusPolling bookingId (personId, merchantId) = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DBooking.bookingStatusPolling bookingId (personId, merchantId)

addStop :: Id SRB.Booking -> (Id Person.Person, Id Merchant.Merchant) -> DBooking.StopReq -> FlowHandler DBooking.StopChangeResp
addStop bookingId (personId, merchantId) addStopReq = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DBooking.addStop (personId, merchantId) bookingId addStopReq

editStop :: Id SRB.Booking -> (Id Person.Person, Id Merchant.Merchant) -> DBooking.EditStopReq -> FlowHandler DBooking.StopChangeResp
editStop bookingId (personId, merchantId) editStopReq = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DBooking.editStop (personId, merchantId) bookingId editStopReq

updateStops :: Id SRB.Booking -> (Id Person.Person, Id Merchant.Merchant) -> DBooking.UpdateStopsReq -> FlowHandler DBooking.StopChangeResp
updateStops bookingId (personId, merchantId) updateStopsReq = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DBooking.updateStops (personId, merchantId) bookingId updateStopsReq

editLocationForBooking :: Id SRB.Booking -> (Id Person.Person, Id Merchant.Merchant) -> DRide.EditLocationReq -> FlowHandler DRide.EditLocationResp
editLocationForBooking bookingId (personId, merchantId) req = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DBooking.editLocationForBooking (personId, merchantId) bookingId req

getBookingFareBreakup :: (Id Person.Person, Id Merchant.Merchant) -> Text -> Maybe DFareBreakup.FareBreakupEntity -> FlowHandler DFareBreakup.BookingFareBreakupRes
getBookingFareBreakup (personId, merchantId) entityId mbEntityType = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DFareBreakup.getBookingFareBreakup (personId, merchantId) entityId mbEntityType

bookingList :: (Id Person.Person, Id Merchant.Merchant) -> Maybe Integer -> Maybe Integer -> Maybe Bool -> Maybe SRB.BookingStatus -> Maybe (Id DC.Client) -> Maybe Integer -> Maybe Integer -> [SRB.BookingStatus] -> Maybe (Id DMOC.MerchantOperatingCity) -> Maybe Bool -> FlowHandler DBooking.BookingListRes
bookingList (personId, merchantId) mbLimit mbOffset mbOnlyActive mbStatus mbClientId mbFromDate mbToDate mbBookingStatusList mbMerchantOperatingCityId mbDontNeedFareBreakup = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DBooking.bookingList (Just personId, merchantId) Nothing False mbLimit mbOffset mbOnlyActive mbStatus mbClientId mbFromDate mbToDate mbBookingStatusList mbMerchantOperatingCityId mbDontNeedFareBreakup

bookingListV2 :: (Id Person.Person, Id Merchant.Merchant) -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> Maybe Integer -> [SLT.BillingCategory] -> [SLT.RideType] -> [SRB.BookingStatus] -> [DJ.JourneyStatus] -> Maybe Bool -> Maybe BookingRequestType -> Maybe Bool -> [Domain.Types.PassType.PassEnum] -> Maybe Bool -> FlowHandler DBooking.BookingListResV2
bookingListV2 (personId, merchantId) mbLimit mbOffset mbBookingOffset mbJourneyOffset mbPassOffset mbFromDate mbToDate billingCategoryList rideTypeList bookingStatusList journeyStatusList mbIsPaymentSuccess mbBookingRequestType mbSendEligiblePassIfAvailable passTypes mbDontNeedFareBreakup = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DBooking.bookingListV2 (personId, merchantId) mbLimit mbOffset mbBookingOffset mbJourneyOffset mbPassOffset mbFromDate mbToDate billingCategoryList rideTypeList bookingStatusList journeyStatusList mbIsPaymentSuccess mbBookingRequestType mbSendEligiblePassIfAvailable (Just passTypes) mbDontNeedFareBreakup

favouriteBookingList :: (Id Person.Person, Id Merchant.Merchant) -> Maybe Integer -> Maybe Integer -> Maybe Bool -> Maybe SRB.BookingStatus -> Maybe (Id DC.Client) -> DBooking.DriverNo -> FlowHandler DBooking.FavouriteBookingListRes
favouriteBookingList (personId, merchantId) mbLimit mbOffset mbOnlyActive mbStatus mbClientId driverNo = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DBooking.favouriteBookingList (personId, merchantId) mbLimit mbOffset mbOnlyActive mbStatus mbClientId driverNo

generateInvoice :: (Id Person.Person, Id Merchant.Merchant) -> DInvoice.GenerateInvoiceReq -> FlowHandler DInvoice.GenerateInvoiceRes
generateInvoice (personId, merchantId) req = withFlowHandlerAPIPersonId personId . ActorInfo.withPersonIdActorInfo personId . withPersonIdLogTag personId $ DInvoice.generateInvoice (personId, merchantId) req

-- | Optional: get payment status for payment-before-confirm booking. With Paytm EDC webhook, confirm is triggered server-side on success so polling is not required; use only for UI refresh or fallback if webhook is delayed.
getRideBookingPaymentStatus :: Id SRB.Booking -> (Id Person.Person, Id Merchant.Merchant) -> FlowHandler DPayment.PaymentStatusResp
getRideBookingPaymentStatus bookingId (personId, merchantId) = withFlowHandlerAPIPersonId personId . ActorInfo.withPersonIdActorInfo personId $ DPayment.getRideBookingPaymentStatusByBookingId (personId, merchantId) bookingId
