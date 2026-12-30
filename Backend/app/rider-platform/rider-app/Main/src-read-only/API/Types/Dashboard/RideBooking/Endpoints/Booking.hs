{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.RideBooking.Endpoints.Booking where

import Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Action.UI.Booking
import qualified "this" Domain.Types.Booking
import qualified "this" Domain.Types.Booking.API
import qualified Domain.Types.BookingStatus
import qualified "this" Domain.Types.Person
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import Servant

data BookingSearchType
  = BOOKING_ID
  | PHONE
  | OTP
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data ShareInvoiceResp = ShareInvoiceResp {code :: Kernel.Prelude.Text, expiresAt :: Kernel.Prelude.UTCTime, validityDays :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type PostBookingStatus =
  "ridebooking" :> Capture "rideBookingId" (Kernel.Types.Id.Id Domain.Types.Booking.Booking)
    :> Capture
         "customerId"
         (Kernel.Types.Id.Id Domain.Types.Person.Person)
    :> Post '[JSON] Domain.Types.Booking.API.BookingAPIEntity

type GetBookingBooking = Capture "searchValue" Kernel.Prelude.Text :> "booking" :> Get '[JSON] Domain.Types.Booking.API.BookingAPIEntity

type PostBookingShareInvoice = Capture "rideBookingId" (Kernel.Types.Id.Id Domain.Types.Booking.Booking) :> "shareInvoice" :> Post '[JSON] ShareInvoiceResp

type GetBookingInvoice = "invoice" :> Capture "code" Kernel.Prelude.Text :> Get '[JSON] Domain.Types.Booking.API.BookingAPIEntity

type GetBookingSearch =
  "search" :> Capture "searchValue" Kernel.Prelude.Text :> QueryParam "searchType" BookingSearchType :> QueryParam "mobileCountryCode" Kernel.Prelude.Text
    :> Get
         '[JSON]
         Domain.Types.Booking.API.BookingAPIEntity

type GetBookingList =
  "list" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> QueryParam "limit" EulerHS.Prelude.Integer
    :> QueryParam
         "offset"
         EulerHS.Prelude.Integer
    :> QueryParam "onlyActive" Kernel.Prelude.Bool
    :> QueryParam
         "status"
         Domain.Types.BookingStatus.BookingStatus
    :> Get
         '[JSON]
         Domain.Action.UI.Booking.BookingListRes

type GetBookingAgentL1List =
  "agentL1" :> "list" :> QueryParam "limit" EulerHS.Prelude.Integer :> QueryParam "offset" EulerHS.Prelude.Integer
    :> QueryParam
         "status"
         Domain.Types.BookingStatus.BookingStatus
    :> QueryParam "customerPhoneNo" Kernel.Prelude.Text
    :> QueryParam
         "fromDate"
         Kernel.Prelude.UTCTime
    :> QueryParam
         "toDate"
         Kernel.Prelude.UTCTime
    :> Get
         '[JSON]
         Domain.Action.UI.Booking.BookingListRes

type GetBookingAgentL2List =
  "agentL2" :> "list" :> QueryParam "limit" EulerHS.Prelude.Integer :> QueryParam "offset" EulerHS.Prelude.Integer
    :> QueryParam
         "status"
         Domain.Types.BookingStatus.BookingStatus
    :> QueryParam "customerPhoneNo" Kernel.Prelude.Text
    :> QueryParam
         "fromDate"
         Kernel.Prelude.UTCTime
    :> QueryParam
         "toDate"
         Kernel.Prelude.UTCTime
    :> Get
         '[JSON]
         Domain.Action.UI.Booking.BookingListRes

data BookingUserActionType
  = POST_BOOKING_STATUS
  | GET_BOOKING_BOOKING
  | POST_BOOKING_SHARE_INVOICE
  | GET_BOOKING_INVOICE
  | GET_BOOKING_SEARCH
  | GET_BOOKING_LIST
  | GET_BOOKING_AGENT_L1_LIST
  | GET_BOOKING_AGENT_L2_LIST
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum ''BookingSearchType)

$(Data.Singletons.TH.genSingletons [''BookingUserActionType])
