{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.Cancel
  ( API,
    handler,
    CancelAPI,
    GetCancellationDuesDetailsAPI,
    getCancellationDuesDetails,
    cancel,
  )
where

import qualified Beckn.ACL.Cancel as ACL
import qualified Beckn.OnDemand.Utils.Common as BecknUtils
import qualified BecknV2.OnDemand.Types as Fields
import qualified Domain.Action.Beckn.OnCancel as DOnCancel
import qualified Domain.Action.UI.Cancel as DCancel
import qualified Domain.Action.UI.CancellationReasons as DCancellationReasons
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingStatus as SRB
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.Person as Person
import Environment
import qualified Kernel.Beam.Functions as B
import Kernel.External.Types (Language)
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant hiding (throwError)
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.Cancel as SharedCancel
import qualified SharedLogic.Reschedule as SReschedule
import qualified SharedLogic.RideRun as RideRunCore
import qualified SharedLogic.RideRun.Flow as RideRun
import qualified SharedLogic.SilentReallocation as SilentRealloc
import Storage.Beam.SystemConfigs ()
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.Ride as QR
import Tools.Auth
import Tools.Error
import Tools.FlowHandling (withFlowHandlerAPIPersonId)

type API =
  SoftCancelAPI
    :<|> GetCancellationDuesDetailsAPI
    :<|> CancelAPI

type GetCancellationDuesDetailsAPI =
  "rideBooking"
    :> "cancellationDues"
    :> TokenAuth
    :> Get '[JSON] DCancel.CancellationDuesDetailsRes

type SoftCancelAPI =
  "rideBooking"
    :> Capture "rideBookingId" (Id SRB.Booking)
    :> "softCancel"
    :> TokenAuth
    :> Header "x-language" Language
    :> Post '[JSON] DCancel.SoftCancelRes

type CancelAPI =
  "rideBooking"
    :> Capture "rideBookingId" (Id SRB.Booking)
    :> "cancel"
    :> TokenAuth
    :> ReqBody '[JSON] DCancel.CancelReq
    :> Post '[JSON] APISuccess

-------- Cancel Flow----------

handler :: FlowServer API
handler =
  softCancel
    :<|> getCancellationDuesDetails
    :<|> cancel

softCancel ::
  Id SRB.Booking ->
  (Id Person.Person, Id Merchant.Merchant) ->
  Maybe Language ->
  FlowHandler DCancel.SoftCancelRes
softCancel bookingId (personId, merchantId) mbLanguage =
  withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ do
    booking <- QBookingLite.findByIdLite bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
    -- Only the rider who booked may cancel; anyone else sees the booking as missing.
    unless (booking.riderId == personId) $ throwError (BookingDoesNotExist bookingId.getId)
    fullBooking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
    isRunPassenger <- RideRunCore.isPassengerBooking fullBooking
    if isRunPassenger
      then do
        -- a passenger of a shared run leaves locally: nothing goes to the BPP, so there is no fee quote
        cancellationReasons <- DCancellationReasons.getCancellationReasonsForBooking booking mbLanguage
        pure DCancel.SoftCancelRes {result = "Success", cancellationReasons, cancellationFee = Nothing, cancellationFeeImmediateCapture = Nothing, isQuoteAvailable = Just False}
      else do
        dCancelRes <- DCancel.softCancel booking (personId, merchantId)
        cancelBecknReq <- ACL.buildCancelReqV2 dCancelRes Nothing
        void $ withShortRetry $ CallBPP.cancelV2 merchantId dCancelRes.bppUrl cancelBecknReq
        -- Our provider delivers on_cancel before acking cancel, so its quote is already saved under this message id
        messageId <- BecknUtils.getMessageIdText cancelBecknReq.cancelReqContext
        mbQuote <- DOnCancel.getSoftCancelQuote messageId
        cancellationReasons <- DCancellationReasons.getCancellationReasonsForBooking booking mbLanguage
        return $
          DCancel.SoftCancelRes
            { result = "Success",
              cancellationReasons,
              cancellationFee = mbQuote >>= (.cancellationFee),
              cancellationFeeImmediateCapture = mbQuote >>= (.cancellationFeeImmediateCapture),
              isQuoteAvailable = Just (isJust mbQuote)
            }

getCancellationDuesDetails ::
  (Id Person.Person, Id Merchant.Merchant) ->
  FlowHandler DCancel.CancellationDuesDetailsRes
getCancellationDuesDetails (personId, merchantId) =
  withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ do
    DCancel.getCancellationDuesDetails (personId, merchantId) False

cancel ::
  Id SRB.Booking ->
  (Id Person.Person, Id Merchant.Merchant) ->
  DCancel.CancelReq ->
  FlowHandler APISuccess
cancel bookingId (personId, merchantId) req =
  withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ do
    booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
    -- Only the rider who booked may cancel; anyone else sees the booking as missing.
    unless (booking.riderId == personId) $ throwError (BookingDoesNotExist bookingId.getId)
    mbSilentCtx <- SilentRealloc.getSilentReallocation personId
    case mbSilentCtx of
      Just silentCtx | silentCtx.bookingId == booking.id && booking.status == SRB.REALLOCATED -> do
        -- Rider cancelled inside a silent reallocation window. The booking is already
        -- reallocated on both sides, so cancel the running search and close the window.
        SilentRealloc.clearSilentReallocation personId
        void $ SharedCancel.cancelSearchUtil (personId, merchantId) silentCtx.estimateId
        return Success
      _ -> do
        isRunPassenger <- RideRunCore.isPassengerBooking booking
        if isRunPassenger
          then -- a Beckn cancel would carry the anchor's BPP booking and cancel the run for everyone
            RideRun.passengerLeave booking SBCR.ByUser
          else do
            SReschedule.ensureNotBeingRescheduled booking
            mRide <- B.runInReplica $ QR.findActiveByRBId booking.id
            dCancelRes <- DCancel.cancel booking mRide req SBCR.ByUser
            void $ withShortRetry $ CallBPP.cancelV2 merchantId dCancelRes.bppUrl =<< ACL.buildCancelReqV2 dCancelRes req.reallocate
        return Success
