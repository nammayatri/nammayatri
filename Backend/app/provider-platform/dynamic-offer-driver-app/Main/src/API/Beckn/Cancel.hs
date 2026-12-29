{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.Beckn.Cancel (API, handler) where

import qualified Beckn.ACL.Cancel as ACL
import qualified Beckn.ACL.OnCancel as ACL
import qualified Beckn.OnDemand.Utils.Callback as Callback
import qualified Beckn.OnDemand.Utils.Common as Utils
import qualified Beckn.Types.Core.Taxi.API.Cancel as Cancel
import Beckn.Types.Core.Taxi.API.OnCancel as OnCancel
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified BecknV2.OnDemand.Utils.Context as ContextV2
import qualified Data.Aeson as A
import qualified Data.Text as T
import qualified Domain.Action.Beckn.Cancel as DCancel
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.CancellationReason as DTCR
import qualified Domain.Types.Common as DTC
import Domain.Types.Merchant (Merchant)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.OnCancel as OC
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SearchTry as Fields
import qualified Domain.Types.SharedRoute as DSharedRoute
import Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Types (TxnIdKey (..))
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Beckn.Ack
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Beckn.Domain as Domain
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.Servant.SignatureAuth
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Servant hiding (throwError)
import qualified SharedLogic.CancellationOrchestrator as SCO
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.Finance.InvoiceDocument as InvoiceDocument
import qualified SharedLogic.FindAnotherDriver as FindAnotherDriver
import qualified SharedLogic.OndcCancellationReason as SOCR
import qualified SharedLogic.SearchTryLocker as STL
import qualified SharedLogic.SharedRoute.Plan as SPlan
import qualified SharedLogic.SharedRoute.Run as Run
import SharedLogic.SyncRide (rideSync)
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.BecknConfig as QBC
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Storage.Queries.Booking as QRB
import qualified Storage.Queries.Ride as QRide
import Storage.Queries.SearchTry as QST
import qualified Tools.ActorInfo as ActorInfo
import Tools.Error
import qualified Tools.Fields as Fields
import TransactionLogs.PushLogs

type API =
  Capture "merchantId" (Id Merchant)
    :> SignatureAuth 'Domain.MOBILITY "Authorization"
    :> Cancel.CancelAPIV2

handler :: FlowServer API
handler = cancel

cancel ::
  Id DM.Merchant ->
  SignatureAuthResult ->
  Cancel.CancelReqV2 ->
  FlowHandler AckResponse
cancel transporterId subscriber reqV2 = withFlowHandlerBecknAPI subscriber.subscriber.subscriber_id . ActorInfo.withRequestIdActorInfo $ do
  (dCancelReq, mbRequestBapUri, bapId, msgId, city, country, txnId, bppId, bppUri) <- do
    transactionId <- Utils.getTransactionId reqV2.cancelReqContext
    L.setOptionLocal TxnIdKey transactionId
    Utils.withTransactionIdLogTag transactionId $ do
      logTagInfo "Cancel APIV2 Flow" "Reached"
      dCancelReq <- ACL.buildCancelReqV2 reqV2
      let context = reqV2.cancelReqContext
      mbRequestBapUri <- Utils.getRequestCallbackBapUri context
      bppUri <- Utils.getContextBppUri context
      messageId <- Utils.getMessageId context
      bapId <- Utils.getContextBapId context
      city <- Utils.getContextCity context
      country <- Utils.getContextCountry context
      pure (dCancelReq, mbRequestBapUri, bapId, messageId, city, country, Just transactionId, context.contextBppId, bppUri)

  logDebug $ "Cancel Request: " <> T.pack (show dCancelReq)
  case dCancelReq of
    DCancel.CancelRide cancelRideReq -> do
      internalEndPointHashMap <- asks (.internalEndPointHashMap)
      merchant <- CQM.findById transporterId >>= fromMaybeM (MerchantDoesNotExist transporterId.getId)
      booking <- QRB.findById cancelRideReq.bookingId >>= fromMaybeM (BookingDoesNotExist cancelRideReq.bookingId.getId)
      callbackUrl <- Utils.getBookingBapUri mbRequestBapUri booking
      if (booking.status == DBooking.COMPLETED)
        then do
          logError $ "Completed booking cancel request received for ride id : " <> cancelRideReq.bookingId.getId
          mbRide <- QRide.findActiveByRBId booking.id
          void $ rideSync Nothing mbRide booking merchant False
          return Ack
        else do
          fork "cancel received pushing ondc logs" do
            void $ pushLogs "cancel" (toJSON reqV2) merchant.id.getId "MOBILITY"
          let vehicleCategory = Utils.mapServiceTierToCategory booking.vehicleServiceTier
          bppConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id (show Context.MOBILITY) vehicleCategory >>= fromMaybeM (InternalError "Beckn Config not found")
          ttl <- bppConfig.onCancelTTLSec & fromMaybeM (InternalError "Invalid ttl") <&> Utils.computeTtlISO8601
          context <- ContextV2.buildContextV2 Context.ON_CANCEL Context.MOBILITY msgId txnId bapId callbackUrl bppId bppUri city country (Just ttl)
          let cancelStatus = A.decode . A.encode =<< cancelRideReq.cancelStatus
          onDemandSeatStays <- case (cancelStatus, txnId) of
            (Just Enums.CONFIRM_CANCEL, Just seatKey) | SPlan.isOnDemandRun booking -> do
              void $ DCancel.validateCancelRequest transporterId subscriber cancelRideReq
              Run.leaveRun booking seatKey
            _ -> pure False
          case cancelStatus of
            Just Enums.CONFIRM_CANCEL
              | onDemandSeatStays -> logInfo $ "shared ride " <> booking.id.getId <> ": a seat left; the run goes on"
            -- a seat left a shared-route run that still carries other riders (the rider platform says so): one passenger
            -- fewer, and the run goes on; the run's last seat, or ops dropping the run, cancels it below like any booking
            Just Enums.CONFIRM_CANCEL
              | DTC.isSharedRouteTrip booking.tripCategory && not (SPlan.isOnDemandRun booking) && cancelRideReq.cancellationReason == Just DSharedRoute.seatLeftCancellationReason && fromMaybe 0 booking.numberOfPassengers > 1 -> do
                let remaining = fromMaybe 0 booking.numberOfPassengers - 1
                QRB.updateNumberOfPassengers (Just remaining) booking.id
                -- the stops nobody uses without that rider leave the run
                let emptyStops = fromMaybe [] (cancelRideReq.cancellationReasonLongDesc >>= decodeFromText) :: [Text]
                unless (null emptyStops) $ do
                  mbRide <- QRide.findActiveByRBId booking.id
                  Run.removeEmptyStops booking mbRide emptyStops
                  whenJust mbRide $ \ride -> fork "FleetEngine:runStopsChanged" $ do
                    changed <- QRB.findById booking.id >>= fromMaybeM (BookingDoesNotExist booking.id.getId)
                    Run.tellFleetEngineStopsChanged booking changed ride
                logInfo $ "shared run " <> booking.id.getId <> ": a seat left on the rider platform; " <> show remaining <> " riders remain"
            Just Enums.CONFIRM_CANCEL -> do
              Redis.whenWithLockRedis (cancelLockKey cancelRideReq.bookingId.getId) 60 $ do
                (_merchant, _booking) <- DCancel.validateCancelRequest transporterId subscriber cancelRideReq
                mbActiveSearchTry <- QST.findActiveTryByQuoteId _booking.quoteId
                fork ("cancelBooking:" <> cancelRideReq.bookingId.getId) $ do
                  (isReallocated, cancellationCharge, mbUpdatedRide, resolvedReasonCode) <- DCancel.cancel cancelRideReq merchant booking mbActiveSearchTry
                  -- Re-read the booking so finance_invoice_id (set by the cancellation ledger
                  -- flow) is visible, then materialise + presign the cancellation invoice PDF
                  -- so on_cancel's order.documents can carry it. Runs inside this fork, off the ACK path.
                  mbUpdatedBooking <- QRB.findById booking.id
                  mbInvoiceDocumentUrl <- maybe (pure Nothing) InvoiceDocument.getInvoiceDocumentUrl mbUpdatedBooking
                  let onCancelBuildReq =
                        OC.DBookingCancelledReqV2
                          { booking = booking,
                            cancellationSource = DBCR.ByUser,
                            cancellationFee = cancellationCharge,
                            cancellationReasonCode = resolvedReasonCode,
                            mbRide = mbUpdatedRide,
                            mbInvoiceDocumentUrl = mbInvoiceDocumentUrl
                          }
                  unless isReallocated $ do
                    buildOnCancelMessageV2 <- ACL.buildOnCancelMessageV2 merchant (Just city) (Just country) (show Enums.CANCELLED) (OC.BookingCancelledBuildReqV2 onCancelBuildReq) (Just msgId)
                    void $
                      Callback.withCallback merchant "on_cancel" OnCancel.onCancelAPIV2 callbackUrl internalEndPointHashMap (errHandler context) $ do
                        pure buildOnCancelMessageV2
            Just Enums.SOFT_CANCEL -> do
              mbRide <- QRide.findActiveByRBId booking.id
              mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
              resolvedReasonCode <-
                SOCR.resolveCancellationReasonCode
                  mbTransporterConfig
                  cancelRideReq.ondcCancellationReasonId
                  cancelRideReq.cancellationReason
              mbChargesOutcome <- maybe (return Nothing) (\ride -> DCancel.getCancellationCharges booking ride DBCR.ByUser (DTCR.CancellationReasonCode <$> resolvedReasonCode)) mbRide
              -- getCancellationCharges returns the base (tax-exclusive); add tax to get the total fee
              let mbFeeTax = mbChargesOutcome >>= (.feeTax)
                  cancellationCharges = (\base -> PriceAPIEntity {amount = base + Tax.taxTotal mbFeeTax, currency = booking.currency}) <$> (mbChargesOutcome >>= (.fee))
                  customerPaymentCharge = maybe 0 (\(charge, chargeTax) -> FC.customerBorneCancellationCharge booking.paymentChargeDetails (Just charge) chargeTax) $ do
                    outcome <- mbChargesOutcome
                    total <- (.amount) <$> cancellationCharges
                    SCO.cancellationPaymentChargeOf booking outcome.collectionMode total
                  grossCancellationCharges = (\charges -> PriceAPIEntity {amount = charges.amount + customerPaymentCharge, currency = charges.currency}) <$> cancellationCharges
              let mbQuotedRide =
                    mbRide <&> \ride ->
                      ride
                        { DRide.cancellationFeeIfCancelled = (.amount) <$> cancellationCharges,
                          DRide.cancellationFeeTaxIfCancelled = (.total) <$> mbFeeTax,
                          DRide.cancellationConsequenceRowIdIfCancelled = mbChargesOutcome >>= (.consequenceRowId)
                        }
              whenJust mbQuotedRide $ \ride ->
                QRide.updateCancellationQuoteIfCancelled ride.cancellationFeeIfCancelled ride.cancellationFeeTaxIfCancelled ride.cancellationConsequenceRowIdIfCancelled ride.id
              -- A trip whose driver was swapped away while a fee applied is cancelled at fault until a new
              -- driver accepts (Domain.Action.Beckn.Cancel); the swap mark says so
              mbSwapCancelQuote <- FindAnotherDriver.swapCancelQuote booking mbRide
              let onCancelBuildReq =
                    OC.DBookingCancelledReqV2
                      { booking = booking,
                        cancellationSource = DBCR.ByUser,
                        cancellationFee = grossCancellationCharges <|> mbSwapCancelQuote,
                        cancellationReasonCode = resolvedReasonCode,
                        mbRide = mbQuotedRide,
                        -- soft-cancel is a pre-cancel fee preview; no invoice exists yet
                        mbInvoiceDocumentUrl = Nothing
                      }
              buildOnCancelMessageV2 <- ACL.buildOnCancelMessageV2 merchant (Just city) (Just country) (show Enums.SOFT_CANCEL) (OC.BookingCancelledBuildReqV2 onCancelBuildReq) (Just msgId)
              -- Our own BAP waits on this callback to return the fee in its soft-cancel response
              isOwnBap <- CQVAN.isValueAddNP booking.bapId
              void $
                if isOwnBap
                  then Callback.withCallbackInline merchant "on_cancel" OnCancel.onCancelAPIV2 callbackUrl internalEndPointHashMap (errHandler context) (pure buildOnCancelMessageV2)
                  else Callback.withCallback merchant "on_cancel" OnCancel.onCancelAPIV2 callbackUrl internalEndPointHashMap (errHandler context) (pure buildOnCancelMessageV2)
            _ -> throwError $ InvalidRequest "Invalid cancel status"
          return Ack
    DCancel.CancelSearch cancelSearchReq -> do
      searchTry <- DCancel.validateCancelSearchRequest transporterId subscriber cancelSearchReq
      -- Lock Description: This is a Lock held between Driver Respond and Cancel Search, if Driver Respond Quote is OnGoing then the Cancel Search will fail with `DriverAlreadyQuoted`.
      -- Lock Release: Held for 5 seconds once acquired, never released.
      lockAndCall searchTry $ do
        DCancel.cancelSearch transporterId searchTry
      return Ack
  where
    lockAndCall searchTry action = STL.whenSearchTryCancellable searchTry.id action

cancelLockKey :: Text -> Text
cancelLockKey id = "Driver:Cancel:BookingId-" <> id

errHandler :: Spec.Context -> BecknAPIError -> Spec.OnCancelReq
errHandler context (BecknAPIError err) =
  Spec.OnCancelReq
    { onCancelReqContext = context,
      onCancelReqError = Just err',
      onCancelReqMessage = Nothing
    }
  where
    err' =
      Spec.Error
        { errorCode = Just err.code,
          errorMessage = err.message >>= \m -> Just $ encodeToText err._type <> " " <> m,
          errorPaths = err.path
        }
