{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.Beckn.OnUpdate (API, handler, onUpdateWebhook) where

import qualified Beckn.ACL.OnUpdate as ACL
import qualified Beckn.OnDemand.Utils.Common as Utils
import qualified Beckn.Types.Core.Taxi.API.OnUpdate as OnUpdate
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified Domain.Action.Beckn.Common as Fields
import qualified Domain.Action.Beckn.OnUpdate as DOnUpdate
import Environment
import qualified EulerHS.Language as L
import Kernel.Beam.Types (TxnIdKey (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Utils.Common
import Kernel.Utils.Servant.SignatureAuth
import qualified SharedLogic.DummySignatureAuth as DummySig
import Storage.Beam.SystemConfigs ()
import qualified Storage.Queries.Booking as QRB
import qualified Tools.ActorInfo as ActorInfo
import Tools.Error
import qualified Tools.Fields as Fields
import TransactionLogs.PushLogs

type API = OnUpdate.OnUpdateAPIV2

handler :: SignatureAuthResult -> FlowServer API
handler = onUpdate

onUpdateWebhook :: OnUpdate.OnUpdateReqV2 -> FlowHandler AckResponse
onUpdateWebhook = onUpdate DummySig.dummySignatureAuthResult

onUpdate ::
  SignatureAuthResult ->
  OnUpdate.OnUpdateReqV2 ->
  FlowHandler AckResponse
onUpdate authResult reqV2 = withFlowHandlerBecknAPI authResult.subscriber.subscriber_id . ActorInfo.withRequestIdActorInfo $ do
  transactionId <- Utils.getTransactionId reqV2.onUpdateReqContext
  L.setOptionLocal TxnIdKey transactionId
  Utils.withTransactionIdLogTag transactionId $ do
    logTagInfo "onUpdateAPIV2" $ "Received onUpdate API call:-" <> show reqV2
    mbDOnUpdateReq <- ACL.buildOnUpdateReqV2 reqV2
    messageId <- Utils.getMessageIdText reqV2.onUpdateReqContext

    whenJust mbDOnUpdateReq $ \onUpdateReq ->
      unlessM (DOnUpdate.isAlreadyApplied onUpdateReq) $
        withMessageLock onUpdateReq (onUpdateLockKey messageId) $ do
          validatedOnUpdateReq <- DOnUpdate.validateRequest onUpdateReq
          let onUpdateProcessAction =
                withMessageLock onUpdateReq (onUpdateProcessngLockKey messageId) $
                  DOnUpdate.onUpdate validatedOnUpdateReq
          case validatedOnUpdateReq of
            DOnUpdate.OUValidatedRideAssignedReq req -> do
              -- Have made Ride assigned as Synchronous as for Ride OTP Flow for On Us,
              -- the Ride Assigned and Ride Started is triggered together, it assumes that Ride Assigned should be synchronous.
              if req.isSynchronousOnUpdateProcessing
                then onUpdateProcessAction
                else fork "on update processing" $ onUpdateProcessAction
            DOnUpdate.OUValidatedEstimateRepetitionReq _ -> onUpdateProcessAction
            DOnUpdate.OUValidatedQuoteRepetitionReq _ -> onUpdateProcessAction
            DOnUpdate.OUValidatedDestinationReachedReq _ -> onUpdateProcessAction
            -- Applied before the ack: the provider marks an accept done only once acked, so a failure here must reach it
            -- for the driver to retry.
            DOnUpdate.OUValidatedAcUpgradeUpdateReq _ -> onUpdateProcessAction
            DOnUpdate.OUValidatedReturnTripStartedReq _ -> onUpdateProcessAction
            _ -> fork "on update processing" $ onUpdateProcessAction
          fork "on update received pushing ondc logs" do
            booking <- case validatedOnUpdateReq of
              DOnUpdate.OUValidatedScheduledRideAssignedReq req -> QRB.findByBPPBookingId req.bookingDetails.bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> req.bookingDetails.bppBookingId.getId)
              DOnUpdate.OUValidatedRideAssignedReq req -> QRB.findByBPPBookingId req.bookingDetails.bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> req.bookingDetails.bppBookingId.getId)
              DOnUpdate.OUValidatedRideStartedReq req -> QRB.findByBPPBookingId req.bookingDetails.bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> req.bookingDetails.bppBookingId.getId)
              DOnUpdate.OUValidatedRideCompletedReq req -> QRB.findByBPPBookingId req.bookingDetails.bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> req.bookingDetails.bppBookingId.getId)
              DOnUpdate.OUValidatedBookingCancelledReq req -> QRB.findByBPPBookingId req.bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> req.bppBookingId.getId)
              DOnUpdate.OUValidatedBookingReallocationReq req -> return req.booking
              DOnUpdate.OUValidatedDriverArrivedReq req -> QRB.findByBPPBookingId req.bookingDetails.bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId:-" <> req.bookingDetails.bppBookingId.getId)
              DOnUpdate.OUValidatedEstimateRepetitionReq req -> return req.booking
              DOnUpdate.OUValidatedQuoteRepetitionReq req -> return req.booking
              DOnUpdate.OUValidatedNewMessageReq req -> return req.booking
              DOnUpdate.OUValidatedSafetyAlertReq req -> return req.booking
              DOnUpdate.OUValidatedPhoneCallRequestEventReq req -> return req.booking
              DOnUpdate.OUValidatedPhoneCallCompletedEventReq req -> return req.booking
              DOnUpdate.OUValidatedStopArrivedReq req -> return req.booking
              DOnUpdate.OUValidatedStopsUpdatedReq req -> return req.booking
              DOnUpdate.OUValidatedFarePaidReq req -> return req.booking
              DOnUpdate.OUValidatedEditDestSoftUpdateReq req -> return req.booking
              DOnUpdate.OUValidatedEditDestConfirmUpdateReq req -> return req.booking
              DOnUpdate.OUValidatedTollCrossedEventReq req -> return req.booking
              DOnUpdate.OUValidatedDestinationReachedReq req -> return req.booking
              DOnUpdate.OUValidatedDriverNearPickupReq req -> return req.booking
              DOnUpdate.OUValidatedRideFareUpdatedReq req -> return req.booking
              DOnUpdate.OUValidatedReturnTripStartedReq req -> return req.booking
              DOnUpdate.OUValidatedEstimatedEndTimeRangeReq req -> return req.booking
              DOnUpdate.OUValidatedParcelImageFileUploadReq req -> return req.booking
              DOnUpdate.OUValidatedChangeServiceTierReq req -> return req.booking
              DOnUpdate.OUValidatedAddBaggageReq req -> return req.booking
              DOnUpdate.OUValidatedAcUpgradeUpdateReq req -> return req.booking
              DOnUpdate.OUValidatedEditDestError _ -> throwError $ InternalError "Error request is not supported for network observability"
            void $ pushLogs "on_update" (toJSON reqV2) booking.merchantId.getId "MOBILITY"
  pure Ack
  where
    -- A message already being handled is skipped and acked. Not an AC upgrade: the provider takes the ack as "saved",
    -- while the attempt in progress may still fail, so it gets an error and sends the update again.
    withMessageLock onUpdateReq key action = case onUpdateReq of
      DOnUpdate.OUAcUpgradeUpdateReq _ ->
        Redis.whenWithLockRedisAndReturnValue key 60 action
          >>= either (const . throwError $ InternalError "This AC upgrade update is already being handled") pure
      _ -> Redis.whenWithLockRedis key 60 action

onUpdateLockKey :: Text -> Text
onUpdateLockKey id = "Customer:OnUpdate:MessageId-" <> id

onUpdateProcessngLockKey :: Text -> Text
onUpdateProcessngLockKey id = "Customer:OnUpdate:Processing:MessageId-" <> id
