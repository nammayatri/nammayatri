{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.Beckn.OnCancel (API, handler, onCancelWebhook) where

import qualified Beckn.ACL.OnCancel as ACL
import qualified Beckn.OnDemand.Utils.Common as Utils
import qualified Beckn.Types.Core.Taxi.API.OnCancel as OnCancel
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Types as Fields
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified Data.Text as T
import qualified Domain.Action.Beckn.Common as DCommon
import qualified Domain.Action.Beckn.OnCancel as DOnCancel
import Environment
import qualified EulerHS.Language as L
import Kernel.Beam.Types (TxnIdKey (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Utils.Common
import Kernel.Utils.Servant.SignatureAuth
import qualified SharedLogic.DummySignatureAuth as DummySig
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo as ActorInfo
import Tools.Error
import qualified Tools.Fields as Fields
import TransactionLogs.PushLogs

type API = OnCancel.OnCancelAPIV2

handler :: SignatureAuthResult -> FlowServer API
handler = onCancel

onCancelWebhook :: OnCancel.OnCancelReqV2 -> FlowHandler AckResponse
onCancelWebhook = onCancel DummySig.dummySignatureAuthResult

onCancel ::
  SignatureAuthResult ->
  OnCancel.OnCancelReqV2 ->
  FlowHandler AckResponse
onCancel authResult req = withFlowHandlerBecknAPI authResult.subscriber.subscriber_id . ActorInfo.withRequestIdActorInfo $ do
  transactionId <- Utils.getTransactionId req.onCancelReqContext
  L.setOptionLocal TxnIdKey transactionId
  Utils.withTransactionIdLogTag transactionId $ do
    logTagInfo "onCancel API Flow" $ "Received onCancel request:-" <> show req
    cancelMsg <- req.onCancelReqMessage & fromMaybeM (InvalidBecknSchema "Missing message in on_cancel")
    cancelStatus' <- cancelMsg.confirmReqMessageOrder.orderStatus & fromMaybeM (InvalidBecknSchema "Missing order.status in on_cancel message")
    logDebug $ "cancelStatus in bpp " <> cancelStatus'
    cancelStatus <- readMaybe (T.unpack cancelStatus') & fromMaybeM (InvalidBecknSchema $ "Invalid order.status:-" <> cancelStatus')
    case cancelStatus of
      Enums.CANCELLED -> processCancellationRequest True (const DOnCancel.onCancel)
      Enums.SOFT_CANCEL -> processCancellationRequest False DOnCancel.onSoftCancel
      _ -> throwError . InvalidBecknSchema $ "on_cancel order.status expected:-CANCELLED|SOFT_CANCEL, received:-" <> cancelStatus'
  pure Ack
  where
    processCancellationRequest ::
      Bool ->
      (Text -> DOnCancel.ValidatedOnCancelReq -> Flow ()) ->
      Flow ()
    processCancellationRequest inBackground domainOnCancelAction = do
      mbDOnCancelReq <- ACL.buildOnCancelReq req
      messageId <- Utils.getMessageIdText req.onCancelReqContext
      whenJust mbDOnCancelReq $ \onCancelReq ->
        unlessM (DCommon.isBookingAlreadyCancelled onCancelReq.bppBookingId) $
          Redis.whenWithLockRedis (onCancelLockKey messageId) 60 $ do
            validatedOnCancelReq <- DOnCancel.validateRequest onCancelReq
            let process =
                  Redis.whenWithLockRedis (onCancelProcessingLockKey messageId) 60 $ do
                    domainOnCancelAction messageId validatedOnCancelReq
                    fork "on cancel received pushing ondc logs" do
                      void $ pushLogs "on_cancel" (toJSON req) validatedOnCancelReq.booking.merchantId.getId "MOBILITY"
            if inBackground then fork "on cancel processing" process else process

onCancelLockKey :: Text -> Text
onCancelLockKey id = "Customer:OnCancel:MessageId-" <> id

onCancelProcessingLockKey :: Text -> Text
onCancelProcessingLockKey id = "Customer:OnCancel:Processing:MessageId-" <> id
