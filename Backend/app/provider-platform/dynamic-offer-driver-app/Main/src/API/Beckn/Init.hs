{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.Beckn.Init (API, handler) where

import qualified Beckn.ACL.Init as ACL
import qualified Beckn.ACL.OnInit as ACL
import qualified Beckn.OnDemand.Transformer.OndcScheduledRide.Init as OSRInit
import qualified Beckn.OnDemand.Transformer.OndcScheduledRide.OnInit as OSROnInit
import qualified Beckn.OnDemand.Utils.Callback as Callback
import qualified Beckn.OnDemand.Utils.Common as Utils
import qualified Beckn.OnDemand.Utils.OndcScheduledRide.Common as OSRCommon
import qualified Beckn.Types.Core.Taxi.API.Init as Init
import Beckn.Types.Core.Taxi.API.OnInit as OnInit
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified BecknV2.OnDemand.Utils.Context as ContextV2
import qualified Domain.Action.Beckn.Init as DInit
import qualified Domain.Types as DTrip
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Quote as Fields
import qualified Domain.Types.SearchRequest as Fields
import qualified Domain.Types.TransporterConfig as DTMT
import Environment
import qualified EulerHS.Language as L
import Kernel.Beam.Types (TxnIdKey (..))
import Kernel.Prelude hiding (init)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Beckn.Ack
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Beckn.Domain as Domain
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.Error.BaseError.HTTPError.BecknAPIError
import Kernel.Utils.Servant.SignatureAuth
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Servant hiding (throwError)
import SharedLogic.Cancel
import qualified SharedLogic.FarePolicy as SFP
import qualified SharedLogic.SharedRoute.Plan as SPlan
import qualified SharedLogic.SharedRoute.Run as Run
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.BecknConfig as QBC
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.SearchRequest as QSR
import qualified Tools.ActorInfo as ActorInfo
import qualified Tools.Fields as Fields
import TransactionLogs.PushLogs

type API =
  Capture "merchantId" (Id DM.Merchant)
    :> SignatureAuth 'Domain.MOBILITY "Authorization"
    :> Init.InitAPIV2

handler :: FlowServer API
handler = init

init ::
  Id DM.Merchant ->
  SignatureAuthResult ->
  Init.InitReqV2 ->
  FlowHandler AckResponse
init transporterId (SignatureAuthResult _ subscriber) reqV2 = withFlowHandlerBecknAPI subscriber.subscriber_id . ActorInfo.withRequestIdActorInfo $ do
  transactionId <- Utils.getTransactionId reqV2.initReqContext
  L.setOptionLocal TxnIdKey transactionId
  Utils.withTransactionIdLogTag transactionId $ do
    logTagInfo "Init APIV2 Flow" "Reached"
    (dInitReq, mbRequestBapUri, bapId, msgId, city, country, bppId, bppUri, isValueAddNP) <- do
      let context = reqV2.initReqContext
      Utils.validateContextBapUri subscriber context
      mbRequestBapUri <- Utils.getRequestCallbackBapUri context
      bppUri <- Utils.getContextBppUri context
      messageId <- Utils.getMessageId context
      bapId <- Utils.getContextBapId context
      city <- Utils.getContextCity context
      country <- Utils.getContextCountry context
      isValueAddNP <- CQVAN.isValueAddNP bapId
      dInitReq <- ACL.buildInitReqV2 subscriber reqV2 isValueAddNP
      pure (dInitReq, mbRequestBapUri, bapId, messageId, city, country, context.contextBppId, bppUri, isValueAddNP)

    -- Verifying: store the BAP's declared BAP_TERMS.STATIC_TERMS (if any)
    -- against its BapMetadata row, so it can be echoed back later at on_init.
    moc <- CQMOC.findByMerchantIdAndCity transporterId city >>= fromMaybeM (InvalidRequest $ "Operating City " <> show city <> " not supported or not found")
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = moc.id.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist moc.id.getId)
    let isOndcScheduledRideSupportEnabled = fromMaybe False transporterConfig.enableOndcScheduledRideSupport
    when isOndcScheduledRideSupportEnabled $ do
      let incomingOrderTags = reqV2.initReqMessage.confirmReqMessageOrder.orderTags
      OSRCommon.verifyIncomingStaticTerms (Id bapId) Domain.MOBILITY incomingOrderTags

    -- Pilot merchants: corrects Layer 1's echo-based fulfillment-id parse (unreliable once our fulfillment.type override runs) and patches in the wire item's add-ons, in one pass.
    dInitReq' <-
      if isOndcScheduledRideSupportEnabled
        then OSRInit.buildOndcScheduledRideInitReq transactionId reqV2 dInitReq
        else pure dInitReq

    mbOnDemandRun <- joinOnDemandRun transporterId transporterConfig moc dInitReq' transactionId
    -- a seat on a shared-route run names the run it is on (its fulfillment is the run's key); the run (its search request,
    -- quote and booking, with an id of their own) is made on the first seat's init, and every seat's init is validated
    -- against the live run's quote
    dInitReq'' <- case dInitReq'.sharedRun of
      Nothing -> pure $ maybe dInitReq' (\run -> dInitReq' {DInit.fulfillmentId = DInit.QuoteId (Id run.quoteId)}) mbOnDemandRun
      Just runSpec -> do
        transporter <- QM.findById transporterId >>= fromMaybeM (MerchantNotFound transporterId.getId)
        runMoc <- CQMOC.findByMerchantIdAndCity transporterId dInitReq'.bapCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> transporterId.getId <> " city: " <> show dInitReq'.bapCity)
        run <- Run.ensureRunFromInit transporter runMoc (Run.RunOrigin {bapId = dInitReq'.bapId, bapUri = dInitReq'.bapUri}) runSpec
        pure dInitReq' {DInit.fulfillmentId = DInit.QuoteId (Id run.quoteId)}
    let txnId = Just transactionId
        -- a run's seat is told apart by its message (the seat's booking id): a rider who left the run and joins it again
        -- has the same transaction, and their new seat's init is not the old one's repeated
        initFulfillmentId = DInit.initLockScope (if isJust mbOnDemandRun then dInitReq' else dInitReq'') (if isJust dInitReq''.sharedRun then msgId else transactionId)
    Redis.whenWithLockRedis (initLockKey initFulfillmentId) 60 $ do
      mbProcessed :: Maybe Text <- Redis.withMasterRedis $ Redis.get (initProcessedKey initFulfillmentId)
      unless (isJust mbProcessed) $ do
        validatedRes <- DInit.validateRequest transporterId dInitReq'' isOndcScheduledRideSupportEnabled
        fork "init request processing" $ do
          Redis.whenWithLockRedis (initProcessingLockKey initFulfillmentId) 60 $ do
            dInitRes <-
              callWithErrorHandling validatedRes.searchRequest.transactionId $ do
                DInit.handler transporterId dInitReq'' validatedRes
            internalEndPointHashMap <- asks (.internalEndPointHashMap)
            let vehicleCategory = Utils.mapServiceTierToCategory dInitRes.booking.vehicleServiceTier
            bppConfig <- QBC.findByMerchantIdDomainAndVehicle dInitRes.transporter.id (show Context.MOBILITY) vehicleCategory >>= fromMaybeM (InternalError "Beckn Config not found")

            fork "init received pushing ondc logs" do
              void $ pushLogs "init" (toJSON reqV2) transporterId.getId "MOBILITY"
            ttl <- bppConfig.onInitTTLSec & fromMaybeM (InternalError "Invalid ttl") <&> Utils.computeTtlISO8601
            bapUri <- Utils.getBookingBapUri mbRequestBapUri dInitRes.booking
            context <- ContextV2.buildContextV2 Context.ON_INIT Context.MOBILITY msgId txnId bapId bapUri bppId bppUri city country (Just ttl)
            void . handle (errHandler (transactionId <$ mbOnDemandRun) dInitRes.booking dInitRes.transporter) $
              Callback.withCallback dInitRes.transporter "on_init" OnInit.onInitAPIV2 bapUri internalEndPointHashMap (errHandlerV2 context) $ do
                mbFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback dInitRes.booking.quoteId
                let onInitMessage' = ACL.mkOnInitMessageV2 isValueAddNP dInitRes bppConfig mbFarePolicy
                -- Pilot merchants get BPP_TERMS and ROUTE_INFO added to the on_init order.
                onInitMessage <-
                  if isOndcScheduledRideSupportEnabled
                    then OSROnInit.ondcScheduledRideOnInitMessageBuild dInitRes.booking bapId bppConfig onInitMessage'
                    else pure onInitMessage'
                pure $
                  Spec.OnInitReq
                    { onInitReqContext = context,
                      onInitReqError = Nothing,
                      onInitReqMessage = Just onInitMessage
                    }
            Redis.setExp (initProcessedKey initFulfillmentId) ("PROCESSED" :: Text) 300

    pure Ack
  where
    errHandler mbSeatKey booking transporter exc
      | Just BecknAPICallError {} <- fromException @BecknAPICallError exc = Run.cancelSeat mbSeatKey booking Nothing transporter >> pure Ack
      | Just ExternalAPICallError {} <- fromException @ExternalAPICallError exc = Run.cancelSeat mbSeatKey booking Nothing transporter >> pure Ack
      | otherwise = throwM exc

    callWithErrorHandling transactionId action = do
      exep <- withTryCatch "init:callWithErrorHandling" action
      case exep of
        Left e -> do
          logError $ "cancelSearchInitLock | Init release (api error) | txn=" <> transactionId
          Redis.unlockRedis (mkCancelSearchInitLockKey transactionId)
          someExceptionToAPIErrorThrow e
        Right a -> do
          logError $ "cancelSearchInitLock | Init release (api success) | txn=" <> transactionId
          Redis.unlockRedis (mkCancelSearchInitLockKey transactionId)
          pure a

    someExceptionToAPIErrorThrow exc
      | Just (HTTPException err) <- fromException exc = throwError err
      | Just (BaseException err) <- fromException exc =
        throwError . InternalError . fromMaybe (show err) $ toMessage err
      | otherwise = throwError . InternalError $ show exc

joinOnDemandRun :: Id DM.Merchant -> DTMT.TransporterConfig -> DMOC.MerchantOperatingCity -> DInit.InitReq -> Text -> Flow (Maybe DRB.Booking)
joinOnDemandRun transporterId transporterConfig moc req transactionId = case (req.sharedRun, req.fulfillmentId) of
  (Nothing, DInit.QuoteId quoteId) | SPlan.sharedRideEnabled transporterConfig.sharedRideConfig -> do
    mbQuote <- QQuote.findById quoteId
    case mbQuote of
      Just quote | DTrip.isSharedRouteTrip quote.tripCategory -> do
        riderSearch <- QSR.findById quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
        mbProcessed :: Maybe Text <- Redis.withMasterRedis $ Redis.get (initProcessedKey (DInit.initLockScope req transactionId))
        if riderSearch.transactionId /= transactionId || isJust mbProcessed
          then pure Nothing
          else do
            now <- getCurrentTime
            when (quote.validTill < now) $ throwError (QuoteExpired quote.id.getId)
            transporter <- QM.findById transporterId >>= fromMaybeM (MerchantNotFound transporterId.getId)
            Just <$> Run.joinFromInit (SPlan.settingsOf transporterConfig.sharedRideConfig) transporter moc (Run.RunOrigin {bapId = req.bapId, bapUri = req.bapUri}) quote riderSearch transactionId
      _ -> pure Nothing
  _ -> pure Nothing

initLockKey :: Text -> Text
initLockKey id = "Driver:Init:DriverQuoteId-" <> id

initProcessingLockKey :: Text -> Text
initProcessingLockKey id = "Driver:Init:Processing:DriverQuoteId-" <> id

initProcessedKey :: Text -> Text
initProcessedKey id = "Driver:Init:Processed:FulfillmentId-" <> id

errHandlerV2 :: Spec.Context -> BecknAPIError -> Spec.OnInitReq
errHandlerV2 context (BecknAPIError err) =
  Spec.OnInitReq
    { onInitReqContext = context,
      onInitReqError = Just err',
      onInitReqMessage = Nothing
    }
  where
    err' =
      Spec.Error
        { errorCode = Just err.code,
          errorMessage = err.message >>= \m -> Just $ encodeToText err._type <> " " <> m,
          errorPaths = err.path
        }
