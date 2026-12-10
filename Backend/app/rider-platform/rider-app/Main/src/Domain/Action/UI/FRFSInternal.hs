module Domain.Action.UI.FRFSInternal
  ( getFrfsTripRouteManifest,
    postFrfsTripNotifyTripStarted,
    postFrfsTripNotifyTripEnded,
    postFrfsTripStopNotifyApproaching,
    postMultimodalTicketVerify,
    postFrfsOnboardIssueTickets,
    postFrfsOnboardVoidTickets,
    postFrfsOnboardDutyPack,
    postFrfsOnboardCreateUpiSale,
    postFrfsOnboardUpiSaleStatus,
  )
where

import qualified API.Types.UI.FRFSInternal
import qualified API.Types.UI.FRFSTicketService
import qualified API.Types.UI.MultimodalConfirm as MMTypes
import qualified Domain.Action.UI.FRFSTicketService as FRFSTicketService
import qualified Domain.Action.UI.MultimodalConfirm as MultimodalConfirm
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id (Id, ShortId (..))
import Kernel.Utils.Common
import qualified SharedLogic.FRFSOnboardTicket as OnboardTicket
import qualified Storage.CachedQueries.Merchant as QMerchant
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Tools.Fields as Fields

getFrfsTripRouteManifest ::
  Text ->
  Text ->
  Maybe Text ->
  Environment.Flow API.Types.UI.FRFSTicketService.FRFSTripPassengerManifestResp
getFrfsTripRouteManifest tripId routeId mbToken = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == mbToken) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  FRFSTicketService.buildTripRouteManifest tripId routeId

postFrfsTripNotifyTripStarted ::
  Text ->
  Maybe Text ->
  Environment.Flow APISuccess.APISuccess
postFrfsTripNotifyTripStarted tripId mbToken = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == mbToken) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  fork ("notifyBusTripStartedForTrip" <> tripId) (FRFSTicketService.notifyBusTripStartedForTrip tripId)
  pure APISuccess.Success

postFrfsTripNotifyTripEnded ::
  Text ->
  Maybe Text ->
  Environment.Flow APISuccess.APISuccess
postFrfsTripNotifyTripEnded tripId mbToken = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == mbToken) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  fork ("handleBusTripEndedForTrip" <> tripId) (FRFSTicketService.handleBusTripEndedForTrip tripId)
  pure APISuccess.Success

postFrfsTripStopNotifyApproaching ::
  Text ->
  Text ->
  Maybe Text ->
  API.Types.UI.FRFSInternal.NotifyBusApproachingReq ->
  Environment.Flow APISuccess.APISuccess
postFrfsTripStopNotifyApproaching tripId stopCode mbToken req = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == mbToken) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  -- One endpoint, two event kinds distinguished by thresholdType — dispatched to separate flows.
  case (req.thresholdType, req.crossedStopId) of
    ("crossed", Just _) -> fork ("notifyBusPrevStopCrossedForTrip" <> tripId <> stopCode) (FRFSTicketService.notifyBusPrevStopCrossedForTrip tripId stopCode req)
    ("crossed", Nothing) -> logWarning $ "Dropping crossed stop-notification for trip " <> tripId <> " stop " <> stopCode <> ": missing crossedStopId"
    _ -> fork ("notifyBusApproachingStopForTrip" <> tripId <> stopCode) (FRFSTicketService.notifyBusApproachingStopForTrip tripId stopCode req)
  pure APISuccess.Success

-- | BPP-internal ticket verify: called by peer BPPs (e.g. anna-checker via
-- dynamic-offer-driver-app) that don't have a customer session but need to
-- validate a scanned QR against this BAP's booking data.
-- Argument order is fixed by NammaDSL's generated wrapper (alphabetized query
-- params come first, then headers, then body): city → merchantId → token → req.
postMultimodalTicketVerify ::
  Context.City ->
  Text ->
  Maybe Text ->
  MMTypes.MultimodalTicketVerifyReq ->
  Environment.Flow MMTypes.MultimodalTicketVerifyResp
postMultimodalTicketVerify city merchantShortId mbToken req = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == mbToken) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  merchant <- QMerchant.findByShortId (ShortId merchantShortId) >>= fromMaybeM (MerchantNotFound merchantShortId)
  MultimodalConfirm.postMultimodalTicketVerify (Nothing, merchant.id) city req

-- | Conductor cash sales uploaded from the phone. Each sale is saved on its own, so one
-- bad sale is reported back instead of failing the batch. Argument order as above.
postFrfsOnboardIssueTickets ::
  Context.City ->
  Text ->
  Maybe Text ->
  API.Types.UI.FRFSInternal.IssueOnboardTicketsReq ->
  Environment.Flow API.Types.UI.FRFSInternal.IssueOnboardTicketsResp
postFrfsOnboardIssueTickets city merchantShortId mbToken req = do
  (merchantId, mocId) <- resolveOnboardCity city merchantShortId mbToken
  results <- forM req.sales $ \sale -> do
    outcome <- try @_ @SomeException $ OnboardTicket.issueOnboardTicket merchantId mocId sale
    pure $ toResult sale.clientTxnId outcome
  pure $ API.Types.UI.FRFSInternal.IssueOnboardTicketsResp {results = results}
  where
    toResult txnId outcome =
      let mk result ticketId reason = API.Types.UI.FRFSInternal.OnboardSaleResult {clientTxnId = txnId, result = result, ticketId = ticketId, reason = reason}
       in case outcome of
            Right (OnboardTicket.Saved bId) -> mk "SAVED" (Just bId.getId) Nothing
            Right (OnboardTicket.AlreadySaved bId) -> mk "ALREADY_SAVED" (Just bId.getId) Nothing
            Right (OnboardTicket.Rejected why) -> mk "REJECTED" Nothing (Just why)
            Left err -> mk "REJECTED" Nothing (Just (show err))

-- | Void sales that were issued on board. A void that arrives before its sale is NOT_FOUND, so the phone retries.
postFrfsOnboardVoidTickets ::
  Context.City ->
  Text ->
  Maybe Text ->
  API.Types.UI.FRFSInternal.VoidOnboardTicketsReq ->
  Environment.Flow API.Types.UI.FRFSInternal.VoidOnboardTicketsResp
postFrfsOnboardVoidTickets city merchantShortId mbToken req = do
  void $ resolveOnboardCity city merchantShortId mbToken
  results <- forM req.voids $ \v -> do
    outcome <- try @_ @SomeException $ OnboardTicket.voidOnboardTicket v
    pure $ API.Types.UI.FRFSInternal.OnboardVoidResult {clientTxnId = v.clientTxnId, result = either (const "FAILED") label outcome}
  pure $ API.Types.UI.FRFSInternal.VoidOnboardTicketsResp {results = results}
  where
    label = \case
      OnboardTicket.Voided -> "VOIDED"
      OnboardTicket.AlreadyVoided -> "ALREADY_VOIDED"
      OnboardTicket.VoidNotFound -> "NOT_FOUND"
      OnboardTicket.VoidDenied -> "DENIED"

postFrfsOnboardDutyPack ::
  Context.City ->
  Text ->
  Maybe Text ->
  API.Types.UI.FRFSInternal.OnboardDutyPackReq ->
  Environment.Flow API.Types.UI.FRFSInternal.OnboardDutyPackResp
postFrfsOnboardDutyPack city merchantShortId mbToken req = do
  (merchantId, mocId) <- resolveOnboardCity city merchantShortId mbToken
  OnboardTicket.buildDutyPack merchantId mocId req

postFrfsOnboardCreateUpiSale ::
  Context.City ->
  Text ->
  Maybe Text ->
  API.Types.UI.FRFSInternal.OnboardSaleReq ->
  Environment.Flow API.Types.UI.FRFSInternal.UpiSaleResp
postFrfsOnboardCreateUpiSale city merchantShortId mbToken req = do
  (merchantId, mocId) <- resolveOnboardCity city merchantShortId mbToken
  OnboardTicket.createUpiSale merchantId mocId req

postFrfsOnboardUpiSaleStatus ::
  Context.City ->
  Text ->
  Maybe Text ->
  API.Types.UI.FRFSInternal.UpiSaleStatusReq ->
  Environment.Flow API.Types.UI.FRFSInternal.UpiSaleResp
postFrfsOnboardUpiSaleStatus city merchantShortId mbToken req = do
  (merchantId, _) <- resolveOnboardCity city merchantShortId mbToken
  OnboardTicket.upiSaleStatus merchantId req

-- All on-board endpoints share the internal key check and the merchant and city lookup.
resolveOnboardCity :: Context.City -> Text -> Maybe Text -> Environment.Flow (Id DM.Merchant, Id DMOC.MerchantOperatingCity)
resolveOnboardCity city merchantShortId mbToken = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == mbToken) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  merchant <- QMerchant.findByShortId (ShortId merchantShortId) >>= fromMaybeM (MerchantNotFound merchantShortId)
  moc <- CQMOC.findByMerchantIdAndCity merchant.id city >>= fromMaybeM (MerchantOperatingCityNotFound $ show city)
  pure (merchant.id, moc.id)
