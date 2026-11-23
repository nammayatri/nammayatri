module ExternalBPP.CallAPI.Cancel where

import qualified Beckn.ACL.FRFS.Cancel as ACL
import qualified Beckn.ACL.FRFS.Utils as Utils
import qualified BecknV2.FRFS.Enums as Spec
import qualified Domain.Action.Beckn.FRFS.OnCancel.Core as OnCancelCore
import qualified Domain.Types.Beckn.FRFS.OnCancel as Fields
import Domain.Types.BecknConfig
import qualified Domain.Types.FRFSConfig as Fields
import qualified Domain.Types.FRFSTicketBooking as DBooking
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBooking
import qualified Domain.Types.FRFSVehicleServiceTier as Fields
import Domain.Types.IntegratedBPPConfig
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import qualified ExternalBPP.Flow as Flow
import Kernel.External.MasterCloudForward (HasMasterCloudForwarder)
import Kernel.External.Types (Language, SchedulerFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto.Config
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified SharedLogic.CallFRFSBPP as CallFRFSBPP
import qualified SharedLogic.FRFSLiveTrip as FRFSLiveTrip
import qualified SharedLogic.FRFSReschedule as FRFSReschedule
import SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import SharedLogic.SharedCab (Refund, cancelRefund, isSharedCabBooking)
import Storage.CachedQueries.FRFSVehicleServiceTier as QFRFSVehicleServiceTier
import Storage.ConfigPilot.Config.FRFSConfig (FRFSConfigDimensions (..))
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import qualified UrlShortner.Common as UrlShortner

data CancellationInitiator = UserInitiated | Technical | OperatorInitiated Fields.OperatorCancellation
  deriving (Eq, Show)

ensureCancellationAllowed ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  CancellationInitiator ->
  MerchantOperatingCity ->
  DBooking.FRFSTicketBooking ->
  m (IntegratedBPPConfig, Fields.FRFSConfig)
ensureCancellationAllowed initiator merchantOperatingCity booking = do
  integratedBPPConfig <- SIBC.findIntegratedBPPConfigFromEntity booking
  frfsConfig <-
    getConfig (FRFSConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId}) Nothing
      >>= fromMaybeM (InternalError $ "FRFS config not found for merchant operating city Id " <> merchantOperatingCity.id.getId)
  let (userCancellationAllowed, technicalCancellationAllowed) = SIBC.frfsCancellationFlags integratedBPPConfig
      providerCancellationAllowed = case initiator of
        UserInitiated -> userCancellationAllowed
        Technical -> technicalCancellationAllowed
        OperatorInitiated _ -> technicalCancellationAllowed
  unless (frfsConfig.isCancellationAllowed && providerCancellationAllowed) $ throwError CancellationNotSupported
  case (initiator, integratedBPPConfig.providerConfig) of
    (OperatorInitiated _, ONDC _) -> throwError CancellationNotSupported
    _ -> pure ()
  let mbServiceTierType = FRFSUtils.getServiceTierTypeFromRouteStationsJson booking.routeStationsJson
  whenJust mbServiceTierType $ \serviceTierType -> do
    mbVst <- QFRFSVehicleServiceTier.findByServiceTierAndMerchantOperatingCityIdAndIntegratedBPPConfigId serviceTierType merchantOperatingCity.id integratedBPPConfig.id
    unless (fromMaybe True (mbVst >>= (.isCancellable))) $ throwError CancellationNotSupported
  pure (integratedBPPConfig, frfsConfig)

-- Caller should handle sideEffectData and call cancelJourney based on the cancellationType
cancel ::
  ( CacheFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    EsqDBFlow m r,
    Finance.HasActorInfo m r,
    EncFlow m r,
    SchedulerFlow r,
    EsqDBReplicaFlow m r,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r,
    Metrics.HasBAPMetrics m r,
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasField "ltsHedisEnv" r Redis.HedisEnv,
    HasField "isMetroTestTransaction" r Bool,
    HasField "blackListedJobs" r [Text],
    HasMasterCloudForwarder r
  ) =>
  Merchant ->
  MerchantOperatingCity ->
  BecknConfig ->
  Spec.CancellationType ->
  CancellationInitiator ->
  -- | Enforce the per-rider cancellation cap. False for journey-driven cancellations.
  Bool ->
  Maybe FRFSLiveTrip.LiveTripDecision ->
  -- | A shared-cab cancel's refund, as its policy guard decided it; ignored for any other tier.
  Maybe Refund ->
  DBooking.FRFSTicketBooking ->
  m (Maybe (Maybe Text, Maybe Text, Maybe Language, FRFSUtils.FRFSFareParameters, DBooking.FRFSTicketBooking))
cancel merchant merchantOperatingCity bapConfig cancellationType initiator enforceCap mbLiveDecision mbDecision inputBooking =
  FRFSReschedule.withRescheduleLock inputBooking.id $ do
    booking <- QFRFSTicketBooking.findById inputBooking.id >>= fromMaybeM (InvalidRequest "Booking not found for cancellation")
    when (booking.status == DFRFSTicketBooking.RESCHEDULED) $
      throwError $ InvalidRequest "Booking was rescheduled; cancel the current booking instead"
    (integratedBPPConfig, frfsConfig) <- ensureCancellationAllowed initiator merchantOperatingCity booking
    whenJust mbLiveDecision $ \decision ->
      unless decision.canCancel $
        throwError $ InvalidRequest (fromMaybe "Cancellation is not available for this trip" decision.cancelDenyReason)
    case initiator of
      OperatorInitiated _ ->
        unless (booking.status == DFRFSTicketBooking.CONFIRMED) $ throwError (InvalidRequest $ "Operator cancellation during incorrect status: " <> show booking.status)
      _ -> pure ()
    when (cancellationType == Spec.SOFT_CANCEL) $
      unless (booking.status == DFRFSTicketBooking.CONFIRMED) $ throwError (InvalidRequest $ "Cancellation during incorrect status: " <> show booking.status)
    -- Must stay last of the gates, and enforceCap must stay False on the journey path or route edits
    -- abort mid-teardown. Design notes: scripts/testing/cancel/DESIGN.md
    when (enforceCap && initiator == UserInitiated) $
      FRFSUtils.checkCancellationQuota booking
    case integratedBPPConfig.providerConfig of
      ONDC _ -> do
        -- a shared-cab booking must never take this branch: the fork leaves the row CONFIRMED until the ASYNC on_cancel, so the
        -- no-double-refund guard cannot hold against a racing finding-timeout tick, and this branch never reads the policy's
        -- refund decision. Shared-cab providers are direct-integrated, so this is a config error: refuse loudly.
        when (isSharedCabBooking booking) $ do
          logError $ "shared-cab booking " <> booking.id.getId <> " reached the ONDC cancel dispatcher (integratedBPPConfig=" <> integratedBPPConfig.id.getId <> "): booking would sit CONFIRMED until on_cancel and the refund policy decision would be ignored; refusing"
          throwError CancellationNotSupported
        fork "FRFS ONDC Cancel Req" $ do
          providerUrl <- booking.bppSubscriberUrl & parseBaseUrl & fromMaybeM (InvalidRequest "Invalid provider url")
          ttl <- bapConfig.cancelTTLSec & fromMaybeM (InternalError "Invalid ttl")
          messageId <- generateGUID
          when (cancellationType == Spec.CONFIRM_CANCEL) $ Redis.setExp (FRFSUtils.makecancelledTtlKey booking.id) messageId ttl
          let requestCity = SIBC.resolveOndcCity integratedBPPConfig merchantOperatingCity.city
          bknCancelReq <- ACL.buildCancelReq messageId booking bapConfig Utils.BppData {bppId = booking.bppSubscriberId, bppUri = booking.bppSubscriberUrl} frfsConfig.cancellationReasonId cancellationType requestCity
          logDebug $ "FRFS CancelReq " <> encodeToText bknCancelReq
          void $ CallFRFSBPP.cancel providerUrl bknCancelReq merchant.id
        return Nothing
      _ -> do
        -- a shared-cab cancel runs on the policy's decision, and never without one (no fall-through to the tier table)
        mbSharedCabRefund <- either (const $ throwError $ InternalError "Shared-cab cancel did not pass the refund policy") pure $ cancelRefund (isSharedCabBooking booking) (initiator == UserInitiated) mbDecision
        flowOnCancelReq <- Flow.cancel merchant merchantOperatingCity integratedBPPConfig bapConfig cancellationType mbLiveDecision booking mbSharedCabRefund
        let onCancelReq = case initiator of
              OperatorInitiated operatorCancellation -> flowOnCancelReq {Fields.operatorCancellation = Just operatorCancellation}
              _ -> flowOnCancelReq
        mbSideEffectData <- OnCancelCore.onCancelCore merchant booking onCancelReq
        let updatedBooking = booking {DBooking.bppOrderId = Just onCancelReq.bppOrderId}
        return $ fmap (\(a, b, c, d) -> (a, b, c, d, updatedBooking)) mbSideEffectData
