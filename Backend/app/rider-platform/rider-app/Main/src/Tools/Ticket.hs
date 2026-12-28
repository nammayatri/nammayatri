{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Ticket
  ( createTicket,
    updateSosTicket,
    createSosTicket,
    getRideEndFeedbackChannelId,
    findXyneSpacesCfg,
    lookupXyneSpacesCfg,
    updateTicket,
    updateTicketOnService,
    updateTicketStatus,
    updateTicketCsat,
    addAndUpdateKaptureCustomer,
    kaptureEncryption,
    kapturePullTicket,
    kaptureGetTicket,
    getTicketStatus,
  )
where

import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified Domain.Types.MerchantServiceUsageConfig as DMSUC
import EulerHS.Prelude
import qualified Kernel.External.Ticket.Interface as TI
import qualified Kernel.External.Ticket.Interface.Types as Ticket
import qualified Kernel.External.Ticket.Interface.Types as UpdateTicketReq (UpdateTicketReq (..))
import qualified Kernel.External.Ticket.Types as TicketTypes
import qualified Kernel.External.Ticket.XyneSpaces.Config as XyneSpaces
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))

-- | Regular-issue create-ticket entry point. Calls the primary provider
-- (blocking) and, when the merchant is configured with one secondary
-- provider (at most one is supported), also creates a ticket there
-- best-effort. Returns the primary provider's response paired with the
-- secondary's response, if that call succeeded, so the caller (shared
-- 'createIssueReport') can persist it for future update-ticket calls.
-- Secondary failures are logged and never propagate.
createTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Ticket.CreateTicketReq -> m (Ticket.CreateTicketResp, Maybe Ticket.CreateTicketResp)
createTicket merchantId mocId req = do
  merchantConfig <- fetchUsageConfig mocId
  let primary = merchantConfig.issueTicketService
      secondaries = filter (/= primary) . fromMaybe [] $ merchantConfig.additionalIssueTicketServices
  -- Primary failure must not swallow the secondary fan-out. If the primary
  -- provider is broken (e.g. Kapture returning 404) but the merchant has
  -- XyneSpaces configured as secondary, we still want the ticket to land on
  -- Xyne and be persisted as the effective 'issueReport.ticketId' so the
  -- chat-forwarding path can then update the SAME Xyne thread instead of
  -- opening a new one on every message.
  primaryResult <- withTryCatch "createTicket:primary" (callCreateTicket merchantId mocId primary req)
  secondaryResult <- fanOutCreates merchantId mocId secondaries req
  case primaryResult of
    Right primaryResp -> pure (primaryResp, snd <$> secondaryResult)
    Left primaryErr -> case secondaryResult of
      Just (promotedSvc, promotedResp) -> do
        logError $ "createTicket:primary " <> show primary <> " failed, promoting secondary " <> show promotedSvc <> " as effective ticket. err=" <> show primaryErr
        pure (promotedResp, Nothing)
      Nothing -> do
        logError $ "createTicket:primary failed and no secondary configured/succeeded. err=" <> show primaryErr
        -- Re-throw as an InternalError so the shared 'withTryCatch' at the
        -- call site sees it as a normal failure; SomeException isn't a
        -- Kernel error type accepted by 'throwError'.
        throwError $ InternalError $ "createTicket failed: " <> show primaryErr

createSosTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Ticket.CreateTicketReq -> m Ticket.CreateTicketResp
createSosTicket merchantId mocId sosId req = do
  fork "createSosTicket:xyne" $ mirrorSosTicketToXyne merchantId mocId sosId req
  resolveAndCallTicketService (\cfg -> fromMaybe cfg.issueTicketService cfg.sosTicketService) TI.createTicket merchantId mocId req

-- | Regular-issue update-ticket entry point. Updates the primary provider's
-- ticket (using 'req.ticketId') and, when present, also updates the
-- secondary provider's mirrored ticket best-effort. The caller (shared
-- 'updateTicketStatus') is expected to pass through the 'additionalTicketIds'
-- persisted at create time on 'IssueReport'; pass 'Nothing' to hit the
-- primary only (e.g. the chat-forwarding path targets Xyne directly via
-- 'updateTicketOnService' instead).
updateTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe Text -> Ticket.UpdateTicketReq -> m Ticket.UpdateTicketResp
updateTicket merchantId mocId additionalTicketId req = do
  merchantConfig <- fetchUsageConfig mocId
  let primary = merchantConfig.issueTicketService
      secondaries = filter (/= primary) . fromMaybe [] $ merchantConfig.additionalIssueTicketServices
  primaryResp <- callUpdateTicket merchantId mocId primary req
  fanOutUpdates merchantId mocId secondaries additionalTicketId req
  pure primaryResp

updateSosTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Ticket.UpdateTicketReq -> m Ticket.UpdateTicketResp
updateSosTicket merchantId mocId sosId req = do
  fork "updateSosTicket:xyne" $ mirrorSosTicketUpdateToXyne merchantId mocId sosId req
  resolveAndCallTicketService (\cfg -> fromMaybe cfg.issueTicketService cfg.sosTicketService) TI.updateTicket merchantId mocId req

mirrorSosTicketToXyne :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Ticket.CreateTicketReq -> m ()
mirrorSosTicketToXyne merchantId mocId sosId req = do
  result <- withTryCatch "createSosTicket:xyne" $ do
    mbTarget <- resolveXyneSosTarget merchantId mocId
    forM mbTarget $ \(xyneConfig, sosChannelId) -> do
      logXyneHealth "createSosTicket:xyne" sosId xyneConfig
      TI.createTicket
        xyneConfig
        (req :: Ticket.CreateTicketReq)
          { Ticket.issueId = Just sosId,
            Ticket.xyneChannelId = Just sosChannelId,
            Ticket.xyneExternalId = Just (sosId <> "|sos-create")
          }
  case result of
    Right (Just resp) -> logInfo $ "createSosTicket:xyne success sosId=" <> sosId <> " ticketId=" <> resp.ticketId
    Right Nothing -> pure ()
    Left err -> logError $ "createSosTicket:xyne failed sosId=" <> sosId <> " mocId=" <> mocId.getId <> " err=" <> show err

mirrorSosTicketUpdateToXyne :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Ticket.UpdateTicketReq -> m ()
mirrorSosTicketUpdateToXyne merchantId mocId sosId req = do
  result <- withTryCatch "updateSosTicket:xyne" $ do
    mbTarget <- resolveXyneSosTarget merchantId mocId
    forM mbTarget $ \(xyneConfig, sosChannelId) -> do
      logXyneHealth "updateSosTicket:xyne" sosId xyneConfig
      let details = req.issueDetails
          xyneDetails =
            Ticket.UpdateIssueDetails
              { issueDescription = details >>= (.issueDescription),
                issueId = Just sosId,
                mediaFiles = details >>= (.mediaFiles),
                subCategory = details >>= (.subCategory),
                vehicleCategory = details >>= (.vehicleCategory),
                category = (details >>= (.category)) <|> Just "Code Red"
              }
      TI.updateTicket
        xyneConfig
        (req :: Ticket.UpdateTicketReq)
          { Ticket.issueDetails = Just xyneDetails,
            Ticket.xyneChannelId = Just sosChannelId
          }
  case result of
    Right (Just _) -> logInfo $ "updateSosTicket:xyne success sosId=" <> sosId
    Right Nothing -> pure ()
    Left err -> logError $ "updateSosTicket:xyne failed sosId=" <> sosId <> " mocId=" <> mocId.getId <> " err=" <> show err

logXyneHealth :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Text -> Text -> Ticket.IssueTicketServiceConfig -> m ()
logXyneHealth logTag sosId xyneConfig = do
  health <- withTryCatch "xyneHealthCheck" (TI.isTicketServiceHealthy xyneConfig)
  case health of
    Right True -> pure ()
    Right False -> logWarning $ logTag <> " Xyne health check not OK sosId=" <> sosId <> "; sending anyway"
    Left err -> logWarning $ logTag <> " Xyne health check failed sosId=" <> sosId <> " err=" <> show err <> "; sending anyway"

resolveXyneSosTarget ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m (Maybe (Ticket.IssueTicketServiceConfig, Text))
resolveXyneSosTarget merchantId mocId = do
  merchantConfig <- fetchUsageConfig mocId
  let sosProvider = fromMaybe merchantConfig.issueTicketService merchantConfig.sosTicketService
      secondaries = fromMaybe [] merchantConfig.additionalIssueTicketServices
  if sosProvider == TicketTypes.XyneSpaces || TicketTypes.XyneSpaces `notElem` secondaries
    then pure Nothing
    else do
      mbXyneServiceConfig <-
        getOneConfig
          (MerchantServiceConfigDimensions {merchantOperatingCityId = mocId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.IssueTicketService TicketTypes.XyneSpaces)})
          Nothing
      pure $ case mbXyneServiceConfig <&> (.serviceConfig) of
        Just (DMSC.IssueTicketServiceConfig xyneConfig@(Ticket.XyneSpacesConfig cfg)) -> cfg.sosChannelId <&> (xyneConfig,)
        _ -> Nothing

-- | The Xyne channel the city keeps for ride-end feedback tickets, if it has
-- one. 'Nothing' (no Xyne config, no such channel, or a failed lookup) leaves
-- the ticket in the city's usual channel, so this never fails the caller.
getRideEndFeedbackChannelId :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> m (Maybe Text)
getRideEndFeedbackChannelId merchantId mocId = (>>= (.rideEndFeedbackChannelId)) <$> findXyneSpacesCfg merchantId mocId

-- | The city's Xyne config, for optional ticket routing. A failed lookup is
-- logged and read as no config, so it never fails the ticket.
findXyneSpacesCfg :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> m (Maybe XyneSpaces.XyneSpacesCfg)
findXyneSpacesCfg merchantId mocId = do
  withTryCatch "findXyneSpacesCfg" (lookupXyneSpacesCfg merchantId mocId) >>= \case
    Right mbCfg -> pure mbCfg
    Left err -> do
      logError $ "findXyneSpacesCfg failed mocId=" <> mocId.getId <> " err=" <> show err
      pure Nothing

-- | The city's Xyne config, if it has one. A failed lookup fails the caller.
lookupXyneSpacesCfg :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> m (Maybe XyneSpaces.XyneSpacesCfg)
lookupXyneSpacesCfg merchantId mocId = do
  mbXyneServiceConfig <-
    getOneConfig
      (MerchantServiceConfigDimensions {merchantOperatingCityId = mocId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.IssueTicketService TicketTypes.XyneSpaces)})
      Nothing
  pure $ case mbXyneServiceConfig <&> (.serviceConfig) of
    Just (DMSC.IssueTicketServiceConfig (Ticket.XyneSpacesConfig cfg)) -> Just cfg
    _ -> Nothing

-- | Update a ticket on a specific configured provider, bypassing the
-- primary/secondary dispatch. Used by the shared chat-forwarding path to
-- target XyneSpaces even when it runs as a secondary alongside a primary
-- Zendesk (which does not want duplicate comments).
updateTicketOnService :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> TicketTypes.IssueTicketService -> Ticket.UpdateTicketReq -> m Ticket.UpdateTicketResp
updateTicketOnService = callUpdateTicket

-- | Status-only update. Targets XyneSpaces directly since it is the only
-- provider with a dedicated status endpoint; a merchant whose XyneSpaces
-- runs as a secondary (e.g. primary=Zendesk) still gets the status sync.
updateTicketStatus :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Ticket.UpdateTicketStatusReq -> m ()
updateTicketStatus merchantId mocId = callServiceSpecific TI.updateTicketStatus merchantId mocId TicketTypes.XyneSpaces

-- | CSAT-only update. Targets XyneSpaces directly since it is the only
-- provider with a dedicated CSAT endpoint; a merchant whose XyneSpaces runs
-- as a secondary (e.g. primary=Zendesk) still gets the CSAT sync.
updateTicketCsat :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Ticket.UpdateTicketCsatReq -> m ()
updateTicketCsat merchantId mocId = callServiceSpecific TI.updateTicketCsat merchantId mocId TicketTypes.XyneSpaces

addAndUpdateKaptureCustomer :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Ticket.KaptureCustomerReq -> m Ticket.KaptureCustomerResp
addAndUpdateKaptureCustomer = resolveAndCallTicketService (.issueTicketService) TI.addAndUpdateKaptureCustomer

kaptureEncryption :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Ticket.KaptureEncryptionReq -> m Ticket.KaptureEncryptionResp
kaptureEncryption = resolveAndCallTicketService (.issueTicketService) TI.kaptureEncryption

kapturePullTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Ticket.KapturePullTicketReq -> m Ticket.KapturePullTicketResp
kapturePullTicket = resolveAndCallTicketService (.issueTicketService) TI.kapturePullTicket

kaptureGetTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Ticket.GetTicketReq -> m [Ticket.GetTicketResp]
kaptureGetTicket = resolveAndCallTicketService (.issueTicketService) TI.kaptureGetTicket

getTicketStatus :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Ticket.SearchTicketByIdReq -> m [Ticket.GetTicketStatusResp]
getTicketStatus = resolveAndCallTicketService (.issueTicketService) TI.getTicketStatus

-- | Creates a ticket on the (at most one) configured secondary provider.
-- Logs an error and uses only the first if the merchant is misconfigured
-- with more than one — only a single secondary ticketId can be persisted.
fanOutCreates ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  [TicketTypes.IssueTicketService] ->
  Ticket.CreateTicketReq ->
  m (Maybe (TicketTypes.IssueTicketService, Ticket.CreateTicketResp))
fanOutCreates _ _ [] _ = pure Nothing
fanOutCreates merchantId mocId (svc : rest) req = do
  unless (null rest) $
    logError $ "fanOutCreates: merchant configured with multiple secondary providers " <> show (svc : rest) <> "; only one is supported, using " <> show svc
  result <- withTryCatch "createTicket:secondary" (callCreateTicket merchantId mocId svc req)
  case result of
    Right resp -> do
      logInfo $ "createTicket:secondary success service=" <> show svc <> " ticketId=" <> resp.ticketId
      pure $ Just (svc, resp)
    Left err -> do
      logError $ "createTicket:secondary failed service=" <> show svc <> " mocId=" <> mocId.getId <> " err=" <> show err
      pure Nothing

-- | Updates the secondary provider's mirrored ticket, if one is configured
-- and its ticketId was persisted. Re-derives the secondary's service from
-- merchant config (same way 'createTicket' does) since only the plain
-- ticketId is stored on 'IssueReport'. Failures are swallowed.
fanOutUpdates ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  [TicketTypes.IssueTicketService] ->
  Maybe Text ->
  Ticket.UpdateTicketReq ->
  m ()
fanOutUpdates merchantId mocId secondaries mbAdditionalTicketId req =
  case (secondaries, mbAdditionalTicketId) of
    (svc : rest, Just additionalTicketId) -> do
      unless (null rest) $
        logError $ "fanOutUpdates: merchant configured with multiple secondary providers " <> show (svc : rest) <> "; only one is supported, using " <> show svc
      -- Retarget the update request at the secondary's own ticketId; the
      -- comment, status, media, etc. stay the same across providers.
      let secondaryReq = req {UpdateTicketReq.ticketId = additionalTicketId}
      result <- withTryCatch "updateTicket:secondary" (callUpdateTicket merchantId mocId svc secondaryReq)
      case result of
        Right _ -> logInfo $ "updateTicket:secondary success service=" <> show svc <> " ticketId=" <> additionalTicketId
        Left err -> logError $ "updateTicket:secondary failed service=" <> show svc <> " ticketId=" <> additionalTicketId <> " err=" <> show err
    _ -> pure ()

callCreateTicket ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  TicketTypes.IssueTicketService ->
  Ticket.CreateTicketReq ->
  m Ticket.CreateTicketResp
callCreateTicket = callServiceSpecific TI.createTicket

callUpdateTicket ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  TicketTypes.IssueTicketService ->
  Ticket.UpdateTicketReq ->
  m Ticket.UpdateTicketResp
callUpdateTicket = callServiceSpecific TI.updateTicket

-- | Looks up a specific provider's config in 'MerchantServiceConfig' (by
-- 'IssueTicketService' enum) and invokes the provider implementation. Used
-- for both primary and secondary calls in the fan-out — the choice of which
-- service to hit is made by the caller, not by 'MerchantServiceUsageConfig'.
callServiceSpecific ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  (Ticket.IssueTicketServiceConfig -> req -> m resp) ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  TicketTypes.IssueTicketService ->
  req ->
  m resp
callServiceSpecific func merchantId merchantOperatingCityId service req = do
  merchantIssueTicketServiceConfig <-
    getOneConfig
      (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.IssueTicketService service)})
      Nothing
      >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantId.getId)
  case merchantIssueTicketServiceConfig.serviceConfig of
    DMSC.IssueTicketServiceConfig msc -> func msc req
    _ -> throwError $ InternalError "Unknown Service Config"

fetchUsageConfig ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  m DMSUC.MerchantServiceUsageConfig
fetchUsageConfig merchantOperatingCityId =
  getConfig
    (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId})
    Nothing
    >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)

resolveAndCallTicketService ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  (DMSUC.MerchantServiceUsageConfig -> TicketTypes.IssueTicketService) ->
  (Ticket.IssueTicketServiceConfig -> req -> m resp) ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  req ->
  m resp
resolveAndCallTicketService selectService func merchantId merchantOperatingCityId req = do
  merchantConfig <- fetchUsageConfig merchantOperatingCityId
  let service = selectService merchantConfig
  logDebug $ "resolveAndCallTicketService: service=" <> show service <> " mocId=" <> merchantOperatingCityId.getId
  callServiceSpecific func merchantId merchantOperatingCityId service req
