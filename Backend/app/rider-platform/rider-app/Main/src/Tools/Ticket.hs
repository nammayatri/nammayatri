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
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Safety.Domain.Types.Sos as DSos
import qualified Safety.Storage.CachedQueries.Sos as CQSos
import qualified Safety.Storage.Queries.Sos as QSos
import Storage.Beam.Sos ()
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

-- | SOS create-ticket entry point. Calls the primary provider (blocking) and,
-- in the background, the city's secondary SOS provider when it has one. A
-- secondary failure is logged and never reaches the caller.
createSosTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Ticket.CreateTicketReq -> m Ticket.CreateTicketResp
createSosTicket merchantId mocId sosId req = do
  fork "createSosTicket:secondary" $ createSecondarySosTicket merchantId mocId sosId req
  resolveAndCallTicketService primarySosService (createSosTicketOn sosId) merchantId mocId req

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
  fork "updateSosTicket:secondary" $ updateSecondarySosTicket merchantId mocId sosId req
  resolveAndCallTicketService primarySosService (updateSosTicketOn sosId) merchantId mocId req

primarySosService :: DMSUC.MerchantServiceUsageConfig -> TicketTypes.IssueTicketService
primarySosService usageConfig = fromMaybe usageConfig.issueTicketService usageConfig.sosTicketService

-- | The provider that also gets the city's SOS tickets. Until a city has its own
-- setting ('additionalSosTicketServices' is 'Nothing'), XyneSpaces gets them when
-- it is listed for issue tickets. An empty list means no secondary.
secondarySosService :: DMSUC.MerchantServiceUsageConfig -> Maybe TicketTypes.IssueTicketService
secondarySosService usageConfig =
  find (/= primarySosService usageConfig) $
    fromMaybe
      (filter (== TicketTypes.XyneSpaces) $ fromMaybe [] usageConfig.additionalIssueTicketServices)
      usageConfig.additionalSosTicketServices

createSecondarySosTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Ticket.CreateTicketReq -> m ()
createSecondarySosTicket merchantId mocId sosId req = do
  result <- withTryCatch "createSosTicket:secondary" $ do
    mbTarget <- resolveSecondarySosTarget merchantId mocId
    fmap join . forM mbTarget $ \(service, config) ->
      createOnce service $ do
        logXyneHealth "createSosTicket:secondary" sosId config
        resp <- createSosTicketOn sosId config req
        CQSos.withSosWriteLock (Id sosId) $ QSos.updateAdditionalTicketId (Just resp.ticketId) (Id sosId)
        pure (service, resp.ticketId)
  case result of
    Right (Just (service, ticketId)) -> logInfo $ "createSosTicket:secondary success service=" <> show service <> " sosId=" <> sosId <> " ticketId=" <> ticketId
    Right Nothing -> pure ()
    Left err -> logError $ "createSosTicket:secondary failed sosId=" <> sosId <> " mocId=" <> mocId.getId <> " err=" <> show err
  where
    -- Callers create the ticket again when the primary failed. Xyne recognises the
    -- SOS by its external id; the others would open a second ticket.
    createOnce TicketTypes.XyneSpaces create = Just <$> create
    createOnce _ create = do
      isFirst <- Redis.tryLockRedis secondarySosTicketKey secondarySosTicketKeyExpiry
      if isFirst
        then createUnlessSaved create `catchAny` \err -> Redis.unlockRedis secondarySosTicketKey >> throwM err
        else pure Nothing
    -- The key expires, the saved ticket id doesn't.
    createUnlessSaved create = do
      mbSos <- QSos.findById (Id sosId)
      if isJust (mbSos >>= DSos.additionalTicketId) then pure Nothing else Just <$> create
    secondarySosTicketKey = "Sos:SecondaryTicket:SosId-" <> sosId
    secondarySosTicketKeyExpiry = 24 * 60 * 60

updateSecondarySosTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Ticket.UpdateTicketReq -> m ()
updateSecondarySosTicket merchantId mocId sosId req = do
  result <- withTryCatch "updateSosTicket:secondary" $ do
    mbTarget <- resolveSecondarySosTarget merchantId mocId
    whenJust mbTarget $ \(service, config) -> do
      logXyneHealth "updateSosTicket:secondary" sosId config
      mbTicketId <- (>>= DSos.additionalTicketId) <$> QSos.findById (Id sosId)
      -- Xyne finds the ticket by the SOS id, so it can be updated without a ticket id.
      case mbTicketId <|> bool Nothing (Just req.ticketId) (service == TicketTypes.XyneSpaces) of
        Nothing -> logWarning $ "updateSosTicket:secondary skipped, no ticket saved service=" <> show service <> " sosId=" <> sosId
        Just ticketId -> do
          -- The requester id belongs to the primary provider.
          void $ updateSosTicketOn sosId config req {UpdateTicketReq.ticketId = ticketId, UpdateTicketReq.requesterId = Nothing}
          logInfo $ "updateSosTicket:secondary success service=" <> show service <> " sosId=" <> sosId
  whenLeft result $ \err -> logError $ "updateSosTicket:secondary failed sosId=" <> sosId <> " mocId=" <> mocId.getId <> " err=" <> show err

-- | XyneSpaces threads messages by our own id, which the shared SOS request does
-- not carry, and keeps SOS tickets in a channel of their own when it has one.
createSosTicketOn :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Text -> Ticket.IssueTicketServiceConfig -> Ticket.CreateTicketReq -> m Ticket.CreateTicketResp
createSosTicketOn sosId config req =
  TI.createTicket config $ case config of
    Ticket.XyneSpacesConfig cfg ->
      (req :: Ticket.CreateTicketReq)
        { Ticket.issueId = Just sosId,
          Ticket.xyneChannelId = cfg.sosChannelId,
          Ticket.xyneExternalId = Just (sosId <> "|sos-create")
        }
    _ -> req

updateSosTicketOn :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Text -> Ticket.IssueTicketServiceConfig -> Ticket.UpdateTicketReq -> m Ticket.UpdateTicketResp
updateSosTicketOn sosId config req =
  TI.updateTicket config $ case config of
    Ticket.XyneSpacesConfig cfg ->
      (req :: Ticket.UpdateTicketReq)
        { Ticket.issueDetails = Just xyneDetails,
          Ticket.xyneChannelId = cfg.sosChannelId
        }
    _ -> req
  where
    details = req.issueDetails
    xyneDetails =
      Ticket.UpdateIssueDetails
        { issueDescription = details >>= (.issueDescription),
          issueId = Just sosId,
          mediaFiles = details >>= (.mediaFiles),
          subCategory = details >>= (.subCategory),
          vehicleCategory = details >>= (.vehicleCategory),
          category = (details >>= (.category)) <|> Just "Code Red"
        }

-- | Only a warning: the ticket is sent either way.
logXyneHealth :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Text -> Text -> Ticket.IssueTicketServiceConfig -> m ()
logXyneHealth logTag sosId config = case config of
  Ticket.XyneSpacesConfig _ ->
    withTryCatch "xyneHealthCheck" (TI.isTicketServiceHealthy config) >>= \case
      Right True -> pure ()
      Right False -> logWarning $ logTag <> " Xyne health check not OK sosId=" <> sosId <> "; sending anyway"
      Left err -> logWarning $ logTag <> " Xyne health check failed sosId=" <> sosId <> " err=" <> show err <> "; sending anyway"
  _ -> pure ()

-- | The secondary SOS provider and its config. XyneSpaces only counts once it has
-- an SOS channel, so SOS tickets never land in its regular channel as a copy.
resolveSecondarySosTarget ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m (Maybe (TicketTypes.IssueTicketService, Ticket.IssueTicketServiceConfig))
resolveSecondarySosTarget merchantId mocId = do
  mbService <- secondarySosService <$> fetchUsageConfig mocId
  fmap join . forM mbService $ \service -> do
    mbServiceConfig <-
      getOneConfig
        (MerchantServiceConfigDimensions {merchantOperatingCityId = mocId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.IssueTicketService service)})
        Nothing
    case mbServiceConfig <&> (.serviceConfig) of
      Just (DMSC.IssueTicketServiceConfig (Ticket.XyneSpacesConfig cfg))
        | isNothing cfg.sosChannelId -> pure Nothing
      Just (DMSC.IssueTicketServiceConfig config) -> pure $ Just (service, config)
      _ -> do
        logError $ "No config for the secondary SOS ticket service=" <> show service <> " mocId=" <> mocId.getId
        pure Nothing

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
