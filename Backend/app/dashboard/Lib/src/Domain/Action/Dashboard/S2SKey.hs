-- | Manage S2S callers: create a client, generate / rotate / revoke keys, set IPs (SUPER_ADMIN), and let a
-- person list and rotate their own keys. Raw key returned once; only its hash is stored; every mutation is audited.
module Domain.Action.Dashboard.S2SKey where

import Data.List (nub)
import Domain.Action.Dashboard.Person (assertMayManagePerson, mayManageMerchantSubset, policyMerchants)
import qualified Domain.Types.Capability as DC
import qualified Domain.Types.DashboardActionType as DashAuth
import qualified Domain.Types.MerchantAccess as DMA
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Role as DRole
import qualified Domain.Types.S2sApiKey as DS2SK
import qualified Domain.Types.S2sClient as DS2SC
import Kernel.External.Encryption (getDbHash)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.BeamFlow
import qualified Storage.Queries.AccessAudit as QAudit
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.S2sApiKey as QS2SApiKey
import qualified Storage.Queries.S2sClient as QS2SClient
import qualified Tools.Auth.ApiAuth as ApiAuth
import Tools.Auth.Capability (isSuperAdmin)
import Tools.Auth.Dashboard
import qualified Tools.Auth.Verify as Verify
import Tools.Error
import Utils.Common.RateLimit (parseIpEntry)

--------------------------------------------------------------------- types

data CreateS2sClientReq = CreateS2sClientReq
  { personId :: Id DP.Person,
    name :: Text,
    clientType :: DS2SC.S2sClientType,
    allowedIps :: [Text]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype CreateS2sClientRes = CreateS2sClientRes
  { clientId :: Id DS2SC.S2sClient
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype GenerateKeyReq = GenerateKeyReq
  { label :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

-- | The raw key is present ONLY in this response, never stored or shown again.
data GenerateKeyRes = GenerateKeyRes
  { keyId :: Id DS2SK.S2sApiKey,
    apiKey :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data RotateKeyReq = RotateKeyReq
  { label :: Text,
    graceDays :: Maybe Int
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype SetAllowedIpsReq = SetAllowedIpsReq
  { allowedIps :: [Text]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype SetEnabledReq = SetEnabledReq
  { enabled :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data S2sClientAPIEntity = S2sClientAPIEntity
  { clientId :: Id DS2SC.S2sClient,
    personId :: Id DP.Person,
    name :: Text,
    clientType :: DS2SC.S2sClientType,
    allowedIps :: [Text],
    enabled :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype ListClientsRes = ListClientsRes {clients :: [S2sClientAPIEntity]}
  deriving (Generic, ToJSON, FromJSON, ToSchema)

-- | Never carries the key hash; a raw key is shown only once, at generation.
data S2sKeyAPIEntity = S2sKeyAPIEntity
  { keyId :: Id DS2SK.S2sApiKey,
    label :: Text,
    enabled :: Bool,
    expiresAt :: Maybe UTCTime,
    createdAt :: UTCTime
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype ListKeysRes = ListKeysRes {keys :: [S2sKeyAPIEntity]}
  deriving (Generic, ToJSON, FromJSON, ToSchema)

defaultGraceDays :: Int
defaultGraceDays = 7

maxGraceDays :: Int
maxGraceDays = 30

--------------------------------------------------------------------- audit

audit :: BeamFlow m r => TokenInfo -> Text -> Text -> Maybe Text -> m ()
audit tokenInfo action targetId reason = do
  now <- getCurrentTime
  auditId <- generateGUID
  QAudit.create $
    DC.AccessAudit
      { id = auditId,
        actorId = Just tokenInfo.personId,
        action = action,
        targetType = "s2s",
        targetId = Just targetId,
        beforeValue = Nothing,
        afterValue = Nothing,
        reason = reason,
        createdAt = now
      }

--------------------------------------------------------------------- helpers

-- | The backing person must be a MERCHANT_SERVER service account: an S2S key only ever
-- authenticates as a machine account, never a human. Checks dashboardAccessType (kept in sync with
-- the role by updatePersonRole) — the same field the request-time verifier uses — on the person the
-- caller already loaded, so there's no extra person/role read.
guardServiceAccount :: BeamFlow m r => DP.Person -> m ()
guardServiceAccount person =
  unless (person.dashboardAccessType == Just DRole.MERCHANT_SERVER) $
    throwError (InvalidRequest "S2S client person must have the MERCHANT_SERVER role")

-- | EXTERNAL callers must be IP-restricted; INTERNAL (e.g. CI, rotating IPs) may
-- leave the allow-list empty. Every entry is parsed at save time so a malformed
-- CIDR can't silently lock the caller out (it would never match at request time).
guardAllowedIps :: BeamFlow m r => DS2SC.S2sClientType -> [Text] -> m ()
guardAllowedIps clientType ips = do
  when (clientType == DS2SC.EXTERNAL && null ips) $
    throwError (InvalidRequest "EXTERNAL S2S client must have a non-empty allowedIps list")
  forM_ ips $ \e ->
    unless (validIpEntry e) $ throwError (InvalidRequest $ "Invalid IP / CIDR allow-list entry: " <> e)

-- | A valid entry is an IPv4 address, optionally with a /0..32 CIDR suffix. Delegates to the same
-- parser the matcher uses, so an entry that saves is exactly one that can match at request time.
validIpEntry :: Text -> Bool
validIpEntry = isJust . parseIpEntry

mkRawKey :: BeamFlow m r => m Text
mkRawKey = do
  a <- generateGUID
  b <- generateGUID
  pure $ "s2s_" <> a <> b

-- | Load the client's backing person and assert the caller may manage it: SUPER_ADMIN bypass,
-- else the target's merchants must be within the caller's (via assertMayManagePerson). This is
-- what stops merchant A's admin from touching merchant B's service account.
assertMayManageClient :: BeamFlow m r => TokenInfo -> DS2SC.S2sClient -> m DP.Person
assertMayManageClient tokenInfo client = do
  person <- QP.findById client.personId >>= fromMaybeM (PersonDoesNotExist client.personId.getId)
  assertMayManagePerson tokenInfo person
  pure person

-- | Load a client by id and assert the caller may manage it, in one call, so a handler can't read a
-- client and forget the access check.
loadManagedClient :: BeamFlow m r => TokenInfo -> Id DS2SC.S2sClient -> m DS2SC.S2sClient
loadManagedClient tokenInfo clientId = do
  client <- QS2SClient.findById clientId >>= fromMaybeM (InvalidRequest $ "Unknown S2S client: " <> clientId.getId)
  void $ assertMayManageClient tokenInfo client
  pure client

-- | S2S client/key management is SUPER_ADMIN-only. The @DASHBOARD_ADMIN@ route only proves the
-- caller is an admin of some merchant, but minting machine credentials is a platform-wide action.
-- Runs first in every handler, before any read.
guardSuperAdmin :: BeamFlow m r => TokenInfo -> m ()
guardSuperAdmin tokenInfo = unlessM (isSuperAdmin tokenInfo.personId) $ throwError SuperAdminOnly

-- | SUPER_ADMIN for anyone they may manage, else the person themself with access to the given endpoint.
-- Returns the person's S2S client, if any, and whether the caller acts on themself.
authorizeKeyAccess :: (BeamFlow m r, Redis.HedisFlow m r, HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]) => DashAuth.DashboardActionType -> TokenInfo -> Id DP.Person -> m (Maybe DS2SC.S2sClient, Bool)
authorizeKeyAccess ownerEndpoint tokenInfo personId = do
  superAdmin <- isSuperAdmin tokenInfo.personId
  if superAdmin
    then unless (personId == tokenInfo.personId) $ do
      person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
      assertMayManagePerson tokenInfo person
    else do
      unless (personId == tokenInfo.personId) $ throwError AccessDenied
      void $ Verify.verifyAccessLevel (ApiAuth.showUserActionType ownerEndpoint) tokenInfo.personId
  (,not superAdmin) <$> QS2SClient.findByPersonId personId

--------------------------------------------------------------------- handlers

createS2sClient :: (BeamFlow m r) => TokenInfo -> CreateS2sClientReq -> m CreateS2sClientRes
createS2sClient tokenInfo req = do
  guardSuperAdmin tokenInfo
  person <- QP.findById req.personId >>= fromMaybeM (PersonDoesNotExist req.personId.getId)
  assertMayManagePerson tokenInfo person
  guardServiceAccount person
  guardAllowedIps req.clientType req.allowedIps
  existingClient <- QS2SClient.findByPersonId req.personId
  when (isJust existingClient) $
    throwError (InvalidRequest "An S2S client already exists for this service account")
  now <- getCurrentTime
  clientId <- Id <$> generateGUID
  QS2SClient.create
    DS2SC.S2sClient
      { id = clientId,
        personId = req.personId,
        name = req.name,
        clientType = req.clientType,
        allowedIps = req.allowedIps,
        enabled = True,
        createdAt = now,
        updatedAt = now
      }
  audit tokenInfo "S2S_CLIENT_CREATE" clientId.getId (Just req.name)
  pure CreateS2sClientRes {clientId}

generateKey :: (BeamFlow m r, EncFlow m r) => TokenInfo -> Id DS2SC.S2sClient -> GenerateKeyReq -> m GenerateKeyRes
generateKey tokenInfo clientId req = do
  guardSuperAdmin tokenInfo
  void $ loadManagedClient tokenInfo clientId
  (keyId, rawKey) <- issueKey clientId req.label Nothing
  audit tokenInfo "S2S_KEY_GENERATE" keyId.getId (Just req.label)
  pure GenerateKeyRes {keyId, apiKey = rawKey}

-- | Issue a new key, then put a grace expiry on the client's other currently
-- live keys so the caller can move over without downtime before they die.
rotateKey :: (BeamFlow m r, EncFlow m r, Redis.HedisFlow m r, HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]) => TokenInfo -> Id DP.Person -> RotateKeyReq -> m GenerateKeyRes
rotateKey tokenInfo personId req = do
  (mbClient, asOwner) <- authorizeKeyAccess DashAuth.DASHBOARD_S2S_KEY_SELF_ROTATE tokenInfo personId
  client <- maybe (throwError $ InvalidRequest "No S2S client for this person") pure mbClient
  -- A disabled client is switched off by an admin; its own account must not mint itself a way back.
  when (asOwner && not client.enabled) $
    throwError (InvalidRequest "S2S client is disabled")
  let graceDays = fromMaybe defaultGraceDays req.graceDays
  unless (graceDays >= 0 && graceDays <= maxGraceDays) $
    throwError (InvalidRequest $ "graceDays must be between 0 and " <> show maxGraceDays)
  (keyId, rawKey) <- issueKey client.id req.label Nothing
  now <- getCurrentTime
  let expiry = addUTCTime (fromIntegral (graceDays * 86400) :: NominalDiffTime) now
  -- One conditional update puts the grace expiry on the client's other live keys, excluding the one
  -- just issued; the "other keys" condition is enforced by the query, not by call order.
  QS2SApiKey.setGraceExpiryForOtherLiveKeys client.id keyId expiry
  let auditAction = if asOwner then "S2S_KEY_SELF_ROTATE" else "S2S_KEY_ROTATE"
  audit tokenInfo auditAction keyId.getId (Just $ "grace " <> show graceDays <> "d")
  pure GenerateKeyRes {keyId, apiKey = rawKey}

revokeKey :: BeamFlow m r => TokenInfo -> Id DS2SK.S2sApiKey -> m APISuccess
revokeKey tokenInfo keyId = do
  guardSuperAdmin tokenInfo
  s2sKey <- QS2SApiKey.findById keyId >>= fromMaybeM (InvalidRequest $ "Unknown S2S key: " <> keyId.getId)
  void $ loadManagedClient tokenInfo s2sKey.s2sClientId
  QS2SApiKey.setEnabled keyId False
  audit tokenInfo "S2S_KEY_REVOKE" keyId.getId Nothing
  pure Success

setAllowedIps :: BeamFlow m r => TokenInfo -> Id DS2SC.S2sClient -> SetAllowedIpsReq -> m APISuccess
setAllowedIps tokenInfo clientId req = do
  guardSuperAdmin tokenInfo
  client <- loadManagedClient tokenInfo clientId
  guardAllowedIps client.clientType req.allowedIps
  QS2SClient.updateAllowedIps clientId req.allowedIps
  audit tokenInfo "S2S_CLIENT_SET_IPS" clientId.getId (Just $ show req.allowedIps)
  pure Success

setClientEnabled :: BeamFlow m r => TokenInfo -> Id DS2SC.S2sClient -> SetEnabledReq -> m APISuccess
setClientEnabled tokenInfo clientId req = do
  guardSuperAdmin tokenInfo
  void $ loadManagedClient tokenInfo clientId
  QS2SClient.setEnabled clientId req.enabled
  audit tokenInfo "S2S_CLIENT_SET_ENABLED" clientId.getId (Just $ show req.enabled)
  pure Success

-- | Lists every client for a SUPER_ADMIN; otherwise only clients whose backing person the caller
-- may manage (target's merchants within the caller's), matching assertMayManagePerson's scope.
listClients :: BeamFlow m r => TokenInfo -> m ListClientsRes
listClients tokenInfo = do
  guardSuperAdmin tokenInfo
  clients <- QS2SClient.findAll
  superAdmin <- isSuperAdmin tokenInfo.personId
  visible <-
    if superAdmin
      then pure clients
      else do
        let clientPersonIds = map (.personId) clients
        -- One batched access query for the caller + every client's person, and one batched person
        -- query for the home-merchant fallback -- instead of a merchant_access query per client.
        accessRows <- QAccess.findAllMerchantAccessByPersonIds (nub (tokenInfo.personId : clientPersonIds))
        persons <- QP.findAllByIds clientPersonIds
        let accessOf pid = [DMA.merchantId a | a <- accessRows, DMA.personId a == pid]
            homeOf pid = listToMaybe (filter ((== pid) . (.id)) persons) >>= (.merchantId)
            callerMerchants = accessOf tokenInfo.personId
            -- policyMerchants is the exact rule assertMayManagePerson uses (home-merchant fallback
            -- included), applied in batch, so the list and the mutate endpoints can't disagree.
            mayManage c = mayManageMerchantSubset callerMerchants (policyMerchants (accessOf c.personId) (homeOf c.personId))
        pure $ filter mayManage clients
  pure $ ListClientsRes $ map toClientEntity visible

listKeys :: (BeamFlow m r, Redis.HedisFlow m r, HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]) => TokenInfo -> Id DP.Person -> m ListKeysRes
listKeys tokenInfo personId = do
  (mbClient, _) <- authorizeKeyAccess DashAuth.DASHBOARD_S2S_KEY_SELF_LIST tokenInfo personId
  ks <- maybe (pure []) (QS2SApiKey.findAllByClientId . (.id)) mbClient
  pure $ ListKeysRes $ map toKeyEntity ks

toClientEntity :: DS2SC.S2sClient -> S2sClientAPIEntity
toClientEntity c =
  S2sClientAPIEntity
    { clientId = c.id,
      personId = c.personId,
      name = c.name,
      clientType = c.clientType,
      allowedIps = c.allowedIps,
      enabled = c.enabled
    }

toKeyEntity :: DS2SK.S2sApiKey -> S2sKeyAPIEntity
toKeyEntity k =
  S2sKeyAPIEntity
    { keyId = k.id,
      label = k.label,
      enabled = k.enabled,
      expiresAt = k.expiresAt,
      createdAt = k.createdAt
    }

issueKey :: (BeamFlow m r, EncFlow m r) => Id DS2SC.S2sClient -> Text -> Maybe UTCTime -> m (Id DS2SK.S2sApiKey, Text)
issueKey clientId label expiresAt = do
  now <- getCurrentTime
  keyId <- Id <$> generateGUID
  rawKey <- mkRawKey
  keyHash <- getDbHash rawKey
  QS2SApiKey.create
    DS2SK.S2sApiKey
      { id = keyId,
        s2sClientId = clientId,
        keyHash = keyHash,
        label = label,
        enabled = True,
        expiresAt = expiresAt,
        createdAt = now
      }
  pure (keyId, rawKey)
