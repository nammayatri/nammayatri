-- | Admin surface (DASHBOARD_ADMIN) to manage S2S callers: create a client, generate / rotate /
-- revoke keys, set IPs. Raw key returned once; only its hash is stored; every mutation is audited.
module Domain.Action.Dashboard.S2SKey where

import qualified Data.Text as T
import Domain.Action.Dashboard.Person (assertMayManagePerson)
import qualified Domain.Types.Capability as DC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Role as DRole
import qualified Domain.Types.S2sApiKey as DS2SK
import qualified Domain.Types.S2sClient as DS2SC
import Kernel.External.Encryption (EncFlow, getDbHash)
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.BeamFlow
import qualified Storage.Queries.AccessAudit as QAudit
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Role as QRole
import qualified Storage.Queries.S2sApiKey as QS2SApiKey
import qualified Storage.Queries.S2sClient as QS2SClient
import Tools.Auth.Capability (isSuperAdmin)
import Tools.Auth.Dashboard
import Tools.Error
import Utils.Common.RateLimit (parseIPv4)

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

-- | The backing person must exist and carry the MERCHANT_SERVER access type: an
-- S2S key only ever authenticates as a machine service account, never a human.
guardServiceAccount :: BeamFlow m r => Id DP.Person -> m ()
guardServiceAccount personId = do
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  role <- QRole.findById person.roleId >>= fromMaybeM (RoleDoesNotExist person.roleId.getId)
  unless (role.dashboardAccessType == DRole.MERCHANT_SERVER) $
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

-- | A valid entry is an IPv4 address, optionally with a /0..32 CIDR suffix.
validIpEntry :: Text -> Bool
validIpEntry entry =
  let (base, rest) = T.breakOn "/" entry
   in isJust (parseIPv4 base)
        && (T.null rest || maybe False (\p -> p >= 0 && p <= 32) (readMaybe (T.unpack (T.drop 1 rest)) :: Maybe Int))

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

--------------------------------------------------------------------- handlers

createS2sClient :: (BeamFlow m r) => TokenInfo -> CreateS2sClientReq -> m CreateS2sClientRes
createS2sClient tokenInfo req = do
  person <- QP.findById req.personId >>= fromMaybeM (PersonDoesNotExist req.personId.getId)
  assertMayManagePerson tokenInfo person
  guardServiceAccount req.personId
  guardAllowedIps req.clientType req.allowedIps
  whenJustM (QS2SClient.findByPersonId req.personId) $ \_ ->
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
  client <- QS2SClient.findById clientId >>= fromMaybeM (InvalidRequest $ "Unknown S2S client: " <> clientId.getId)
  void $ assertMayManageClient tokenInfo client
  (keyId, rawKey) <- issueKey clientId req.label Nothing
  audit tokenInfo "S2S_KEY_GENERATE" keyId.getId (Just req.label)
  pure GenerateKeyRes {keyId, apiKey = rawKey}

-- | Issue a new key, then put a grace expiry on the client's other currently
-- live keys so the caller can move over without downtime before they die.
rotateKey :: (BeamFlow m r, EncFlow m r) => TokenInfo -> Id DS2SC.S2sClient -> RotateKeyReq -> m GenerateKeyRes
rotateKey tokenInfo clientId req = do
  client <- QS2SClient.findById clientId >>= fromMaybeM (InvalidRequest $ "Unknown S2S client: " <> clientId.getId)
  void $ assertMayManageClient tokenInfo client
  let graceDays = fromMaybe defaultGraceDays req.graceDays
  unless (graceDays >= 0 && graceDays <= maxGraceDays) $
    throwError (InvalidRequest $ "graceDays must be between 0 and " <> show maxGraceDays)
  existing <- QS2SApiKey.findAllByClientId clientId
  (keyId, rawKey) <- issueKey clientId req.label Nothing
  now <- getCurrentTime
  let expiry = addUTCTime (fromIntegral (graceDays * 86400) :: NominalDiffTime) now
  forM_ (filter (\k -> k.enabled && isNothing k.expiresAt) existing) $ \k ->
    QS2SApiKey.setExpiry k.id expiry
  audit tokenInfo "S2S_KEY_ROTATE" keyId.getId (Just $ "grace " <> show graceDays <> "d")
  pure GenerateKeyRes {keyId, apiKey = rawKey}

revokeKey :: BeamFlow m r => TokenInfo -> Id DS2SK.S2sApiKey -> m APISuccess
revokeKey tokenInfo keyId = do
  s2sKey <- QS2SApiKey.findById keyId >>= fromMaybeM (InvalidRequest $ "Unknown S2S key: " <> keyId.getId)
  client <- QS2SClient.findById s2sKey.s2sClientId >>= fromMaybeM (InvalidRequest $ "Unknown S2S client: " <> s2sKey.s2sClientId.getId)
  void $ assertMayManageClient tokenInfo client
  QS2SApiKey.setEnabled keyId False
  audit tokenInfo "S2S_KEY_REVOKE" keyId.getId Nothing
  pure Success

setAllowedIps :: BeamFlow m r => TokenInfo -> Id DS2SC.S2sClient -> SetAllowedIpsReq -> m APISuccess
setAllowedIps tokenInfo clientId req = do
  client <- QS2SClient.findById clientId >>= fromMaybeM (InvalidRequest $ "Unknown S2S client: " <> clientId.getId)
  void $ assertMayManageClient tokenInfo client
  guardAllowedIps client.clientType req.allowedIps
  QS2SClient.updateAllowedIps clientId req.allowedIps
  audit tokenInfo "S2S_CLIENT_SET_IPS" clientId.getId (Just $ show req.allowedIps)
  pure Success

setClientEnabled :: BeamFlow m r => TokenInfo -> Id DS2SC.S2sClient -> SetEnabledReq -> m APISuccess
setClientEnabled tokenInfo clientId req = do
  client <- QS2SClient.findById clientId >>= fromMaybeM (InvalidRequest $ "Unknown S2S client: " <> clientId.getId)
  void $ assertMayManageClient tokenInfo client
  QS2SClient.setEnabled clientId req.enabled
  audit tokenInfo "S2S_CLIENT_SET_ENABLED" clientId.getId (Just $ show req.enabled)
  pure Success

-- | Lists every client for a SUPER_ADMIN; otherwise only clients whose backing person the caller
-- may manage (target's merchants within the caller's), matching assertMayManagePerson's scope.
listClients :: BeamFlow m r => TokenInfo -> m ListClientsRes
listClients tokenInfo = do
  clients <- QS2SClient.findAll
  superAdmin <- isSuperAdmin tokenInfo.personId
  visible <-
    if superAdmin
      then pure clients
      else do
        callerMerchants <- map (.merchantId) <$> QAccess.findAllMerchantAccessByPersonId tokenInfo.personId
        filterM (mayManage callerMerchants) clients
  pure $ ListClientsRes $ map toEntity visible
  where
    mayManage callerMerchants c = do
      targetMerchants <- map (.merchantId) <$> QAccess.findAllMerchantAccessByPersonId c.personId
      pure $ not (null targetMerchants) && all (`elem` callerMerchants) targetMerchants
    toEntity c =
      S2sClientAPIEntity
        { clientId = c.id,
          personId = c.personId,
          name = c.name,
          clientType = c.clientType,
          allowedIps = c.allowedIps,
          enabled = c.enabled
        }

listKeys :: BeamFlow m r => TokenInfo -> Id DS2SC.S2sClient -> m ListKeysRes
listKeys tokenInfo clientId = do
  client <- QS2SClient.findById clientId >>= fromMaybeM (InvalidRequest $ "Unknown S2S client: " <> clientId.getId)
  void $ assertMayManageClient tokenInfo client
  ks <- QS2SApiKey.findAllByClientId clientId
  pure $ ListKeysRes $ map toEntity ks
  where
    toEntity k =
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
