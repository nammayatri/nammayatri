{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wwarn=x-partial #-}

module Domain.Action.Dashboard.Person where

import Dashboard.Common
import Data.Char (isAlphaNum, isDigit, isLower, isUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (partitionEithers)
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as HS
import Data.List (groupBy, nub, sortOn, (\\))
import Data.List.Extra (chunksOf)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.AssignmentSync as AssignSync
import qualified Domain.Action.Dashboard.Capability as DCap
import qualified Domain.Action.Dashboard.PasswordEmail as PasswordEmail
import Domain.Action.Dashboard.ResetLink (cancelResetLink, cancelResetLinks, issueResetLink)
import qualified Domain.Types.Capability as DC
import qualified Domain.Types.DashboardActionType as DashAuth
import qualified Domain.Types.DeletedUser as DDU
import qualified Domain.Types.Entity as DE
import qualified Domain.Types.EntityAccess as DEA
import qualified Domain.Types.FleetScopeMode as DFSM
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantAccess as DAccess
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Person.API as AP
import qualified Domain.Types.Person.Type as DPT
import qualified Domain.Types.Person.Type as SP
import qualified Domain.Types.ResourceScope as DRS
import qualified Domain.Types.Role as DRole
import qualified Domain.Types.ServerName as DTServer
import qualified Domain.Types.Transaction as DT
import Kernel.Beam.Functions as B
import Kernel.External.Encryption (DbHash, EncKind (..), EncryptedHashedField, decrypt, encrypt, getDbHash, unEncrypted)
import qualified Kernel.External.Encryption as Fields
import qualified Kernel.External.Types as KET
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.APISuccess (APISuccess (..))
import qualified Kernel.Types.Beckn.City as City
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Predicate
import Kernel.Types.SlidingWindowLimiter
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Kernel.Utils.Validation
import qualified SharedLogic.Transaction as STransaction
import Storage.Beam.BeamFlow
import qualified Storage.Queries.DeletedUser as QDeletedUser
import qualified Storage.Queries.Entity as QEntity
import qualified Storage.Queries.EntityAccess as QEntityAccess
import qualified Storage.Queries.Merchant as QMerchant
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonCapability as QPC
import qualified Storage.Queries.PersonResourceAccess as QPRA
import qualified Storage.Queries.PersonRoleAssignment as QAssignment
import qualified Storage.Queries.RegistrationToken as QReg
import qualified Storage.Queries.Role as QRole
import qualified Storage.Queries.S2sClient as QS2SClient
import qualified Storage.Queries.Transaction as QT
import qualified Text.Show (show)
-- isSuperAdmin lives here rather than in Domain.Action.Dashboard.Capability: that module has no
-- export list, so it re-exports only what it defines, not what it imports.

import qualified Tools.Auth.ApiAuth as ApiAuth
import Tools.Auth.Capability (adminTierOf, isSuperAdmin)
import qualified Tools.Auth.Capability as Capability
import qualified Tools.Auth.Common as Auth
import Tools.Auth.Dashboard
import qualified Tools.Auth.FleetScope as FleetScope
import Tools.Auth.Merchant
import qualified Tools.Auth.Scope as DashboardScope
import qualified Tools.Auth.Verify as Verify
import Tools.Error
import qualified Tools.InternalClient as InternalClient

data ListPersonRes = ListPersonRes
  { list :: [DP.PersonAPIEntity],
    summary :: Summary
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype MerchantAccessReq = MerchantAccessReq
  { merchantId :: ShortId DMerchant.Merchant
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data MerchantCityAccessReq = MerchantCityAccessReq
  { merchantId :: ShortId DMerchant.Merchant,
    operatingCity :: City.City
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

type MerchantAccessRes = MerchantCityAccessReq

-- | Bulk grant/revoke of merchant-city access on one person in a single call.
-- `add`/`remove` each list a merchant with the cities to grant/revoke under it.
-- Every (merchant, city) is processed independently: the response reports a row
-- per item so a partial failure (one bad city, one denied merchant) never rolls
-- back the items that did succeed.
data UpdateMerchantCityAccessReq = UpdateMerchantCityAccessReq
  { add :: [MerchantCitiesReq],
    remove :: [MerchantCitiesReq]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data MerchantCitiesReq = MerchantCitiesReq
  { merchantId :: ShortId DMerchant.Merchant,
    cities :: [City.City]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data MerchantAccessOp = Grant | Revoke
  deriving (Generic, Show, Eq, ToJSON, FromJSON, ToSchema)

-- | One per (merchant, city, action). `success=False` carries a human-readable
-- `message`; `success=True` leaves it empty.
data MerchantCityAccessOutcome = MerchantCityAccessOutcome
  { merchantId :: ShortId DMerchant.Merchant,
    operatingCity :: City.City,
    action :: MerchantAccessOp,
    success :: Bool,
    message :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype UpdateMerchantCityAccessRes = UpdateMerchantCityAccessRes
  { results :: [MerchantCityAccessOutcome]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ChangePasswordReq = ChangePasswordReq
  { oldPassword :: Text,
    newPassword :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ChangePasswordAfterExpiryReq = ChangePasswordAfterExpiryReq
  { email :: Text,
    oldPassword :: Text,
    newPassword :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data CreatePersonReq = CreatePersonReq
  { firstName :: Text,
    lastName :: Text,
    roleId :: Id DRole.Role,
    email :: Text,
    mobileNumber :: Text,
    mobileCountryCode :: Text,
    password :: Text,
    dashboardType :: Maybe DPT.DashboardType,
    -- One token per person: the new person is created under this merchant/city,
    -- supplied by the request rather than inherited from a session the token no
    -- longer carries. The caller must themselves hold access to it (or be
    -- SUPER_ADMIN), enforced in 'createPerson'.
    merchantId :: ShortId DMerchant.Merchant,
    operatingCity :: City.City
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype ChangeEmailByAdminReq = ChangeEmailByAdminReq
  { newEmail :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype ChangeMobileNumberByAdminReq = ChangeMobileNumberByAdminReq
  { newMobileNumber :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype ChangePasswordByAdminReq = ChangePasswordByAdminReq
  { newPassword :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

-- | Exactly one of: @resetAll = true@ (every password user), or a non-empty @personIds@.
data ForcePasswordResetReq = ForcePasswordResetReq
  { personIds :: Maybe [Id DP.Person],
    resetAll :: Maybe Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ForcePasswordResetSkipped = ForcePasswordResetSkipped
  { personId :: Id DP.Person,
    reason :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ForcePasswordResetRes = ForcePasswordResetRes
  { resetCount :: Int,
    skipped :: [ForcePasswordResetSkipped]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype ReleaseRegisterReq = ReleaseRegisterReq
  {token :: Text}
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

newtype ChangeEnabledStatusReq = ChangeEnabledStatusReq
  { enabled :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ReleaseRegisterRes = ReleaseRegisterRes
  { username :: Text,
    token :: Text,
    otpEnabled :: Bool,
    merchantId :: Maybe Text,
    email :: Text,
    context :: Text,
    acl :: Maybe Text,
    merchantTrack :: Maybe Text,
    clientConfig :: Maybe Text,
    resellerId :: Maybe Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

data GetProductSpecInfoResp = GetProductSpecInfoResp
  { merchant_id :: Text,
    client_id :: Text,
    platform :: Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

registerRelease ::
  ( BeamFlow m r,
    EncFlow m r
  ) =>
  TokenInfo ->
  ReleaseRegisterReq ->
  m ReleaseRegisterRes
registerRelease _ ReleaseRegisterReq {..} = do
  return
    ReleaseRegisterRes
      { username = "Sidharth",
        token = token,
        otpEnabled = False,
        merchantId = Just "merchantId",
        email = "sidharth.sethu@juspay.in",
        context = "JUSPAY",
        acl = Just "{\"mjos_manager\":\"RW\"}",
        merchantTrack = Nothing,
        clientConfig = Nothing,
        resellerId = Nothing
      }

getProductSpecInfo ::
  BeamFlow m r =>
  Maybe Text ->
  m GetProductSpecInfoResp
getProductSpecInfo _ = do
  return
    GetProductSpecInfoResp
      { merchant_id = "nammayatriconsumer",
        client_id = "nammayatriconsumer",
        platform = "android"
      }

validateCreatePerson :: Validate CreatePersonReq
validateCreatePerson CreatePersonReq {..} =
  sequenceA_
    [ validateField "firstName" firstName $ MinLength 3 `And` P.name,
      validateField "lastName" lastName $ NotEmpty `And` P.name,
      validateField "email" email P.email,
      validateField "mobileNumber" mobileNumber P.mobileNumber,
      validateField "mobileCountryCode" mobileCountryCode P.mobileCountryCode
    ]

-- | Access tiers that carry administrative privilege and therefore must live on a
-- managed organizational email domain. Written as an exhaustive case rather than a
-- membership list so that adding a constructor to DashboardAccessType is a compile error
-- here instead of a silently uncovered tier.
isAdminTier :: DRole.DashboardAccessType -> Bool
isAdminTier = \case
  DRole.DASHBOARD_ADMIN -> True
  DRole.DASHBOARD_RELEASE_ADMIN -> True
  DRole.MERCHANT_ADMIN -> True
  DRole.TICKET_DASHBOARD_ADMIN -> True
  DRole.DASHBOARD_USER -> False
  DRole.DASHBOARD_OPERATOR -> False
  DRole.FLEET_OWNER -> False
  DRole.RENTAL_FLEET_OWNER -> False
  DRole.MERCHANT_MAKER -> False
  DRole.MERCHANT_SERVER -> False
  DRole.TICKET_DASHBOARD_USER -> False
  DRole.TICKET_DASHBOARD_MERCHANT -> False
  DRole.TICKET_DASHBOARD_APPROVER -> False

-- | Invariant: an account holding an admin-tier role must sit on one of its merchant's approved
-- email domains. Enforced at every path that can produce that pairing — person creation, role
-- assignment, and email change — not just at creation.
--
-- The allow-list is per-merchant (merchant.adminEmailDomains); an empty list leaves the
-- restriction switched off. Matching is exact: an allow-list entry of "maruti.co.in" admits
-- "user@maruti.co.in" but not "user@mail.maruti.co.in". Subdomains must be listed explicitly.
assertAdminEmailDomain ::
  BeamFlow m r =>
  Id DMerchant.Merchant ->
  DRole.Role ->
  Maybe Text ->
  m ()
assertAdminEmailDomain merchantId role mbEmail =
  when (isAdminTier role.dashboardAccessType) $ do
    merchant <- QMerchant.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
    let allowedDomains = merchant.adminEmailDomains
    unless (null allowedDomains) $ do
      -- An admin-tier account with no email at all cannot satisfy the restriction.
      email <- mbEmail & fromMaybeM (InvalidRequest adminEmailDomainError)
      let domain = T.toLower . T.drop 1 . T.dropWhile (/= '@') $ email
      unless (any (\allowed -> domain == T.toLower allowed) allowedDomains) $
        throwError $ InvalidRequest adminEmailDomainError

-- Deliberately does not echo the allow-list back to the caller.
adminEmailDomainError :: Text
adminEmailDomainError = "Administrator accounts must use an approved organizational email domain."

-- | Merchants whose admin-email policy a given person is subject to.
--
-- One person row carries one email across every merchant that person can reach, so checking only
-- the caller's merchant is too weak: an admin of a permissive merchant could set an address that
-- violates a stricter merchant the same person administers. Reachability is access rows when
-- there are any, the provisioning merchant otherwise. The caller's own merchant is always included,
-- which is what preserves today's behaviour for a person with neither access rows nor a
-- provisioning merchant.
--
-- Merchants with an empty allow-list impose nothing, so this only tightens where a policy is
-- actually configured. Two merchants with disjoint non-empty lists will reject every address for
-- a person they share, which is the correct outcome: such an account cannot satisfy both.
policyMerchantsForPerson ::
  BeamFlow m r =>
  TokenInfo ->
  SP.Person ->
  m [Id DMerchant.Merchant]
policyMerchantsForPerson _tokenInfo person = do
  -- One token per person: the caller has no single session merchant to add, so
  -- the policy set is exactly the merchants the subject person is provisioned on
  -- (their merchant_access, or their home merchant when they have no access yet).
  allAccess <- QAccess.findAllMerchantAccessByPersonId person.id
  pure $ policyMerchants (map (.merchantId) allAccess) person.merchantId

-- | The merchants a person is subject to: their merchant_access, or their home merchant when they
-- have no access rows. Pure so the batch path (listClients) and the per-person path can't drift.
policyMerchants :: [Id DMerchant.Merchant] -> Maybe (Id DMerchant.Merchant) -> [Id DMerchant.Merchant]
policyMerchants accessMerchants homeMerchant =
  nub $ if null accessMerchants then maybe [] (: []) homeMerchant else accessMerchants

-- | A non-super-admin may manage a person iff they are provisioned on some merchant and the caller
-- holds access to every one. Shared by assertMayManagePerson and listClients so they can't drift.
mayManageMerchantSubset :: [Id DMerchant.Merchant] -> [Id DMerchant.Merchant] -> Bool
mayManageMerchantSubset callerMerchants targetMerchants =
  not (null targetMerchants) && all (`elem` callerMerchants) targetMerchants

-- | 'assertAdminEmailDomain' against every merchant the person is subject to, not just the
-- caller's. Use this for mutations on an existing person; 'assertAdminEmailDomain' alone is right
-- only at creation, where there is no person row and so nothing else to be subject to.
assertAdminEmailDomainForPerson ::
  BeamFlow m r =>
  TokenInfo ->
  SP.Person ->
  DRole.Role ->
  Maybe Text ->
  m ()
assertAdminEmailDomainForPerson tokenInfo person role mbEmail =
  when (isAdminTier role.dashboardAccessType) $ do
    merchants <- policyMerchantsForPerson tokenInfo person
    forM_ merchants $ \merchantId -> assertAdminEmailDomain merchantId role mbEmail

-- | Granting a person access to a merchant is how somebody becomes a user of that merchant, so
-- leaving this open undoes every other cross-merchant guard: an admin of B could grant their own
-- user access to merchant A. Callers are held to their own merchant, with an escape hatch for a
-- SUPER_ADMIN, who legitimately provisions across merchants.
--
-- Unconditional, matching DCap.guardAdminMutation: the SUPER_ADMIN tier is seeded (seed-migration
-- 0018), so the existence guard that once kept these rules dormant no longer has anything to wait
-- for.
-- One token per person: a caller may grant access to a merchant only if they
-- themselves hold access to it (any city) -- or are SUPER_ADMIN. This replaces
-- the old "must equal my session merchant" check, since the token no longer
-- names one; the authority is the same (you can only provision merchants you are
-- a user of), minus the need to be "logged into" that merchant.
assertMayGrantAccessToMerchant :: BeamFlow m r => TokenInfo -> Id DMerchant.Merchant -> m ()
assertMayGrantAccessToMerchant tokenInfo targetMerchantId =
  unlessM (isSuperAdmin tokenInfo.personId) $ do
    callerAccess <- QAccess.findByPersonIdAndMerchantId tokenInfo.personId targetMerchantId
    when (null callerAccess) $ throwError AccessDenied

-- | Gate for every admin action on an existing person (credentials, contact details, 2FA, role,
-- enabled status, delete). The route only proves the caller is DASHBOARD_ADMIN of *some*
-- merchant, so without this any admin could take over any account, SUPER_ADMIN included.
-- A non-SUPER_ADMIN caller must hold access to every merchant the target is provisioned on, and
-- may not act on a SUPER_ADMIN or an admin-tier target. Nobody uses these on themselves; the
-- self-service endpoints (which check the old password etc.) exist for that.
assertMayManagePerson :: BeamFlow m r => TokenInfo -> SP.Person -> m ()
assertMayManagePerson tokenInfo target = do
  when (tokenInfo.personId == target.id) $
    throwError $ InvalidRequest "Use the self-service endpoint to change your own account"
  unlessM (isSuperAdmin tokenInfo.personId) $ do
    targetIsSuperAdmin <- isSuperAdmin target.id
    when targetIsSuperAdmin $ throwError AccessDenied
    targetRole <- QRole.findById target.roleId >>= fromMaybeM (RoleDoesNotExist target.roleId.getId)
    DCap.guardAdminMutation tokenInfo.personId targetRole.dashboardAccessType
    -- Same rule as 'assertMayGrantAccessToMerchant' per merchant, but with the caller's access
    -- fetched once rather than one query (plus a super-admin re-check) per target merchant.
    targetMerchants <- policyMerchantsForPerson tokenInfo target
    callerMerchants <- map (.merchantId) <$> QAccess.findAllMerchantAccessByPersonId tokenInfo.personId
    unless (mayManageMerchantSubset callerMerchants targetMerchants) $
      throwError AccessDenied

-- | Record an admin-initiated mutation against another person. Mirrors the shape deletePerson
-- already uses: who did it (requestorId), to whom (request), and when. The target's id is the
-- only payload — request bodies here carry credentials and must never reach the audit log.
recordAdminActionOnPerson ::
  BeamFlow m r =>
  DT.Endpoint DashAuth.DashboardActionType ->
  TokenInfo ->
  Id DP.Person ->
  m ()
recordAdminActionOnPerson endpoint tokenInfo personId = recordAdminActionOnPeople endpoint tokenInfo [personId]

-- | 'recordAdminActionOnPerson' for many targets: one audit row each, but the requestor is
-- looked up once rather than once per target.
recordAdminActionOnPeople ::
  BeamFlow m r =>
  DT.Endpoint DashAuth.DashboardActionType ->
  TokenInfo ->
  [Id DP.Person] ->
  m ()
recordAdminActionOnPeople _ _ [] = pure ()
recordAdminActionOnPeople endpoint tokenInfo personIds = do
  requestorMerchantId <- findRequestorMerchantId tokenInfo
  recordAdminActionOnPeopleFor endpoint tokenInfo requestorMerchantId personIds

-- | Identity token carries no merchant; admin actions are attributed to the admin's home
-- merchant when it is set.
findRequestorMerchantId :: BeamFlow m r => TokenInfo -> m (Maybe (Id DMerchant.Merchant))
findRequestorMerchantId tokenInfo = (>>= (.merchantId)) <$> QP.findById tokenInfo.personId

-- | Audit rows for an already-resolved requestor merchant, so a caller writing rows in several
-- steps looks the requestor up only once.
recordAdminActionOnPeopleFor ::
  BeamFlow m r =>
  DT.Endpoint DashAuth.DashboardActionType ->
  TokenInfo ->
  Maybe (Id DMerchant.Merchant) ->
  [Id DP.Person] ->
  m ()
recordAdminActionOnPeopleFor endpoint tokenInfo requestorMerchantId personIds =
  forM_ personIds $ \personId -> do
    transaction <- STransaction.buildDashboardAuthTransaction endpoint tokenInfo.personId requestorMerchantId
    QT.createDashboardTransaction transaction {DT.request = Just personId.getId}

validateChangeMobileNumberReq :: Validate ChangeMobileNumberByAdminReq
validateChangeMobileNumberReq ChangeMobileNumberByAdminReq {..} =
  sequenceA_
    [ validateField "mobileNumber" newMobileNumber P.mobileNumber
    ]

newtype CreatePersonRes = CreatePersonRes
  {person :: AP.PersonAPIEntity}
  deriving (Generic, ToJSON, FromJSON, ToSchema)

createPerson ::
  ( BeamFlow m r,
    EncFlow m r,
    CoreMetrics m,
    MonadMask m,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["controlCentreUrl" ::: Maybe Text],
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl]
  ) =>
  TokenInfo ->
  CreatePersonReq ->
  m CreatePersonRes
createPerson tokenInfo personEntity = do
  runRequestValidation validateCreatePerson personEntity
  validateStrongPassword personEntity.password
  unlessM
    ( isNothing
        <$> DPT.withDashboardType personEntity.dashboardType
          (\(_ :: Proxy t) -> QP.findByEmailWithType @t personEntity.email)
    )
    $ throwError (InvalidRequest "Email already registered")
  unlessM
    ( isNothing
        <$> DPT.withDashboardType personEntity.dashboardType
          (\(_ :: Proxy t) -> QP.findByMobileNumberWithType @t personEntity.mobileNumber personEntity.mobileCountryCode)
    )
    $ throwError (InvalidRequest "Phone already registered")
  let roleId = personEntity.roleId
  role <- QRole.findById roleId >>= fromMaybeM (RoleDoesNotExist roleId.getId)
  -- The new person is created under the merchant/city named in the request; the
  -- caller must hold access to it (or be SUPER_ADMIN).
  merchant <- QMerchant.findByShortId personEntity.merchantId >>= fromMaybeM (MerchantDoesNotExist personEntity.merchantId.getShortId)
  assertMayGrantAccessToMerchant tokenInfo merchant.id
  assertAdminEmailDomain merchant.id role (Just personEntity.email)
  -- Admin tiering (existence-guarded): once a SUPER_ADMIN is seeded, only a
  -- SUPER_ADMIN can create admin-tier persons. Legacy behavior until then.
  DCap.guardAdminMutation tokenInfo.personId role.dashboardAccessType
  personId <-
    if DRole.isBppSyncRole role
      then do
        roleName <- driverRoleName role.dashboardAccessType
        let createReq =
              InternalClient.CreatePersonReq
                { email = Just personEntity.email,
                  firstName = personEntity.firstName,
                  lastName = personEntity.lastName,
                  mobileCountryCode = personEntity.mobileCountryCode,
                  mobileNumber = personEntity.mobileNumber,
                  password = Nothing,
                  roleName = roleName
                }
        res <- InternalClient.callBPPInternalCreatePerson (getShortId merchant.shortId) personEntity.operatingCity createReq
        pure $ cast res.personId
      else generateGUID
  person <- buildPerson personId personEntity (role.dashboardAccessType) merchant.id
  decPerson <- decrypt person
  let personAPIEntity = AP.makePersonAPIEntity decPerson role [] Nothing [] Nothing
  QP.create person
  resetPasswordLink <- issueResetLink welcomeResetLinkTtlInSecs person.id
  sendWelcomeEmail merchant role personEntity resetPasswordLink
  AssignSync.syncPersonAssignments personId
  return $ CreatePersonRes personAPIEntity

-- | Emails the new user their login details through the driver app's internal
-- welcome-email endpoint. Sent for every role. Best effort: a failure is logged
-- and never blocks user creation. Neither the password nor the error text is
-- logged, since client errors can echo the request.
sendWelcomeEmail ::
  ( BeamFlow m r,
    CoreMetrics m,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl]
  ) =>
  DMerchant.Merchant ->
  DRole.Role ->
  CreatePersonReq ->
  Maybe Text ->
  m ()
sendWelcomeEmail merchant role personEntity resetPasswordLink = do
  let shortId = getShortId merchant.shortId
      -- The template lives with the driver app, whose merchants are X_PARTNER.
      bppShortId = if "_PARTNER" `T.isSuffixOf` shortId then shortId else shortId <> "_PARTNER"
      req =
        InternalClient.SendWelcomeEmailReq
          { email = personEntity.email,
            roleName = role.name,
            password = personEntity.password,
            resetPasswordLink
          }
  result <- try @_ @SomeException $ InternalClient.callBPPInternalSendWelcomeEmail bppShortId personEntity.operatingCity req
  case result of
    Right _ -> pure ()
    Left _ -> logError $ "Welcome email request failed for merchant " <> shortId <> ", city " <> show personEntity.operatingCity <> ", role " <> role.name

welcomeResetLinkTtlInSecs :: Int
welcomeResetLinkTtlInSecs = 7 * 24 * 60 * 60

driverRoleName :: MonadFlow m => DRole.DashboardAccessType -> m Text
driverRoleName role = case role of
  DRole.FLEET_OWNER -> pure "FLEET_OWNER"
  DRole.RENTAL_FLEET_OWNER -> pure "FLEET_OWNER"
  DRole.DASHBOARD_OPERATOR -> pure "OPERATOR"
  DRole.DASHBOARD_ADMIN -> pure "ADMIN"
  DRole.MERCHANT_ADMIN -> pure "ADMIN"
  other -> throwError $ InternalError $ "Role is marked bpp-sync but has no driver-app mapping: " <> show other

listPerson ::
  (BeamFlow m r, EncFlow m r) =>
  TokenInfo ->
  Maybe Text ->
  Maybe Integer ->
  Maybe Integer ->
  Maybe (Id DP.Person) ->
  m ListPersonRes
listPerson _ mbSearchStringRaw mbLimit mbOffset mbPersonId = do
  let mbSearchString = (T.strip <$> mbSearchStringRaw) >>= \s -> if T.null s then Nothing else Just s
  mbSearchStrDBHash <- traverse (getDbHash . T.toLower) mbSearchString
  personAndRoleList <- B.runInReplica $ QP.findAllWithLimitOffset mbSearchString mbSearchStrDBHash mbLimit mbOffset mbPersonId
  res <- forM personAndRoleList $ \(encPerson, role, merchantAccessList, merchantCityAccessList) -> do
    decPerson <- decrypt encPerson
    let availableCitiesForMerchant = makeAvailableCitiesForMerchant merchantAccessList merchantCityAccessList
    pure $ AP.makePersonAPIEntity decPerson role (nub merchantAccessList) (Just availableCitiesForMerchant) [] Nothing
  let count = length res
  let summary = Summary {totalCount = 10000, count}
  pure $ ListPersonRes {list = res, summary = summary}

maxPTPageSize :: Integer
maxPTPageSize = 100

data ListPTEmployeeRes = ListPTEmployeeRes
  { list :: [AP.PTEmployeeAPIEntity],
    summary :: Summary
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

-- Depot-operations view: PT staff of the caller's merchant with the credentials and depot
-- assignments that screen needs. entityShortId is resolved against the caller's merchant, so an
-- unknown or foreign depot is rejected rather than silently returning everyone.
ptList ::
  ( BeamFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  TokenInfo ->
  ShortId DMerchant.Merchant ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Integer ->
  Maybe Integer ->
  m ListPTEmployeeRes
ptList tokenInfo merchantShortId mbSearchStringRaw mbRoleName mbEntityShortId mbTokenNo mbLimit mbOffset = do
  -- DashboardAuth only checks the session, so Layer A is enforced here as the retired special-zone dashboard tree did.
  actorPerson <- Verify.verifyAccessLevel (ApiAuth.showUserActionType DashAuth.DASHBOARD_USER_PT_LIST) tokenInfo.personId
  merchant <-
    QMerchant.findByShortId merchantShortId
      >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  actorAccess <- QAccess.findByPersonIdAndMerchantId tokenInfo.personId merchant.id
  when (null actorAccess) $
    throwError AccessDenied
  actorRole <- QRole.findById actorPerson.roleId >>= fromMaybeM (RoleDoesNotExist actorPerson.roleId.getId)
  -- Admin bypasses the accessibleRoles gate, same policy as bulkUpsert and Roles.listV2.
  let mbVisibleRoleIds =
        if actorRole.dashboardAccessType == DRole.DASHBOARD_ADMIN
          then Nothing
          else Just actorRole.accessibleRoles
  let mbSearchString = (T.strip <$> mbSearchStringRaw) >>= \s -> if T.null s then Nothing else Just s
  mbSearchStrDBHash <- traverse (getDbHash . T.toLower) mbSearchString
  -- tokenNo is stored encrypted and written without case-folding, so hash it verbatim.
  mbTokenNoDBHash <- traverse getDbHash ((T.strip <$> mbTokenNo) >>= \s -> if T.null s then Nothing else Just s)
  mbEntityId <- forM mbEntityShortId $ \shortId ->
    QEntity.findByMerchantAndShortId merchant.id (ShortId shortId)
      >>= fmap (.id) . fromMaybeM (InvalidRequest $ "Entity " <> shortId <> " does not exist for this merchant")
  -- Every returned row costs a passetto round-trip to decrypt tokenNo and vpa, so the caller
  -- cannot widen the page arbitrarily.
  -- Only the upper bound was capped, so a negative limit or offset reached Postgres as LIMIT/OFFSET -1.
  let cappedLimit = max 0 $ min maxPTPageSize (fromMaybe maxPTPageSize mbLimit)
      safeOffset = max 0 <$> mbOffset
  (personAndRoleList, totalCount) <- B.runInReplica $ QP.findAllPTWithLimitOffset merchant.id mbSearchString mbSearchStrDBHash mbRoleName mbEntityId mbTokenNoDBHash mbVisibleRoleIds (Just cappedLimit) safeOffset
  entityGrants <- B.runInReplica $ QEntityAccess.findAllByPersonIdsAndMerchantId (map ((.id) . fst) personAndRoleList) merchant.id
  -- Retired depots stay visible here, unlike profile: staff on one must be findable to reassign.
  let grantedEntityIds = nub $ entityGrants <&> (.entityId)
  entities <- B.runInReplica $ QEntity.findAllByIds grantedEntityIds
  let missingEntityIds = filter (`notElem` (entities <&> (.id))) grantedEntityIds
  unless (null missingEntityIds) $
    logError $ "Dangling entity grants in ptList: " <> T.intercalate ", " (missingEntityIds <&> (.getId))
  let entityIdsByPerson = M.fromListWith (flip (<>)) [(grant.personId, [grant.entityId]) | grant <- entityGrants]
      entityById = M.fromList [(entity.id, entity) | entity <- entities]
  res <- forM personAndRoleList $ \(encPerson, role) -> do
    decPerson <- decrypt encPerson
    let personEntities = mapMaybe (`M.lookup` entityById) (M.findWithDefault [] encPerson.id entityIdsByPerson)
    pure $ AP.makePTEmployeeAPIEntity decPerson role personEntities
  pure $ ListPTEmployeeRes {list = res, summary = Summary {totalCount = totalCount, count = length res}}

makeAvailableCitiesForMerchant :: [ShortId DMerchant.Merchant] -> [City.City] -> [DP.AvailableCitiesForMerchant]
makeAvailableCitiesForMerchant merchantAccessList merchantCityAccessList = do
  let merchantCityList = sortOn fst $ zip merchantAccessList merchantCityAccessList
  let groupedByMerchant = groupBy ((==) `on` fst) merchantCityList
  if null groupedByMerchant
    then []
    else do
      let merchantAccesslistWithCity = map (\group -> DP.AvailableCitiesForMerchant (fst (head group)) (map snd group)) groupedByMerchant
      merchantAccesslistWithCity

assignRole ::
  (BeamFlow m r, EncFlow m r, Auth.AuthFlow m r, Redis.HedisFlow m r) =>
  TokenInfo ->
  Id DP.Person ->
  Id DRole.Role ->
  m APISuccess
assignRole tokenInfo personId roleId = do
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  oldRole <- QRole.findById person.roleId >>= fromMaybeM (RoleDoesNotExist person.roleId.getId)
  newRole <- QRole.findById roleId >>= fromMaybeM (RoleDoesNotExist roleId.getId)
  -- Promotion into an admin tier must satisfy the same domain restriction as creating one.
  -- Guarded on the tier so that ordinary role changes don't pay a passetto round trip to decrypt
  -- an email whose value would then be discarded.
  when (isAdminTier newRole.dashboardAccessType) $ do
    decPerson <- decrypt person
    assertAdminEmailDomainForPerson tokenInfo person newRole decPerson.email
  when (DRole.isBppSyncRole oldRole || DRole.isBppSyncRole newRole) $
    throwError RoleConversionNotAllowed
  -- Admin tiering (existence-guarded): promoting into (or demoting out of) an
  -- admin-tier role requires SUPER_ADMIN once one is seeded; also nobody
  -- reassigns their own role.
  when (tokenInfo.personId == personId) $
    throwError $ InvalidRequest "Cannot change your own role"
  assertMayManagePerson tokenInfo person
  DCap.guardAdminMutation tokenInfo.personId newRole.dashboardAccessType
  DCap.guardAdminMutation tokenInfo.personId oldRole.dashboardAccessType
  rolesBefore <- FleetScope.rolesHeldBy person
  QP.updatePersonRole personId newRole
  -- Only where fleet scope is enforced does a role change how this person may log in.
  whenM (FleetScope.reachesEnforcedMerchant personId) $
    FleetScope.endSessionsOnTwoFaRoleGrant personId rolesBefore newRole
  AssignSync.syncPersonAssignments personId
  recordAdminActionOnPerson DT.DashboardUserRoleAssign tokenInfo personId
  pure Success

data GrantRoleReq = GrantRoleReq
  { -- | The merchant the role is held in. The session names no merchant (one token per person).
    merchantId :: ShortId DMerchant.Merchant,
    roleId :: Id DRole.Role,
    -- | CITY or MERCHANT. A role on a fleet is offered through the fleet instead.
    scopeType :: DPRA.ScopeType,
    -- | The city, for a CITY role.
    operatingCity :: Maybe City.City
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | Give a person another role on a city or on the whole merchant, beside their own. It adds access only
-- once the merchant's fleet scope is ENFORCE, and only inside that city or merchant. The person must
-- already reach it: this gives a role there, not access to it.
grantRole ::
  (BeamFlow m r, EncFlow m r, Auth.AuthFlow m r, Redis.HedisFlow m r, HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]]) =>
  TokenInfo ->
  Id DP.Person ->
  GrantRoleReq ->
  m APISuccess
grantRole tokenInfo personId req = do
  when (tokenInfo.personId == personId) $
    throwError $ InvalidRequest "Cannot change your own roles"
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  ownRole <- QRole.findById person.roleId >>= fromMaybeM (RoleDoesNotExist person.roleId.getId)
  role <- QRole.findById req.roleId >>= fromMaybeM (RoleDoesNotExist req.roleId.getId)
  -- A disabled role grants nothing, so it is never given out ('Domain.Action.Dashboard.Roles.disableRole').
  when (role.isDisabled == Just True) $ throwError $ InvalidRequest "This role is disabled"
  when (DRole.isBppSyncRole role) $
    throwError $ InvalidRequest "Fleet and operator roles cannot be granted on a city or merchant"
  merchant <- QMerchant.findByShortId req.merchantId >>= fromMaybeM (MerchantDoesNotExist req.merchantId.getShortId)
  merchantServerAccessCheck merchant
  -- The same rule as granting access to the merchant ('assignMerchantCityAccess').
  assertMayGrantAccessToMerchant tokenInfo merchant.id
  scopeId <- case (req.scopeType, req.operatingCity) of
    (DPRA.CITY, Just scopeCity) -> do
      held <- QAccess.findByPersonIdAndMerchantIdAndCity personId merchant.id scopeCity
      when (isNothing held) $ throwError $ InvalidRequest "The person has no access to this city. Assign the city first."
      pure $ show scopeCity
    (DPRA.MERCHANT, Nothing) -> do
      held <- QAccess.findByPersonIdAndMerchantId personId merchant.id
      when (null held) $ throwError $ InvalidRequest "The person has no access to this merchant"
      pure merchant.id.getId
    _ -> throwError $ InvalidRequest "Give a city with a CITY role, and none with a MERCHANT role. Fleet roles are offered through the fleet."
  -- The same protections as changing the person's own role ('assignRole').
  DCap.guardAdminMutation tokenInfo.personId role.dashboardAccessType
  DCap.guardAdminMutation tokenInfo.personId ownRole.dashboardAccessType
  when (isAdminTier role.dashboardAccessType) $ do
    decPerson <- decrypt person
    assertAdminEmailDomainForPerson tokenInfo person role decPerson.email
  rolesBefore <- FleetScope.rolesHeldBy person
  existing <- QAssignment.findByPersonRoleScope personId role.id req.scopeType scopeId merchant.id
  case existing of
    Just assignment -> do
      when (assignment.status == DPRA.ACTIVE && assignment.manuallyGranted) $
        throwError $ InvalidRequest "The person already holds this role there"
      QAssignment.grantManually tokenInfo.personId assignment.id
    Nothing -> do
      assignmentId <- generateGUID
      now <- getCurrentTime
      QAssignment.create
        DPRA.PersonRoleAssignment
          { id = assignmentId,
            personId = personId,
            roleId = role.id,
            scopeType = req.scopeType,
            scopeId = scopeId,
            merchantId = merchant.id,
            status = DPRA.ACTIVE,
            grantedBy = Just tokenInfo.personId,
            manuallyGranted = True,
            handoverFrom = Nothing,
            createdAt = now,
            updatedAt = now
          }
  when (merchant.fleetScopeMode == DFSM.ENFORCE) $
    FleetScope.endSessionsOnTwoFaRoleGrant personId rolesBefore role
  recordAdminActionOnPerson DT.DashboardUserRoleGrant tokenInfo personId
  pure Success

-- | Take back a city or merchant role that was granted with 'grantRole'. The roles that follow the person's
-- own role and city access are changed there, and fleet roles through the fleet.
revokeRole ::
  BeamFlow m r =>
  TokenInfo ->
  Id DP.Person ->
  Id DPRA.PersonRoleAssignment ->
  m APISuccess
revokeRole tokenInfo personId assignmentId = do
  when (tokenInfo.personId == personId) $
    throwError $ InvalidRequest "Cannot change your own roles"
  assignment <- QAssignment.findById assignmentId >>= fromMaybeM (InvalidRequest "No such assignment")
  unless (assignment.personId == personId) $
    throwError $ InvalidRequest "No such assignment"
  -- The session names no merchant; the caller must be able to grant in the assignment's merchant.
  assertMayGrantAccessToMerchant tokenInfo assignment.merchantId
  unless (assignment.manuallyGranted && assignment.scopeType /= DPRA.FLEET) $
    throwError $ InvalidRequest "Only a city or merchant role that was granted on its own can be revoked here"
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  ownRole <- QRole.findById person.roleId >>= fromMaybeM (RoleDoesNotExist person.roleId.getId)
  role <- QRole.findById assignment.roleId >>= fromMaybeM (RoleDoesNotExist assignment.roleId.getId)
  DCap.guardAdminMutation tokenInfo.personId role.dashboardAccessType
  DCap.guardAdminMutation tokenInfo.personId ownRole.dashboardAccessType
  QAssignment.updateStatus DPRA.REVOKED assignment.id
  -- Where the person's own role is this same role, the sync puts it back as one it manages.
  AssignSync.syncPersonAssignments personId
  recordAdminActionOnPerson DT.DashboardUserRoleRevoke tokenInfo personId
  pure Success

assignMerchantCityAccess ::
  ( BeamFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]]
  ) =>
  TokenInfo ->
  Id DP.Person ->
  MerchantCityAccessReq ->
  m APISuccess
assignMerchantCityAccess tokenInfo personId req = do
  merchant <-
    QMerchant.findByShortId req.merchantId
      >>= fromMaybeM (MerchantDoesNotExist req.merchantId.getShortId)
  merchantServerAccessCheck merchant
  -- Same-merchant grants are open to any admin of that merchant, including onto persons
  -- provisioned under other merchants; cross-merchant grants remain SUPER_ADMIN-gated.
  assertMayGrantAccessToMerchant tokenInfo merchant.id
  let isSupportedCity = req.operatingCity `elem` (merchant.supportedOperatingCities)
  unless isSupportedCity $
    throwError $ InvalidRequest "Server does not support this city"
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- Granting admin-tier access into a merchant must satisfy that merchant's domain policy.
  -- Without this the control is bypassable in one hop: provision the admin under a merchant with
  -- no allow-list, then grant them access to the merchant that has one. Checked against
  -- merchant.id, the merchant being joined, rather than the caller's.
  role <- QRole.findById person.roleId >>= fromMaybeM (RoleDoesNotExist person.roleId.getId)
  when (isAdminTier role.dashboardAccessType) $ do
    decPerson <- decrypt person
    assertAdminEmailDomain merchant.id role decPerson.email
  mbMerchantAccess <- QAccess.findByPersonIdAndMerchantIdAndCity personId merchant.id req.operatingCity
  whenJust mbMerchantAccess $ \_ -> do
    throwError $ InvalidRequest "Merchant access already assigned."
  merchantAccess <- buildMerchantAccess personId merchant.id merchant.shortId req.operatingCity
  QAccess.create merchantAccess
  -- Drop the person's cached merchant_access set so the newly granted MOC is usable immediately.
  DashboardScope.invalidateMerchantAccess personId
  AssignSync.syncPersonAssignments personId
  pure Success

resetMerchantAccess ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  TokenInfo ->
  Id DP.Person ->
  MerchantAccessReq ->
  m APISuccess
resetMerchantAccess tokenInfo personId req = do
  merchant <-
    QMerchant.findByShortId req.merchantId
      >>= fromMaybeM (MerchantDoesNotExist req.merchantId.getShortId)
  merchantServerAccessCheck merchant
  assertMayGrantAccessToMerchant tokenInfo merchant.id
  _person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  merchantAccesses <- QAccess.findByPersonIdAndMerchantId personId merchant.id
  case merchantAccesses of
    [] -> throwError $ InvalidRequest "Server access already denied."
    (x : _) -> do
      -- One token per person: revoking one merchant's access does not drop the
      -- person's identity session. Removing the merchant_access row and dropping
      -- the cached set makes the next request deny this merchant at once.
      QAccess.deleteById x.id
      DashboardScope.invalidateMerchantAccess personId
      AssignSync.syncPersonAssignments personId
      pure Success

resetMerchantCityAccess ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  TokenInfo ->
  Id DP.Person ->
  MerchantCityAccessReq ->
  m APISuccess
resetMerchantCityAccess tokenInfo personId req = do
  merchant <-
    QMerchant.findByShortId req.merchantId
      >>= fromMaybeM (MerchantDoesNotExist req.merchantId.getShortId)
  merchantServerAccessCheck merchant
  assertMayGrantAccessToMerchant tokenInfo merchant.id
  _person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  mbMerchantAccess <- QAccess.findByPersonIdAndMerchantIdAndCity personId merchant.id req.operatingCity
  case mbMerchantAccess of
    Nothing -> throwError $ InvalidRequest "Server access already denied."
    Just merchantAccess -> do
      -- this function uses tokens from db, so should be called before transaction
      -- One token per person: revoking one city does not drop the identity
      -- session; invalidating the cached merchant_access set makes the next
      -- request deny this merchant/city.
      QAccess.deleteById merchantAccess.id
      DashboardScope.invalidateMerchantAccess personId
      AssignSync.syncPersonAssignments personId
      pure Success

-- | Generic bulk editor for a person's merchant-city access. One call grants
-- (`add`) and/or revokes (`remove`) any number of (merchant, city) pairs and
-- returns a per-item outcome so the caller sees exactly which pairs succeeded
-- and why the rest failed — the successful mutations are committed regardless.
--
-- Authorization is CITY-SCOPED (stricter than the single-grant APIs, which gate
-- at merchant level): a non-SUPER_ADMIN caller may only touch a (merchant, city)
-- they themselves hold access to. SUPER_ADMIN bypasses this. The admin-tier
-- email-domain policy and server-availability checks from the single-grant path
-- are preserved.
updateMerchantCityAccess ::
  ( BeamFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]]
  ) =>
  TokenInfo ->
  Id DP.Person ->
  UpdateMerchantCityAccessReq ->
  m UpdateMerchantCityAccessRes
updateMerchantCityAccess tokenInfo personId req = do
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  role <- QRole.findById person.roleId >>= fromMaybeM (RoleDoesNotExist person.roleId.getId)
  decPerson <- decrypt person
  availableServers <- asks (.dataServers)
  callerIsSuperAdmin <- isSuperAdmin tokenInfo.personId
  -- Prefetch the giver's entire merchant_access set in ONE query (skipped for
  -- SUPER_ADMIN, who bypasses the city-scoped gate), so the per-city caller
  -- authorization below is an in-memory check rather than a KV lookup per item.
  callerAccess <-
    if callerIsSuperAdmin
      then pure []
      else QAccess.findAllMerchantAccessByPersonId tokenInfo.personId
  let serverNames = availableServers <&> (.name)
      callerHolds mId city =
        callerIsSuperAdmin || any (\a -> a.merchantId == mId && a.operatingCity == city) callerAccess
      fail' op mSid city msg =
        MerchantCityAccessOutcome {merchantId = mSid, operatingCity = city, action = op, success = False, message = Just msg}
      ok' op mSid city =
        MerchantCityAccessOutcome {merchantId = mSid, operatingCity = city, action = op, success = True, message = Nothing}
      runGrant op merchant city =
        -- Admin-tier access into a merchant must satisfy that merchant's email-domain
        -- policy (pure check — mirrors assertAdminEmailDomain without throwing).
        case adminEmailDomainOutcome merchant role decPerson.email of
          Just msg -> pure $ fail' op merchant.shortId city msg
          Nothing -> do
            mbExisting <- QAccess.findByPersonIdAndMerchantIdAndCity personId merchant.id city
            case mbExisting of
              Just _ -> pure $ fail' op merchant.shortId city "Merchant access already assigned"
              Nothing -> do
                acc <- buildMerchantAccess personId merchant.id merchant.shortId city
                QAccess.create acc
                pure $ ok' op merchant.shortId city
      runRevoke op merchant city = do
        mbExisting <- QAccess.findByPersonIdAndMerchantIdAndCity personId merchant.id city
        case mbExisting of
          Nothing -> pure $ fail' op merchant.shortId city "Server access already denied"
          Just acc -> do
            QAccess.deleteById acc.id
            pure $ ok' op merchant.shortId city
      processCity op merchant city =
        if not (callerHolds merchant.id city)
          then pure $ fail' op merchant.shortId city "You do not have access to this merchant and city"
          else
            if city `notElem` merchant.supportedOperatingCities
              then pure $ fail' op merchant.shortId city "Server does not support this city"
              else case op of
                Grant -> runGrant op merchant city
                Revoke -> runRevoke op merchant city
      processGrant op MerchantCitiesReq {merchantId = mSid, cities} = do
        mbMerchant <- QMerchant.findByShortId mSid
        case mbMerchant of
          Nothing -> pure [fail' op mSid c "Merchant not found" | c <- cities]
          Just merchant
            | not (all (`elem` serverNames) merchant.serverNames) ->
              pure [fail' op mSid c "Server for this merchant is not available" | c <- cities]
            | otherwise -> mapM (processCity op merchant) cities
  addResults <- concat <$> mapM (processGrant Grant) req.add
  removeResults <- concat <$> mapM (processGrant Revoke) req.remove
  let results = addResults <> removeResults
  -- Invalidate the person's cached merchant_access set once, only if any row
  -- actually mutated, so the next request sees the new grants immediately.
  when (any (.success) results) $ do
    DashboardScope.invalidateMerchantAccess personId
    -- The city roles follow city access, as with every other access editor: a city granted here gets its
    -- assignment, and one taken away loses it.
    AssignSync.syncPersonAssignments personId
  pure UpdateMerchantCityAccessRes {results}

-- | Pure mirror of assertAdminEmailDomain: Nothing = allowed, Just err = rejected.
adminEmailDomainOutcome :: DMerchant.Merchant -> DRole.Role -> Maybe Text -> Maybe Text
adminEmailDomainOutcome merchant role mbEmail
  | not (isAdminTier role.dashboardAccessType) = Nothing
  | null merchant.adminEmailDomains = Nothing
  | otherwise = case mbEmail of
    Nothing -> Just adminEmailDomainError
    Just email ->
      let domain = T.toLower . T.drop 1 . T.dropWhile (/= '@') $ email
       in if any (\allowed -> domain == T.toLower allowed) merchant.adminEmailDomains
            then Nothing
            else Just adminEmailDomainError

changePassword ::
  ( BeamFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  TokenInfo ->
  ChangePasswordReq ->
  m APISuccess
changePassword tokenInfo req = do
  encPerson <- QP.findById tokenInfo.personId >>= fromMaybeM (PersonNotFound tokenInfo.personId.getId)
  validateStrongPassword req.newPassword

  newHash <- getDbHash req.newPassword
  let oldActual = encPerson.passwordHash
  oldProvided <- getDbHash req.oldPassword
  unless (oldActual == Just oldProvided) . throwError $ InvalidRequest "Old password is incorrect."
  QP.updatePersonPassword tokenInfo.personId newHash
  cancelResetLink tokenInfo.personId
  -- Cleanup: delete the person's (single, identity) auth token from cache and db
  -- to enforce re-authentication after a password change.
  Auth.cleanCachedTokens tokenInfo.personId
  QReg.deleteAllByPersonId tokenInfo.personId
  pure Success

-- | Rate-limit bucket keyed on email. Deliberately shared with login (Registration.login) so an
-- attacker cannot get a fresh budget by switching between the two endpoints that both resolve
-- credentials via findByEmailAndPassword.
--
-- Normalized the same way the lookup is: findByEmailAndPasswordWithType hashes the lower-cased
-- email, so a mixed-case and a lower-case spelling resolve to one account. Keying on the raw string
-- gave each casing its own budget, which is a fresh set of guesses per variant against one account.
-- Stripping surrounding whitespace only ever merges buckets further, so it cannot widen the budget.
makeEmailHitsCountKey :: Maybe Text -> Text
makeEmailHitsCountKey email = "Email:" <> maybe "" normalizeEmailForKey email <> ":hitsCount"
  where
    normalizeEmailForKey = T.toLower . T.strip

changePasswordAfterExpiry ::
  ( BeamFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["loginRateLimitOptions" ::: APIRateLimitOptions]
  ) =>
  ChangePasswordAfterExpiryReq ->
  m APISuccess
changePasswordAfterExpiry req = do
  -- Unauthenticated and resolves credentials, so it is a password oracle unless limited exactly
  -- as login is. This is also the sole recovery path for an admin-reset account.
  loginRateLimitOptions <- asks (.loginRateLimitOptions)
  checkSlidingWindowLimitWithOptions (makeEmailHitsCountKey (Just req.email)) loginRateLimitOptions
  encPerson <- QP.findByEmailAndPasswordAnyDashboard req.email req.oldPassword >>= fromMaybeM (PersonDoesNotExist req.email)
  -- A super-admin force reset must be completed through the emailed link: otherwise anyone
  -- holding the (possibly leaked) current password could complete it and take the account.
  when (encPerson.forcePasswordResetViaEmail == Just True) $
    throwError PasswordResetEmailRequired
  -- Checked after the credential lookup so it cannot be used to probe passwords. Without it a
  -- forced reset could be satisfied by "changing" to the same secret.
  when (req.newPassword == req.oldPassword) $
    throwError $ InvalidRequest "New password must be different from the current password."
  validateStrongPassword req.newPassword
  newHash <- getDbHash req.newPassword
  QP.updatePersonPassword encPerson.id newHash
  cancelResetLink encPerson.id
  pure Success

validateStrongPassword :: (BeamFlow m r) => Text -> m ()
validateStrongPassword password = do
  let pwd = T.unpack password
      specialChars :: [Char]
      specialChars = "!@#$%^&*()-_=+[]{}|;:',.<>?/`~"

  unless (length pwd >= 10) $
    throwError $ InvalidRequest "Password must be at least 10 characters long."

  unless (any isUpper pwd) $
    throwError $ InvalidRequest "Password must contain at least one uppercase letter."

  unless (any isLower pwd) $
    throwError $ InvalidRequest "Password must contain at least one lowercase letter."

  unless (any isDigit pwd) $
    throwError $ InvalidRequest "Password must contain at least one number."

  unless (any (`elem` specialChars) pwd) $
    throwError $ InvalidRequest "Password must contain at least one special character."

buildMerchantAccess :: BeamFlow m r => Id DP.Person -> Id DMerchant.Merchant -> ShortId DMerchant.Merchant -> City.City -> m DAccess.MerchantAccess
buildMerchantAccess personId merchantId merchantShortId city = do
  uid <- generateGUID
  now <- getCurrentTime
  return $
    DAccess.MerchantAccess
      { id = Id uid,
        personId = personId,
        merchantId = merchantId,
        merchantShortId = merchantShortId,
        createdAt = now,
        operatingCity = city
      }

profile ::
  (BeamFlow m r, EncFlow m r) =>
  TokenInfo ->
  m DP.PersonAPIEntity
profile tokenInfo = do
  encPerson <- B.runInReplica $ QP.findById tokenInfo.personId >>= fromMaybeM (PersonNotFound tokenInfo.personId.getId)
  role <- B.runInReplica $ QRole.findById encPerson.roleId >>= fromMaybeM (RoleNotFound encPerson.roleId.getId)
  merchantAccessList <- B.runInReplica $ QAccess.findAllMerchantAccessByPersonId tokenInfo.personId
  decPerson <- decrypt encPerson
  -- One token per person: no single session merchant, so show the person's
  -- entity grants across every merchant they hold them under.
  entityGrants <- B.runInReplica $ QEntityAccess.findAllByPersonId tokenInfo.personId
  let grantedEntityIds = entityGrants <&> (.entityId)
  personEntities <- B.runInReplica $ QEntity.findAllByIdsOrdered grantedEntityIds
  -- entity_access carries no FK, so a deleted depot leaves a dangling grant. Profile is a
  -- login-critical read: log the integrity break rather than locking the person out over it.
  let missingEntityIds = filter (`notElem` (personEntities <&> (.id))) grantedEntityIds
  unless (null missingEntityIds) $
    logError $
      "Dangling entity grants for person " <> tokenInfo.personId.getId <> ": "
        <> T.intercalate ", " (missingEntityIds <&> (.getId))
  -- A retired depot keeps its grants (soft delete is reversible) but must not render as current.
  let livePersonEntities = filter (not . (.deleted)) personEntities
  case merchantAccessList of
    [] -> throwError (InvalidRequest "No access to any merchant")
    merchantAccessList' -> do
      let sortedMerchantAccessList = sortOn DAccess.merchantId merchantAccessList'
      let groupedByMerchant = groupBy ((==) `on` DAccess.merchantId) sortedMerchantAccessList
      let merchantAccesslistWithCity = map (\group -> AP.AvailableCitiesForMerchant ((.merchantShortId) (head group)) (map (.operatingCity) group)) groupedByMerchant
      pure $ AP.makePersonAPIEntity decPerson role (merchantAccesslistWithCity <&> (.merchantShortId)) (Just merchantAccesslistWithCity) livePersonEntities (AP.presentableTokenNo decPerson.tokenNo)

updateProfile ::
  BeamFlow m r =>
  TokenInfo ->
  UpdateProfileReq ->
  m APISuccess
updateProfile tokenInfo req = do
  whenJust req.language $ \lang ->
    QP.updateLanguage tokenInfo.personId lang
  pure Success

getCurrentMerchant ::
  BeamFlow m r =>
  TokenInfo ->
  m MerchantAccessRes
getCurrentMerchant tokenInfo = do
  -- One token per person: the token names no merchant. Report the person's home
  -- merchant and its default city as the session's starting point; the frontend
  -- tracks the actually-selected merchant/city itself.
  person <- B.runInReplica $ QP.findById tokenInfo.personId >>= fromMaybeM (PersonNotFound tokenInfo.personId.getId)
  mId <- person.merchantId & fromMaybeM (InvalidRequest "Person has no home merchant")
  merchant <-
    B.runInReplica $
      QMerchant.findById mId
        >>= fromMaybeM (MerchantNotFound mId.getId)
  pure $ MerchantCityAccessReq merchant.shortId merchant.defaultOperatingCity

-- | Stopping a person must stop every credential they hold, not just session tokens. An S2S
-- api-key is a separate credential the token paths never touch, so a person-level stop also
-- disables any S2S client backed by that person (which makes every one of its keys fail
-- immediately at the verifier). No-op for people with no S2S client.
-- | Cascade an admin password reset / person delete to the service account's S2S client: one
-- conditional update keyed on personId, no prior read.
disableS2sClientForPerson :: BeamFlow m r => Id DP.Person -> m ()
disableS2sClientForPerson personId = QS2SClient.setEnabledByPersonId personId False

changePasswordByAdmin ::
  ( BeamFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  TokenInfo ->
  Id DP.Person ->
  ChangePasswordByAdminReq ->
  m APISuccess
changePasswordByAdmin tokenInfo personId req = do
  target <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  assertMayManagePerson tokenInfo target
  validateStrongPassword req.newPassword
  newHash <- getDbHash req.newPassword
  QP.updatePersonPasswordByAdmin personId newHash
  cancelResetLink personId
  recordAdminActionOnPerson DT.DashboardUserPasswordResetByAdmin tokenInfo personId
  -- An admin reset is also the remedy for a compromised account, so any session established
  -- with the old credential must die with it -- including a separate S2S api-key.
  Auth.cleanCachedTokens personId
  QReg.deleteAllByPersonId personId
  disableS2sClientForPerson personId
  pure Success

-- | SUPER_ADMIN only (DashboardAuth has no tier for it, so it is checked here). Forces the selected
-- people, or every password user, to choose a new password: their current password stays valid
-- only as the old credential for changePasswordAfterExpiry, and every session they hold is ended.
forcePasswordReset ::
  ( BeamFlow m r,
    EncFlow m r,
    CoreMetrics m,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text],
    HasFlowEnv m r '["controlCentreUrl" ::: Maybe Text],
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl]
  ) =>
  TokenInfo ->
  ForcePasswordResetReq ->
  m ForcePasswordResetRes
forcePasswordReset tokenInfo req = do
  unlessM (isSuperAdmin tokenInfo.personId) $ throwError AccessDenied
  -- A force-reset person can only set a new password through the emailed reset link, and that link
  -- needs controlCentreUrl. Without it nobody could recover, so refuse instead of locking people out.
  mbControlCentreUrl <- asks (.controlCentreUrl)
  when (isNothing mbControlCentreUrl) $
    throwError $ InvalidRequest "Force password reset needs controlCentreUrl to be configured, so people can get their reset link."
  -- Exactly one form is accepted. In particular {"resetAll": true, "personIds": []} is rejected:
  -- a client that always sends an empty list by default must not log out everyone.
  (targets, notFound) <- case (req.resetAll, req.personIds) of
    (Just True, Nothing) -> (,[]) <$> QP.findAllForcePasswordResetCandidates
    (Nothing, Just ids@(_ : _)) -> do
      let uniqueIds = nubOrd ids
      when (length uniqueIds > maxForcePasswordResetIds) $
        throwError $ InvalidRequest ("At most " <> show maxForcePasswordResetIds <> " personIds per request; use resetAll for everyone.")
      found <- QP.findAllByIds uniqueIds
      let foundIds = HS.fromList $ (.id.getId) <$> found
      pure (found, filter (not . (`HS.member` foundIds) . (.getId)) uniqueIds)
    _ -> throwError $ InvalidRequest "Pass exactly one of resetAll = true or a non-empty personIds list."
  let classify p
        | p.id == tokenInfo.personId = Left (skip p.id "Cannot force-reset your own password")
        | isNothing p.passwordHash = Left (skip p.id "No password set (OTP-only login)")
        | isNothing p.email = Left (skip p.id "No email, so the password cannot be changed after reset")
        | otherwise = Right p.id
      (skippedTargets, toReset) = partitionEithers (classify <$> targets)
  requestorMerchantId <- findRequestorMerchantId tokenInfo
  -- Chunks keep each IN (...) bounded for resetAll. Nothing here can be one DB transaction (these are
  -- KV writes, and the cache clear is Redis), so each chunk writes its audit rows before it changes
  -- anything: a failure part-way can leave audit rows for people in the failing chunk who were not
  -- reset (the request fails, and a retry is idempotent), but never a flagged or logged-out person
  -- without an audit row. Flags are set before sessions end, so nobody is logged out but unflagged.
  let resetIdSet = HS.fromList $ (.getId) <$> toReset
      toResetPeople = filter ((`HS.member` resetIdSet) . (.id.getId)) targets
  forM_ (chunksOf forcePasswordResetBatchSize toResetPeople) $ \people -> do
    let batch = (.id) <$> people
    recordAdminActionOnPeopleFor DT.DashboardUserForcePasswordReset tokenInfo requestorMerchantId batch
    QP.setForcePasswordChange batch
    -- Sessions opened with the current password must not outlive the reset. Rows are deleted
    -- before the Redis entries are cleared, so a request that misses the cache after the clear
    -- can no longer find the token in the DB and re-cache it.
    tokens <- QReg.findAllByPersonIds batch
    QReg.deleteAllByPersonIds batch
    Auth.clearTokenCache tokens
    -- A reset link requested before the force reset must not survive it.
    cancelResetLinks batch
    -- This batch is complete, so tell its people now: a later batch failing must not leave them
    -- logged out without an email. The lookups run here, inside the request, because the
    -- dashboard-database switch is local to it; only the decrypt and the driver-app calls run in
    -- the background, so a resetAll does not wait on one email each.
    emailTargets <- PasswordEmail.buildPasswordEmailTargets people
    fork "forcePasswordReset:notifyByEmail" $ forM_ emailTargets (PasswordEmail.sendPasswordEmail InternalClient.FORCE_RESET Nothing)
  logInfo $
    "Force password reset by " <> tokenInfo.personId.getId
      <> " (resetAll="
      <> show (req.resetAll == Just True)
      <> "): reset "
      <> show (length toReset)
      <> ", skipped "
      <> show (length skippedTargets + length notFound)
  pure
    ForcePasswordResetRes
      { resetCount = length toReset,
        skipped = skippedTargets <> ((`skip` "Person not found") <$> notFound)
      }
  where
    skip pid why = ForcePasswordResetSkipped {personId = pid, reason = why}

-- | Most personIds one request may name.
maxForcePasswordResetIds :: Int
maxForcePasswordResetIds = 500

-- | People reset per batch (audit rows, flags, sessions, links, emails), for personIds and resetAll alike.
forcePasswordResetBatchSize :: Int
forcePasswordResetBatchSize = 100

changeMobileNumberByAdmin ::
  (BeamFlow m r, EncFlow m r, HasFlowEnv m r '["updateRestrictedBppRoles" ::: [Text]]) =>
  TokenInfo ->
  Id DP.Person ->
  ChangeMobileNumberByAdminReq ->
  m APISuccess
changeMobileNumberByAdmin tokenInfo personId req = do
  -- Authorize before the duplicate-number probe below, which would otherwise tell any caller
  -- whether a number is registered.
  target <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  assertMayManagePerson tokenInfo target
  runRequestValidation validateChangeMobileNumberReq req
  mobileDbHash <- getDbHash req.newMobileNumber
  result <- QP.findByIdWithRoleAndCheckMobileHash personId (Just mobileDbHash)
  let (mbPersonAndRole, isDuplicateNumber) = result
  unless (null isDuplicateNumber) $ throwError (InvalidRequest "Phone already registered")
  (_person, role) <- fromMaybeM (PersonNotFound personId.getId) mbPersonAndRole
  updateRestrictedBppRoles <- asks (.updateRestrictedBppRoles)
  when (role.name `elem` updateRestrictedBppRoles) $
    throwError $ InvalidRequest $ "Cannot update phone number for role: " <> role.name
  encMobileNum <- encrypt req.newMobileNumber
  QP.updatePersonMobile personId encMobileNum
  recordAdminActionOnPerson DT.DashboardUserMobileChangeByAdmin tokenInfo personId
  pure Success

changeEnabledStatus ::
  (BeamFlow m r, EncFlow m r, HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]) =>
  TokenInfo ->
  Id DP.Person ->
  ChangeEnabledStatusReq ->
  m APISuccess
changeEnabledStatus tokenInfo personId req = do
  -- One token per person: enabling/disabling is person-scoped (the token no
  -- longer has a merchant/city dimension)
  targetPerson <- B.runInReplica $ QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  assertMayManagePerson tokenInfo targetPerson
  Auth.cleanCachedTokens personId
  QReg.updateEnabledStatusByPersonId personId req.enabled
  pure Success

changeEmailByAdmin ::
  (BeamFlow m r, EncFlow m r) =>
  TokenInfo ->
  Id DP.Person ->
  ChangeEmailByAdminReq ->
  m APISuccess
changeEmailByAdmin tokenInfo personId req = do
  -- Authorization first, and specifically before the uniqueness probe below: that probe reports
  -- whether an address is already registered, so running it for an unauthorized caller would turn
  -- this endpoint into an account-enumeration oracle over the whole person table.
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  assertMayManagePerson tokenInfo person
  runRequestValidation validateChangeEmailReq req
  let newEmail = T.toLower req.newEmail
  mbExistingPerson <- QP.findByEmail newEmail
  whenJust mbExistingPerson $ \existingPerson ->
    when (existingPerson.id /= personId) $
      throwError (InvalidRequest $ "Email already registered with another user: " <> req.newEmail)
  -- Changing an existing admin's email must not move them off an approved domain.
  role <- QRole.findById person.roleId >>= fromMaybeM (RoleDoesNotExist person.roleId.getId)
  assertAdminEmailDomainForPerson tokenInfo person role (Just newEmail)
  encEmail <- encrypt newEmail
  QP.updatePersonEmail personId encEmail
  recordAdminActionOnPerson DT.DashboardUserEmailChangeByAdmin tokenInfo personId
  pure Success

validateChangeEmailReq :: Validate ChangeEmailByAdminReq
validateChangeEmailReq ChangeEmailByAdminReq {..} =
  sequenceA_
    [validateField "newEmail" newEmail P.email]

deletePerson ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  TokenInfo ->
  Id DP.Person ->
  Maybe Text ->
  m APISuccess
deletePerson tokenInfo personId mbDeleteReason = do
  person <- B.runInReplica $ QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  assertMayManagePerson tokenInfo person
  -- Before anything is deleted: a fleet must not be left with nobody linked to it.
  AssignSync.assertNotSoleFleetHolder personId
  -- Audit log: record who deleted which user before the deletion happens
  recordAdminActionOnPerson DT.DashboardUserDelete tokenInfo personId
  -- Snapshot the user into deleted_user (tombstone) before removing them, so the
  -- deletion leaves a resolvable record (also lets orphaned granted_by ids be
  -- traced back to who was deleted).
  now <- getCurrentTime
  deletedUserId <- generateGUID
  QDeletedUser.create
    DDU.DeletedUser
      { id = Id deletedUserId,
        personId = person.id,
        firstName = person.firstName,
        lastName = person.lastName,
        roleId = person.roleId,
        emailEncrypted = person.email <&> (unEncrypted . (.encrypted)),
        deleteReason = mbDeleteReason,
        deletedBy = tokenInfo.personId,
        deletedAt = now
      }
  QAccess.deleteAllByPersonId personId
  QEntityAccess.deleteAllByPersonId personId
  Auth.cleanCachedTokens personId
  -- Drop the deleted person's cached merchant_access set so nothing authorizes past the delete.
  DashboardScope.invalidateMerchantAccess personId
  QReg.deleteAllByPersonId personId
  -- person_capability.person_id (subject) is a NOT NULL FK to person, so delete the
  -- user's own overrides before the person delete. granted_by rows (capabilities this
  -- user granted to others) are kept as history — that FK was dropped in migration
  -- 0097, so the id survives and stays resolvable via deleted_user.
  QPC.deleteAllByPersonId personId
  -- person_resource_access.person_id is likewise a NOT NULL FK to person; clear
  -- the departing user's Layer C assignments before the person delete.
  QPRA.deleteAllByPersonId personId
  -- Disable any S2S client first so no enabled machine credential is left orphaned
  -- pointing at a person row that is about to disappear.
  disableS2sClientForPerson personId
  -- person_role_assignment.person_id references person as well.
  AssignSync.removePersonAssignments personId
  QP.deletePerson personId
  pure Success

buildPerson :: (EncFlow m r) => Id SP.Person -> CreatePersonReq -> DRole.DashboardAccessType -> Id DMerchant.Merchant -> m SP.Person
buildPerson pid req dashboardAccessType merchantId = do
  now <- getCurrentTime
  mobileNumber <- encrypt req.mobileNumber
  --TODO write query to make existing email in person table to lower case
  email <- encrypt (T.toLower req.email)
  passwordHash <- getDbHash req.password
  return
    SP.Person
      { id = pid,
        firstName = req.firstName,
        lastName = req.lastName,
        roleId = req.roleId,
        email = Just email,
        mobileNumber = mobileNumber,
        mobileCountryCode = req.mobileCountryCode,
        passwordHash = Just passwordHash,
        dashboardAccessType = Just dashboardAccessType,
        dashboardType = fromMaybe DPT.DEFAULT_DASHBOARD req.dashboardType,
        receiveNotification = Nothing,
        createdAt = now,
        updatedAt = now,
        verified = Nothing,
        rejectionReason = Nothing,
        rejectedAt = Nothing,
        passwordUpdatedAt = Just now,
        forcePasswordChange = Nothing,
        forcePasswordResetViaEmail = Nothing,
        merchantId = Just merchantId,
        approvedBy = Nothing,
        rejectedBy = Nothing,
        language = Nothing,
        secretKey = Nothing,
        twoFaMode = DRole.AUTHENTICATOR_APP,
        allowMultiSession = Nothing,
        tokenNo = Nothing,
        vpa = Nothing
      }

data UpdatePersonReq = UpdatePersonReq
  { firstName :: Maybe Text,
    lastName :: Maybe Text,
    email :: Maybe Text,
    mobileNumber :: Maybe Text,
    mobileCountryCode :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data UpdateProfileReq = UpdateProfileReq
  { language :: Maybe KET.Language
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

updatePerson :: (BeamFlow m r, EncFlow m r) => Id SP.Person -> UpdatePersonReq -> m APISuccess
updatePerson personId req = do
  person <- B.runInReplica $ QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  encryptedEmail <- case req.email of
    Just email -> do
      emailExists <- B.runInReplica $ QP.findByEmail email
      when (isJust emailExists) $ throwError (InvalidRequest "Email already registered")
      res <- encrypt (T.toLower email)
      return $ Just res
    Nothing -> pure person.email
  encryptedMobileNumber <- case req.mobileNumber of
    Just mobileNumber -> do
      mobileNumberExists <- B.runInReplica $ QP.findByMobileNumber mobileNumber person.mobileCountryCode
      when (isJust mobileNumberExists) $ throwError (InvalidRequest "Phone already registered")
      encrypt mobileNumber
    Nothing -> pure person.mobileNumber
  let updatedPerson =
        person
          { SP.firstName = fromMaybe person.firstName req.firstName,
            SP.lastName = fromMaybe person.lastName req.lastName,
            SP.email = encryptedEmail,
            SP.mobileNumber = encryptedMobileNumber,
            SP.mobileCountryCode = fromMaybe person.mobileCountryCode req.mobileCountryCode
          }
  QP.updatePerson personId updatedPerson
  pure Success

data BulkUpsertPerson = BulkUpsertPerson
  { firstName :: Maybe Text,
    lastName :: Maybe Text,
    mobileNumber :: Maybe Text,
    mobileCountryCode :: Maybe Text,
    email :: Maybe Text,
    -- | Deprecated per-row role. The upload screen picks one role for the whole batch, so prefer
    -- the request-level roleId; this stays for CSVs written against the old bulkCreate contract.
    roleName :: Maybe Text,
    -- | Deprecated single-depot field, still accepted so existing CSV payloads keep working.
    entityId :: Maybe Text,
    -- | Three-state: absent leaves grants alone, [] revokes all under this merchant, non-empty replaces.
    entityIds :: Maybe [Text],
    tokenNo :: Maybe Text,
    vpa :: Maybe Text,
    -- | Parking clusters (TICKET_PLACE ids) a NEW person is limited to; written to person_resource_access in the same
    -- transaction as the person. Rejected on a row that matches an existing person (use the resource-access API for those).
    clusterIds :: Maybe [Text],
    -- | Towing agency rows only, and only through staff creation: the name of the entity created for the agency. Left out, it is the
    -- agency's own name. The entity is new, one per agency; the caller never names an existing one.
    entityName :: Maybe Text,
    -- | Staff creation only: the first password of a NEW person, who then logs in with their email and this password and is made to
    -- choose their own at the first login. Needs an email. Never shown in a log (see the Show instance).
    password :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

-- | Written by hand so the password can never reach a log through a shown request.
instance Show BulkUpsertPerson where
  show p =
    "BulkUpsertPerson {roleName = " <> show p.roleName
      <> ", clusterIds = "
      <> show p.clusterIds
      <> ", entityName = "
      <> show p.entityName
      <> ", password = "
      <> maybe "Nothing" (const "<redacted>") p.password
      <> "}"

data BulkUpsertPersonReq = BulkUpsertPersonReq
  { operatingCity :: City.City,
    roleId :: Maybe (Id DRole.Role),
    persons :: [BulkUpsertPerson]
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

data BulkUpsertPersonResp = BulkUpsertPersonResp
  { totalCount :: Int,
    createdPersonIds :: [Id DPT.Person],
    updatedPersonIds :: [Id DPT.Person]
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

-- The entity payload is the desired grant set; Nothing means the row said nothing about depots.
data PersonOp
  = InsertNewPerson DPT.Person DAccess.MerchantAccess [Id DE.Entity]
  | UpdateExistingPerson DPT.Person MerchantAccessAction (Maybe [Id DE.Entity])

data MerchantAccessAction
  = AccessCreate DAccess.MerchantAccess
  | AccessUnchanged

maxBulkPersons :: Int
maxBulkPersons = 500

nonBlank :: Text -> Maybe Text
nonBlank t = case T.strip t of
  "" -> Nothing
  s -> Just s

-- email is lowercased so storage-side hash (raw bytes) and findByEmail (lowercases before hash) agree.
sanitizeBulkPerson :: BulkUpsertPerson -> BulkUpsertPerson
sanitizeBulkPerson p =
  BulkUpsertPerson
    { firstName = p.firstName >>= nonBlank,
      lastName = p.lastName >>= nonBlank,
      mobileNumber = p.mobileNumber >>= nonBlank,
      mobileCountryCode = p.mobileCountryCode >>= nonBlank,
      email = p.email >>= nonBlank <&> T.toLower,
      roleName = p.roleName >>= nonBlank,
      entityId = p.entityId >>= nonBlank,
      entityIds = p.entityIds >>= sanitizeEntityIds,
      tokenNo = p.tokenNo >>= nonBlank,
      vpa = p.vpa >>= nonBlank,
      clusterIds = p.clusterIds >>= sanitizeEntityIds,
      entityName = p.entityName >>= nonBlank,
      -- not stripped: spaces at the ends of a password are part of it
      password = p.password >>= \pw -> if T.null pw then Nothing else Just pw
    }

-- A row whose depot cell was blank said nothing about depots; only a genuinely empty list revokes.
sanitizeEntityIds :: [Text] -> Maybe [Text]
sanitizeEntityIds ids = case nubOrd (mapMaybe nonBlank ids) of
  [] | not (null ids) -> Nothing
  cleaned -> Just cleaned

requireBulkPersonFields :: MonadFlow m => Int -> BulkUpsertPerson -> m ()
requireBulkPersonFields idx p = do
  let rowTag = "Row " <> T.pack (show idx) <> ": "
      require label = maybe (throwError (InvalidRequest $ rowTag <> label <> " is missing or blank")) (const (pure ()))
  require "mobileNumber" p.mobileNumber
  require "mobileCountryCode" p.mobileCountryCode

bulkUpsert ::
  ( BeamFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  TokenInfo ->
  ShortId DMerchant.Merchant ->
  BulkUpsertPersonReq ->
  m BulkUpsertPersonResp
bulkUpsert tokenInfo merchantShortId req = do
  let actorPersonId = tokenInfo.personId
  -- DashboardAuth only checks the session, so Layer A is enforced here as the retired special-zone dashboard tree did.
  actorPerson <- Verify.verifyAccessLevel (ApiAuth.showUserActionType DashAuth.DASHBOARD_USER_BULK_CREATE) actorPersonId
  let total = length req.persons
  when (total == 0) $
    throwError (InvalidRequest "persons array is empty")
  when (total > maxBulkPersons) $
    throwError (InvalidRequest $ "persons exceeds per-request cap of " <> T.pack (show maxBulkPersons) <> " rows; split the CSV")
  -- CSV upload wire: every field is Maybe; sanitize collapses `Just ""` -> Nothing so required-field checks work.
  personsRaw <- forM (zip [0 :: Int ..] req.persons) $ \(idx, p) -> do
    let p' = sanitizeBulkPerson p
    requireBulkPersonFields idx p'
    pure p'
  merchant <-
    QMerchant.findByShortId merchantShortId
      >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  Verify.verifyCity merchant req.operatingCity
  actorAccess <- QAccess.findByPersonIdAndMerchantId actorPersonId merchant.id
  when (null actorAccess) $
    throwError AccessDenied
  actorRole <- QRole.findById actorPerson.roleId >>= fromMaybeM (RoleDoesNotExist actorPerson.roleId.getId)
  mbBatchRole <- forM req.roleId $ \rid -> QRole.findById rid >>= fromMaybeM (RoleDoesNotExist rid.getId)
  -- Batch role lookup: one findAllByName instead of 2*N (was called both here and inside resolvePersonOp per row).
  let requestedRoleNames = HS.toList $ HS.fromList $ mapMaybe (.roleName) personsRaw
  foundRoles <- QRole.findAllByName requestedRoleNames
  let rolesByName = M.fromList [(r.name, r) | r <- foundRoles]
  -- Admin bypasses accessibleRoles gate; enumerating every assignable role doesn't scale (same policy as Roles.listV2).
  let isAdmin = actorRole.dashboardAccessType == DRole.DASHBOARD_ADMIN
      allowedRoleIds = actorRole.accessibleRoles
  rowRoles <- forM (zip [0 :: Int ..] personsRaw) $ \(idx, p) -> do
    let rowTag = "Row " <> T.pack (show idx) <> ": "
    r <- case p.roleName of
      Just rn -> M.lookup rn rolesByName & fromMaybeM (InvalidRequest $ rowTag <> "role " <> rn <> " does not exist")
      Nothing -> mbBatchRole & fromMaybeM (InvalidRequest $ rowTag <> "roleName is missing or blank and the request set no roleId")
    unless (isAdmin || r.id `elem` allowedRoleIds) $
      throwError (InvalidRequest $ rowTag <> "role " <> r.name <> " is not assignable by your account")
    pure r
  -- Same tier rule as createPerson/assignRole: only a SUPER_ADMIN hands out an admin-tier role.
  forM_ (nubOrd (map (.dashboardAccessType) rowRoles)) $ DCap.guardAdminMutation actorPersonId
  actorIsSuperAdmin <- isSuperAdmin actorPersonId
  -- A caller without admin.user.write (a city manager adding staff, an agency adding agents) may only add parking staff to what
  -- they hold themselves; see restrictStaffCreation. Admins are unchanged.
  -- Callers who already hold admin.user.write (the CSV upload today) keep their current behaviour.
  actorAccessSet <- Capability.resolveAccess actorPerson.id actorPerson.roleId
  let isStaffCreator = not isAdmin && "admin.user.write" `notElem` actorAccessSet.capabilities
  persons <-
    if not isStaffCreator
      then do
        forM_ (zip [0 :: Int ..] personsRaw) $ \(idx, p) ->
          when (isJust p.password) $
            throwError (InvalidRequest ("Row " <> T.pack (show idx) <> ": password is only for staff creation; people uploaded by an admin get their password by email"))
        forM_ (zip [0 :: Int ..] personsRaw) $ \(idx, p) ->
          when (isJust p.entityName) $
            throwError (InvalidRequest ("Row " <> T.pack (show idx) <> ": entityName is only for a towing agency added through staff creation; create entities with the entity routes"))
        pure personsRaw
      else do
        rows <- restrictStaffCreation merchant.id req.operatingCity actorPersonId (zip personsRaw rowRoles)
        forM_ rows $ \row -> forM_ row.password validateStrongPassword
        pure rows
  -- HashSet dedup: O(N) vs Data.List.nub's O(N^2).
  let phoneKeys = mapMaybe (\p -> (,) <$> p.mobileCountryCode <*> p.mobileNumber) persons
      emails = mapMaybe (.email) persons
      tokenNos = mapMaybe (.tokenNo) persons
  when (length phoneKeys /= HS.size (HS.fromList phoneKeys)) $
    throwError (InvalidRequest "Duplicate mobileCountryCode+mobileNumber within the batch")
  when (length emails /= HS.size (HS.fromList emails)) $
    throwError (InvalidRequest "Duplicate email within the batch")
  when (length tokenNos /= HS.size (HS.fromList tokenNos)) $
    throwError (InvalidRequest "Duplicate tokenNo within the batch")
  -- Encrypt before the lock: a passetto failure mid-batch would strand it until the TTL expires.
  encryptedTokenNos <- forM persons $ \p -> forM p.tokenNo encrypt
  encryptedVpas <- forM persons $ \p -> forM p.vpa encrypt
  -- Keeps validation+write in one critical section across replicas.
  let lockKey = QP.bulkUpsertLockKey merchantShortId
  gotLock <- Redis.withCrossAppRedis $ Redis.tryLockRedis lockKey QP.bulkUpsertLockTtl
  unless gotLock $
    throwError (InvalidRequest "Another bulkUpsert for this merchant is in progress; retry shortly")
  ops <-
    finally
      ( do
          now <- getCurrentTime
          conflictRows <- QP.findTokenNoConflictsForMerchant merchant.id $ mapMaybe (fmap (.hash)) encryptedTokenNos
          let conflicts = M.fromListWith (<>) [(h, [personId]) | (h, personId) <- conflictRows]
          -- Batched: resolving per row issued a findById per (row, depot), all inside the merchant lock.
          let requestedEntityIds = nubOrd $ concatMap (\p -> maybeToList p.entityId <> fromMaybe [] p.entityIds) persons
          requestedEntities <- QEntity.findAllByIds (Id <$> requestedEntityIds)
          let entityById = M.fromList [(e.id.getId, e) | e <- requestedEntities]
          builtOps0 <- forM (zip3 [0 :: Int ..] (zip persons rowRoles) (zip encryptedTokenNos encryptedVpas)) $ \(idx, (p, role), (mbTokenEnc, mbVpaEnc)) ->
            resolvePersonOp tokenInfo actorIsSuperAdmin isStaffCreator merchant role conflicts entityById req.operatingCity now idx p mbTokenEnc mbVpaEnc
          -- A new towing agency gets a new entity of its own, linked to it below with the other entity grants. This runs after every
          -- row has been checked, so a refused batch creates no entity.
          builtOps <- forM (zip builtOps0 persons) $ \(op, p) -> case (op, p.entityName) of
            (InsertNewPerson pers acc _, Just name) -> do
              entityId <- createAgencyEntity merchant.id name now
              pure (InsertNewPerson pers acc [entityId])
            _ -> pure op
          -- Held grants, loaded once: they decide which retired depots are re-sends rather than new
          -- attachments, and the sync below reuses them instead of re-querying.
          heldGrants <- QEntityAccess.findAllByPersonIdsAndMerchantId (opPersonId <$> builtOps) merchant.id
          let heldByPerson = M.fromListWith (<>) [(g.personId, [g.entityId]) | g <- heldGrants]
          assertNoNewRetiredGrants entityById heldByPerson builtOps
          forM_ (zip3 [0 :: Int ..] builtOps persons) $ \(idx, op, p) -> case (op, p.clusterIds) of
            (UpdateExistingPerson _ _ _, Just _) ->
              throwError (InvalidRequest ("Row " <> T.pack (show idx) <> ": clusterIds can only be set on a new person; use the resource-access API for an existing one"))
            _ -> pure ()
          let inserts = [(pers, acc) | InsertNewPerson pers acc _ <- builtOps]
          QP.createPersonsWithAccessAtomic inserts
          -- person_resource_access.person_id is an FK to person, so the cluster rows follow the insert. A cluster role is
          -- unrestricted without rows, which is why restrictStaffCreation insists on clusterIds for them.
          forM_ (zip builtOps persons) $ \(op, p) -> case (op, p.clusterIds) of
            (InsertNewPerson pers _ _, Just clusterIds) -> forM_ clusterIds $ \clusterId -> do
              rowId <- generateGUID
              QPRA.create
                DRS.PersonResourceAccess
                  { id = rowId,
                    personId = pers.id,
                    merchantId = merchant.id,
                    operatingCity = req.operatingCity,
                    resourceType = DRS.TICKET_PLACE,
                    resourceId = clusterId,
                    createdAt = now
                  }
            _ -> pure ()
          forM_ builtOps $ \case
            InsertNewPerson _ _ _ -> pure ()
            UpdateExistingPerson pers accAction _ -> do
              QP.updatePersonUpsertableFields pers
              case accAction of
                AccessCreate acc -> do
                  QAccess.create acc
                  -- Existing person gaining a new MOC: drop their cached merchant_access set.
                  DashboardScope.invalidateMerchantAccess pers.id
                AccessUnchanged -> pure ()
          syncEntityGrants merchant.id now heldByPerson builtOps
          AssignSync.syncPersonsAssignments (map opPersonId builtOps)
          pure builtOps
      )
      (Redis.withCrossAppRedis $ Redis.unlockRedis lockKey)
  let createdIds = [pers.id | InsertNewPerson pers _ _ <- ops]
      updatedIds = [pers.id | UpdateExistingPerson pers _ _ <- ops]
  logInfo $
    "[Person.bulkUpsert] actor=" <> actorPersonId.getId
      <> " merchant="
      <> merchantShortId.getShortId
      <> " created="
      <> T.pack (show (length createdIds))
      <> " updated="
      <> T.pack (show (length updatedIds))
  pure BulkUpsertPersonResp {totalCount = length createdIds + length updatedIds, createdPersonIds = createdIds, updatedPersonIds = updatedIds}

towingAgentRoleName, towingAgencyRoleName, parkingAreaManagerRoleName, parkingMarshalRoleName :: Text
towingAgentRoleName = "TOWING_AGENT"
towingAgencyRoleName = "TOWING_AGENCY"
parkingAreaManagerRoleName = "PARKING_AREA_MANAGER"
parkingMarshalRoleName = "PARKING_MARSHAL"

-- | The clusters a person is limited to in (merchant, city); Nothing when unrestricted (no rows, or the "*" wildcard).
clusterScopeOf :: BeamFlow m r => Id DPT.Person -> Id DMerchant.Merchant -> City.City -> m (Maybe [Text])
clusterScopeOf personId merchantId city = do
  clusters <- QPRA.findResourceIds personId merchantId city DRS.TICKET_PLACE
  pure $
    if null clusters || DRS.wildcardResourceId `elem` clusters
      then Nothing
      else Just clusters

-- | A cluster role without cluster rows sees every cluster, so the list is never empty, never the wildcard, and inside the
-- caller's own scope when they have one. Left is the message for the caller.
checkClusters :: Maybe [Text] -> [Text] -> Either Text ()
checkClusters callerScope clusters
  | null clusters = Left "clusterIds is required: without it the person would see every cluster"
  | DRS.wildcardResourceId `elem` clusters = Left "name the clusters one by one; the wildcard is for admins"
  | Just own <- callerScope, not (all (`elem` own) clusters) = Left "clusterIds must be clusters assigned to you"
  | otherwise = Right ()

-- | Whether a caller may change the clusters of this person: a cluster role (area manager, marshal, towing agency), and for a non-admin one their role manages.
canChangeClustersOf :: Bool -> [Id DRole.Role] -> DRole.Role -> Bool
canChangeClustersOf callerIsAdmin accessibleRoles target =
  target.name `elem` [parkingAreaManagerRoleName, parkingMarshalRoleName, towingAgencyRoleName]
    && (callerIsAdmin || target.id `elem` accessibleRoles)

data SetPersonClustersReq = SetPersonClustersReq
  { personId :: Id DPT.Person,
    operatingCity :: City.City,
    clusterIds :: [Text]
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

-- | Replaces the clusters of an area manager or marshal. Gated by city-operations.parking_staff.manage, and unlike the
-- admin resource-access route it only reaches roles the caller may assign (accessibleRoles) that are cluster roles.
setPersonClusters ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  TokenInfo ->
  ShortId DMerchant.Merchant ->
  SetPersonClustersReq ->
  m APISuccess
setPersonClusters tokenInfo merchantShortId req = do
  let actorId = tokenInfo.personId
  actorPerson <- Verify.verifyAccessLevel (ApiAuth.showUserActionType DashAuth.DASHBOARD_USER_SET_CLUSTERS) actorId
  merchant <- QMerchant.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  Verify.verifyCity merchant req.operatingCity
  void $ QAccess.findByPersonIdAndMerchantIdAndCity actorId merchant.id req.operatingCity >>= fromMaybeM AccessDenied
  actorRole <- QRole.findById actorPerson.roleId >>= fromMaybeM (RoleDoesNotExist actorPerson.roleId.getId)
  target <- QP.findById req.personId >>= fromMaybeM (PersonDoesNotExist req.personId.getId)
  targetRole <- QRole.findById target.roleId >>= fromMaybeM (RoleDoesNotExist target.roleId.getId)
  let isAdmin = actorRole.dashboardAccessType == DRole.DASHBOARD_ADMIN
  unless (canChangeClustersOf isAdmin actorRole.accessibleRoles targetRole) $
    throwError (InvalidRequest "You can only change the clusters of the area managers and marshals your role manages")
  void $
    QAccess.findByPersonIdAndMerchantIdAndCity target.id merchant.id req.operatingCity
      >>= fromMaybeM (InvalidRequest "That person has no access to this city")
  callerScope <- clusterScopeOf actorId merchant.id req.operatingCity
  let clusters = nubOrd req.clusterIds
  either (throwError . InvalidRequest) pure (checkClusters callerScope clusters)
  QPRA.deleteByPersonMerchantCityType target.id merchant.id req.operatingCity DRS.TICKET_PLACE
  now <- getCurrentTime
  forM_ clusters $ \clusterId -> do
    rowId <- generateGUID
    QPRA.create
      DRS.PersonResourceAccess
        { id = rowId,
          personId = target.id,
          merchantId = merchant.id,
          operatingCity = req.operatingCity,
          resourceType = DRS.TICKET_PLACE,
          resourceId = clusterId,
          createdAt = now
        }
  logInfo $ "[Person.setPersonClusters] actor=" <> actorId.getId <> " target=" <> target.id.getId <> " clusters=" <> T.pack (show clusters)
  pure Success

-- | Row rules for a caller who got into bulkUpsert through city-operations.parking_staff.manage instead of admin.user.write.
-- Roles are already limited to the caller's accessibleRoles; on top of that:
--   * only DASHBOARD_USER roles (never an admin tier),
--   * entities must be ones the caller holds themselves; a tow agent is always attached to the caller's one entity, so an agency
--     can only grow its own entity,
--   * a towing agency gets a NEW entity of its own (created in bulkUpsert, named by entityName or else by the agency's own name):
--     the row may not name an existing entity, so an entity is never shared by two agencies,
--   * a cluster role (area manager, marshal, towing agency) must come with clusterIds, see checkClusters.
-- Adding only, never updating, is enforced in resolvePersonOp (createOnly).
-- Takes what the caller holds (entity ids, cluster scope) and returns the row with its entities filled in, and for an agency the
-- name of its new entity; Left is the message.
staffRow :: [Text] -> Maybe [Text] -> BulkUpsertPerson -> DRole.Role -> Either Text BulkUpsertPerson
staffRow actorEntities actorClusterScope p role = do
  let isTowingAgent = role.name == towingAgentRoleName
      isTowingAgency = role.name == towingAgencyRoleName
      isClusterRole = role.name `elem` [parkingAreaManagerRoleName, parkingMarshalRoleName, towingAgencyRoleName]
      requested = nubOrd (maybeToList p.entityId <> fromMaybe [] p.entityIds)
      clusters = fromMaybe [] p.clusterIds
      agencyName = maybe (nonBlank (T.unwords (catMaybes [p.firstName, p.lastName]))) Just p.entityName
  unless (role.dashboardAccessType == DRole.DASHBOARD_USER) $
    Left ("role " <> role.name <> " is not assignable by your account")
  when (isTowingAgency && (isJust p.entityId || isJust p.entityIds)) $
    Left "an agency's entity is created for it: do not name an entity"
  unless (isTowingAgency || isNothing p.entityName) $
    Left "entityName is only for a towing agency"
  agencyEntityName <-
    if isTowingAgency
      then maybe (Left "an agency needs a name (firstName) or an entityName for its entity") (Right . Just) agencyName
      else Right Nothing
  unless (all (`elem` actorEntities) requested) $
    Left "you can only attach people to your own entity"
  -- An agency has one entity, and its agents always join it.
  entities <-
    if isTowingAgent
      then case actorEntities of
        [only] -> Right [only]
        [] -> Left "a tow agent must belong to an agency entity, and your account holds none"
        _ -> Left "your account holds more than one entity, so the agent's entity is ambiguous; ask an admin"
      else Right requested
  -- A person must be able to log in: with an email and the password given here, or with the token number.
  when (isJust p.password && isNothing p.email) $
    Left "a password needs an email: the person logs in with their email and password"
  when (isNothing p.password && isNothing p.tokenNo) $
    Left "give the person a way to log in: an email with a password, or a token number"
  when isClusterRole $
    checkClusters actorClusterScope clusters
  unless (isClusterRole || null clusters) $
    Left "clusterIds is only for area managers, marshals and towing agencies"
  pure p {entityId = Nothing, entityIds = if null entities then p.entityIds else Just entities, entityName = agencyEntityName}

-- | The entity of a new towing agency: a new row, named for the agency, with a short id that says it is an agency's ("TOW-" and
-- eight characters of its id) so ops can tell it from a depot in the merchant's entity list. The caller links it to the agency.
createAgencyEntity :: BeamFlow m r => Id DMerchant.Merchant -> Text -> UTCTime -> m (Id DE.Entity)
createAgencyEntity merchantId name now = do
  entityId <- generateGUID
  let shortId = ShortId ("TOW-" <> T.toUpper (T.take 8 (T.filter isAlphaNum entityId.getId)))
  mbTaken <- QEntity.findByMerchantAndShortId merchantId shortId
  whenJust mbTaken $ \_ -> throwError (InternalError ("Entity short id " <> shortId.getShortId <> " is already taken; retry"))
  QEntity.create
    DE.Entity
      { id = entityId,
        merchantId,
        entityName = name,
        entityShortId = shortId,
        deleted = False,
        createdAt = now,
        updatedAt = now
      }
  pure entityId

restrictStaffCreation ::
  BeamFlow m r =>
  Id DMerchant.Merchant ->
  City.City ->
  Id DPT.Person ->
  [(BulkUpsertPerson, DRole.Role)] ->
  m [BulkUpsertPerson]
restrictStaffCreation merchantId city actorId rows = do
  actorEntities <- map (.entityId.getId) <$> QEntityAccess.findAllByPersonIdsAndMerchantId [actorId] merchantId
  actorClusterScope <- clusterScopeOf actorId merchantId city
  forM (zip [0 :: Int ..] rows) $ \(idx, (p, role)) ->
    either (\err -> throwError (InvalidRequest ("Row " <> T.pack (show idx) <> ": " <> err))) pure $
      staffRow actorEntities actorClusterScope p role

resolvePersonOp ::
  (BeamFlow m r, EncFlow m r) =>
  TokenInfo ->
  Bool ->
  Bool ->
  DMerchant.Merchant ->
  DRole.Role ->
  M.Map DbHash [Id DPT.Person] ->
  M.Map Text DE.Entity ->
  City.City ->
  UTCTime ->
  Int ->
  BulkUpsertPerson ->
  Maybe (EncryptedHashedField 'AsEncrypted Text) ->
  Maybe (EncryptedHashedField 'AsEncrypted Text) ->
  m PersonOp
resolvePersonOp tokenInfo actorIsSuperAdmin createOnly merchant role conflicts entityById reqCity now idx p mbTokenEncrypted mbVpaEncrypted = do
  let rowTag = "Row " <> T.pack (show idx) <> ": "
      require label = fromMaybeM (InvalidRequest $ rowTag <> label <> " is missing or blank")
  mobileNumber <- require "mobileNumber" p.mobileNumber
  mobileCountryCode <- require "mobileCountryCode" p.mobileCountryCode
  -- Legacy entityId first, so it stays the primary entity behind the deprecated scalars.
  let mbRequestedEntityIds = case (p.entityId, p.entityIds) of
        (Nothing, mbIds) -> mbIds
        (Just eid, Nothing) -> Just [eid]
        -- Explicit [] is the documented revoke; a stale deprecated scalar must not resurrect the grant.
        (Just _, Just []) -> Just []
        (Just eid, Just ids) -> Just (nubOrd (eid : ids))
  mbEntityIdsTyped <- forM mbRequestedEntityIds (resolveEntities rowTag)
  -- findByMobileNumber is global; tenant check below prevents a caller from silently mutating another merchant's user.
  mbExistingByMobile <- QP.findByMobileNumber mobileNumber mobileCountryCode
  case mbExistingByMobile of
    Just existing -> do
      -- The update below rewrites role, access type and email of whoever matches, so a caller without admin rights may only add people.
      when createOnly $
        throwError (InvalidRequest (rowTag <> "mobileNumber " <> mobileNumber <> " already belongs to a dashboard user; ask an admin to change an existing account"))
      existingAccess <- QAccess.findByPersonIdAndMerchantId existing.id merchant.id
      when (null existingAccess) $
        throwError
          ( InvalidRequest $
              rowTag <> "mobileNumber " <> mobileNumber
                <> " is already registered under a different merchant"
          )
      -- An update rewrites role, email and tokenNo, so it gets assignRole's guards: never your own
      -- account, and an administrator's (admin-tier role or admin tier) only by a SUPER_ADMIN.
      when (existing.id == tokenInfo.personId) $
        throwError (InvalidRequest (rowTag <> "cannot modify your own account"))
      unless actorIsSuperAdmin $ do
        oldRole <- QRole.findById existing.roleId >>= fromMaybeM (RoleDoesNotExist existing.roleId.getId)
        targetTier <- adminTierOf existing.id
        when (isAdminTier oldRole.dashboardAccessType || targetTier /= DC.userTier) $
          throwError (InvalidRequest (rowTag <> "only a super admin can modify an administrator account"))
      whenJust p.email $ \email -> do
        mbEmailOwner <- QP.findByEmail email
        whenJust mbEmailOwner $ \owner ->
          when (owner.id /= existing.id) $
            throwError (InvalidRequest (rowTag <> "email " <> email <> " is registered to a different person"))
      whenJust mbTokenEncrypted $ \tokenEnc ->
        QP.requireTokenNoFree conflicts tokenEnc.hash (Just existing.id) rowTag
      when (isAdminTier role.dashboardAccessType) $ do
        decExisting <- decrypt existing
        assertAdminEmailDomainForPerson tokenInfo existing role (maybe decExisting.email Just p.email)
      encryptedEmail <- forM p.email encrypt
      let updated =
            existing
              { DPT.firstName = fromMaybe existing.firstName p.firstName,
                DPT.lastName = fromMaybe existing.lastName p.lastName,
                DPT.roleId = role.id,
                DPT.email = maybe existing.email Just encryptedEmail,
                DPT.dashboardAccessType = Just role.dashboardAccessType,
                DPT.tokenNo = maybe existing.tokenNo Just mbTokenEncrypted,
                DPT.vpa = maybe existing.vpa Just mbVpaEncrypted,
                DPT.verified = Just True,
                DPT.updatedAt = now
              }
      accessAction <- resolveAccessAction existing.id reqCity
      pure (UpdateExistingPerson updated accessAction mbEntityIdsTyped)
    Nothing -> do
      whenJust p.email $ \email -> do
        mbEmailOwner <- QP.findByEmail email
        whenJust mbEmailOwner $ \_ ->
          throwError (InvalidRequest (rowTag <> "email " <> email <> " is already registered"))
      assertAdminEmailDomain merchant.id role p.email
      whenJust mbTokenEncrypted $ \tokenEnc ->
        QP.requireTokenNoFree conflicts tokenEnc.hash Nothing rowTag
      personId <- generateGUID
      encryptedMobileNumber <- encrypt mobileNumber
      encryptedEmail <- forM p.email encrypt
      mbPasswordHash <- forM p.password getDbHash
      let fresh =
            DPT.Person
              { id = personId,
                firstName = fromMaybe "" p.firstName,
                lastName = fromMaybe "" p.lastName,
                roleId = role.id,
                email = encryptedEmail,
                mobileNumber = encryptedMobileNumber,
                mobileCountryCode = mobileCountryCode,
                passwordHash = mbPasswordHash,
                dashboardAccessType = Just role.dashboardAccessType,
                dashboardType = DPT.DEFAULT_DASHBOARD,
                receiveNotification = Nothing,
                createdAt = now,
                updatedAt = now,
                verified = Just True,
                rejectionReason = Nothing,
                rejectedAt = Nothing,
                passwordUpdatedAt = now <$ mbPasswordHash,
                -- an assigned password is temporary: the person is made to choose their own at the first login
                forcePasswordChange = True <$ mbPasswordHash,
                forcePasswordResetViaEmail = Nothing,
                merchantId = Just merchant.id,
                approvedBy = Nothing,
                rejectedBy = Nothing,
                language = Nothing,
                secretKey = Nothing,
                twoFaMode = DRole.AUTHENTICATOR_APP,
                allowMultiSession = Nothing,
                tokenNo = mbTokenEncrypted,
                vpa = mbVpaEncrypted
              }
      access <- buildMerchantAccess fresh.id merchant.id merchant.shortId reqCity
      pure (InsertNewPerson fresh access (fromMaybe [] mbEntityIdsTyped))
  where
    -- An unknown, foreign or retired depot must fail the row rather than be silently dropped.
    resolveEntities rowTag = mapM $ \eid -> do
      let entityIdTyped = Id eid :: Id DE.Entity
      entity <-
        M.lookup eid entityById
          & fromMaybeM (InvalidRequest (rowTag <> "entity " <> eid <> " does not exist"))
      unless (entity.merchantId == merchant.id) $
        throwError (InvalidRequest (rowTag <> "entity " <> eid <> " does not belong to merchant " <> merchant.shortId.getShortId))
      pure entityIdTyped
    -- Grant is per (person, merchant, city): a person may hold access to multiple cities on the same merchant.
    resolveAccessAction existingPersonId reqCity' = do
      mbExistingAccess <- QAccess.findByPersonIdAndMerchantIdAndCity existingPersonId merchant.id reqCity'
      case mbExistingAccess of
        Just _ -> pure AccessUnchanged
        Nothing -> do
          acc <- buildMerchantAccess existingPersonId merchant.id merchant.shortId reqCity'
          pure (AccessCreate acc)

-- Scoped to THIS merchant, and run inside the per-merchant lock so the read-modify-write cannot lose a grant.
-- A retired depot may stay on staff who already hold it (soft delete is reversible via update),
-- but must not take on anyone new.
assertNoNewRetiredGrants :: MonadFlow m => M.Map Text DE.Entity -> M.Map (Id DPT.Person) [Id DE.Entity] -> [PersonOp] -> m ()
assertNoNewRetiredGrants entityById heldByPerson ops =
  forM_ (zip [0 :: Int ..] ops) $ \(idx, op) ->
    whenJust (desiredGrants op) $ \(personId, wanted) -> do
      let held = M.findWithDefault [] personId heldByPerson
          rowTag = "Row " <> T.pack (show idx) <> ": "
      forM_ (wanted \\ held) $ \entityId ->
        whenJust (M.lookup entityId.getId entityById) $ \entity ->
          when entity.deleted $
            throwError (InvalidRequest (rowTag <> "entity " <> entityId.getId <> " is soft-deleted; cannot attach new persons to a retired depot"))

-- Nothing means the row said nothing about depots, so existing grants stand.
desiredGrants :: PersonOp -> Maybe (Id DPT.Person, [Id DE.Entity])
desiredGrants = \case
  InsertNewPerson pers _ entityIds -> Just (pers.id, entityIds)
  UpdateExistingPerson pers _ mbEntityIds -> (pers.id,) <$> mbEntityIds

opPersonId :: PersonOp -> Id DPT.Person
opPersonId = \case
  InsertNewPerson pers _ _ -> pers.id
  UpdateExistingPerson pers _ _ -> pers.id

syncEntityGrants :: BeamFlow m r => Id DMerchant.Merchant -> UTCTime -> M.Map (Id DPT.Person) [Id DE.Entity] -> [PersonOp] -> m ()
syncEntityGrants merchantId now heldByPerson ops = do
  let targets = mapMaybe desiredGrants ops
      revocations = [(personId, held' \\ desired) | (personId, desired) <- targets, let held' = M.findWithDefault [] personId heldByPerson]
  QEntityAccess.deleteManyByPersonIdAndEntityIds merchantId revocations
  forM_ targets $ \(personId, desired) -> do
    let held = M.findWithDefault [] personId heldByPerson
    forM_ (desired \\ held) $ \entityId -> do
      grantId <- generateGUID
      QEntityAccess.create DEA.EntityAccess {id = grantId, personId = personId, entityId = entityId, merchantId = merchantId, createdAt = now}
