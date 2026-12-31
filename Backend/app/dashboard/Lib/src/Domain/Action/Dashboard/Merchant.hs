{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Merchant where

import Dashboard.Common
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.AssignmentSync as AssignSync
import qualified Domain.Action.Dashboard.Person as DPerson
import qualified Domain.Types.FleetScopeMode as DFSM
import Domain.Types.Merchant
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantAccess as Fields
import qualified Domain.Types.Person.API as AP
import qualified Domain.Types.Person.Type as SP
import qualified Domain.Types.Role as DRole
import qualified Domain.Types.ServerName as DTServer
import Kernel.External.Encryption (decrypt, encrypt, getDbHash)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.APISuccess (APISuccess (..))
import qualified Kernel.Types.Beckn.City as City
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.BeamFlow
import qualified Storage.Queries.Merchant as QMerchant
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.MerchantAccess as QMerchantAccess
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Role as QRole
import Tools.Auth.Dashboard
import Tools.Error

data CreateMerchantWithAdminReq = CreateMerchantWithAdminReq
  { shortId :: Text,
    defaultOperatingCity :: City.City,
    supportedOperatingCities :: [City.City],
    domain :: Text,
    website :: Text,
    adminEmail :: Text,
    adminPassword :: Text,
    adminFirstName :: Text,
    adminLastName :: Text,
    adminMobileCountryCode :: Text,
    adminMobileNumber :: Text,
    dashboardType :: Maybe SP.DashboardType
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data CreateMerchantReq = CreateMerchantReq
  { shortId :: Text,
    defaultOperatingCity :: City.City,
    supportedOperatingCities :: [City.City],
    domain :: Text,
    website :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ListMerchantResp = ListMerchantResp
  { list :: [DMerchant.MerchantAPIEntity],
    summary :: Summary
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ChangeMerchantEnableStateReq = ChangeMerchantEnableStateReq
  { enable :: Bool,
    merchantShortId :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

createMerchantWithAdmin ::
  (BeamFlow m r, EncFlow m r, HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]]) =>
  TokenInfo ->
  CreateMerchantWithAdminReq ->
  m AP.PersonAPIEntity
createMerchantWithAdmin _tokenInfo req = do
  let shortId = ShortId req.shortId :: ShortId DMerchant.Merchant
  mbExistingMerchant <- QMerchant.findByShortId shortId
  whenJust mbExistingMerchant $ \_ -> throwError (MerchantAlreadyExist req.shortId)
  unlessM (isNothing <$> QP.findByEmail req.adminEmail) $ throwError (InvalidRequest "Email already registered")
  unlessM (isNothing <$> QP.findByMobileNumber req.adminMobileNumber req.adminMobileCountryCode) $ throwError (InvalidRequest "Phone already registered")
  DPerson.validateStrongPassword req.adminPassword
  role <- QRole.findByName "MERCHANT_ADMIN" >>= fromMaybeM (RoleDoesNotExist "MERCHANT_ADMIN")
  -- Merchant first: the admin being created belongs to the merchant being created, not to the
  -- caller's merchant, so person.merchantId needs the new merchant's id.
  merchant <- buildMerchant CreateMerchantReq {shortId = req.shortId, defaultOperatingCity = req.defaultOperatingCity, supportedOperatingCities = req.supportedOperatingCities, domain = req.domain, website = req.website}
  person <- buildPersonCreateReq req role merchant.id
  decPerson <- decrypt person
  -- Insert order follows the reference: person.merchantId carries a foreign key onto merchant.id
  -- (ddl-migrations/*/[0097|0074|0012]-add-merchant-id-to-person.sql), so creating the person first
  -- fails the constraint.
  QMerchant.create merchant
  QP.create person
  -- The new admin's access row is for the merchant being created, at that
  -- merchant's own default operating city (the token no longer carries a city).
  merchantAccess <- DPerson.buildMerchantAccess person.id merchant.id merchant.shortId merchant.defaultOperatingCity
  QAccess.create merchantAccess
  AssignSync.syncPersonAssignments person.id
  pure $ AP.makePersonAPIEntity decPerson role [merchant.shortId] (Just [AP.AvailableCitiesForMerchant {merchantShortId = merchant.shortId, operatingCity = [req.defaultOperatingCity]}]) [] Nothing

createMerchant ::
  (BeamFlow m r, EncFlow m r) =>
  TokenInfo ->
  CreateMerchantReq ->
  m DMerchant.MerchantAPIEntity
createMerchant _ req = do
  let shortId = ShortId req.shortId :: ShortId DMerchant.Merchant
  mbExistingMerchant <- QMerchant.findByShortId shortId
  whenJust mbExistingMerchant $ \_ -> throwError (MerchantAlreadyExist req.shortId)
  merchant <- buildMerchant req
  decMerchant <- decrypt merchant
  QMerchant.create merchant
  pure $ DMerchant.mkMerchantAPIEntity decMerchant []

buildMerchant ::
  (BeamFlow m r, EncFlow m r) =>
  CreateMerchantReq ->
  m DMerchant.Merchant
buildMerchant req = do
  uid <- generateGUID
  now <- getCurrentTime
  authToken <- generateGUID
  encryptedAuthToken <- encrypt authToken
  pure
    DMerchant.Merchant
      { id = uid,
        shortId = ShortId req.shortId :: ShortId DMerchant.Merchant,
        serverNames = [],
        defaultOperatingCity = req.defaultOperatingCity,
        supportedOperatingCities = req.supportedOperatingCities,
        domain = Just req.domain,
        website = Just req.website,
        authToken = Just encryptedAuthToken,
        enabled = Just True,
        createdAt = now,
        requireAdminApprovalForFleetOnboarding = Just False,
        verifyFleetWhileLogin = Just True,
        hasFleetMemberHierarchy = Just True,
        isStrongNameCheckRequired = Just True,
        singleActiveSessionOnly = Just False,
        trackLoginLogoutForRoles = [],
        adminEmailDomains = [],
        fleetScopeMode = DFSM.OFF,
        passwordPolicy = Nothing
      }

changeMerchantEnableState ::
  (BeamFlow m r, EncFlow m r, HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]) =>
  TokenInfo ->
  ChangeMerchantEnableStateReq ->
  m APISuccess
changeMerchantEnableState _tokenInfo req = do
  let shortId = ShortId req.merchantShortId :: ShortId DMerchant.Merchant
  merchant <- QMerchant.findByShortId shortId >>= fromMaybeM (MerchantNotFound req.merchantShortId)
  when (merchant.enabled == Just req.enable) $ throwError (InvalidRequest "Merchant already in the requested state")
  -- One token per person: tokens are identity-only, so there is no per-merchant
  -- session token to drop here. Login already gates on merchant.enabled, and
  -- per-request access is governed by merchant_access.
  QMerchant.updateEnableStatus merchant.shortId req.enable
  pure Success

listMerchants ::
  (BeamFlow m r, EncFlow m r) =>
  TokenInfo ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  m ListMerchantResp
listMerchants _ mbLimit mbOffset mbShortId = do
  let limit = fromMaybe 10 mbLimit
  let offset = fromMaybe 0 mbOffset
  merchantList <- case mbShortId of
    Just shortId -> do
      merchant <-
        QMerchant.findByShortId
          (ShortId shortId)
      case merchant of
        Just m -> pure [m]
        Nothing -> pure []
    Nothing -> QMerchant.findAllMerchants' limit offset
  list <-
    forM merchantList $ \merchant -> do
      decryptedMerchant <- decrypt merchant
      allMerchantUsers <- QMerchantAccess.findAllUserAccountForMerchant decryptedMerchant.id
      let personIds = map (\x -> x.personId) allMerchantUsers
      allPersons <- QP.findAllByIds personIds
      decryptedPersons <- mapM (\person -> decrypt person) allPersons
      let emailList = map (\person -> (fromMaybe person.mobileNumber person.email, person.id.getId)) decryptedPersons
      pure $ DMerchant.mkMerchantAPIEntity decryptedMerchant emailList
  pure ListMerchantResp {list = list, summary = Summary {totalCount = 10000, count = length list}}

createUserForMerchant ::
  (BeamFlow m r, EncFlow m r, CoreMetrics m, MonadMask m, Redis.HedisFlow m r, HasFlowEnv m r '["controlCentreUrl" ::: Maybe Text], HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]], HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], HasFlowEnv m r '["merchantUserAccountNumber" ::: Int]) =>
  TokenInfo ->
  DPerson.CreatePersonReq ->
  m DPerson.CreatePersonRes
createUserForMerchant tokenInfo req = do
  -- One token per person: the target merchant/city comes from the request, not a
  -- session merchant. createPerson enforces the caller's access to it.
  merchant <- QMerchant.findByShortId req.merchantId >>= fromMaybeM (MerchantNotFound req.merchantId.getShortId)
  merchantAssociatedAccount <- QMerchantAccess.findAllUserAccountForMerchant merchant.id
  merchantUserAccountLimit <- asks (.merchantUserAccountNumber)
  when (length merchantAssociatedAccount >= merchantUserAccountLimit) $ throwError (MerchantAccountLimitExceeded (merchant.shortId.getShortId))
  personEntity <- DPerson.createPerson tokenInfo req
  _ <- DPerson.assignMerchantCityAccess tokenInfo personEntity.person.id DPerson.MerchantCityAccessReq {operatingCity = req.operatingCity, merchantId = merchant.shortId}
  pure personEntity

buildPersonCreateReq :: (BeamFlow m r, EncFlow m r) => CreateMerchantWithAdminReq -> DRole.Role -> Id DMerchant.Merchant -> m SP.Person
buildPersonCreateReq req role merchantId = do
  pid <- generateGUID
  now <- getCurrentTime
  mobileNumber <- encrypt req.adminMobileNumber
  email <- encrypt (T.toLower req.adminEmail)
  passwordHash <- getDbHash req.adminPassword
  return
    SP.Person
      { id = pid,
        firstName = req.adminFirstName,
        lastName = req.adminLastName,
        email = Just email,
        passwordHash = Just passwordHash,
        mobileCountryCode = req.adminMobileCountryCode,
        mobileNumber = mobileNumber,
        roleId = role.id,
        dashboardAccessType = Just role.dashboardAccessType,
        verified = Nothing,
        receiveNotification = Nothing,
        createdAt = now,
        updatedAt = now,
        rejectionReason = Nothing,
        rejectedAt = Nothing,
        dashboardType = fromMaybe SP.DEFAULT_DASHBOARD req.dashboardType,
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
