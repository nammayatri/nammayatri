{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Cached reads of what every dashboard request reads while it is authorized ('Tools.Auth.Verify'): the caller's
-- person row and session row, their role assignments and roles, the merchant named in the URL, the endpoint's
-- capabilities and the caller's resource access. How the cache is kept right is in 'Storage.CachedQueries.AuthKeys':
-- the writes in the query modules retire entries by bumping a version, and every entry expires.
module Storage.CachedQueries.Auth
  ( findPersonById,
    findSessionByToken,
    findAllAssignmentsByPersonId,
    findRoleById,
    findAllRolesByIds,
    findMerchantByShortId,
    findAllMerchantsByIds,
    findAllCapabilitiesByEndpointId,
    findCapabilityById,
    findAllCapabilitiesByIds,
    findResourceIds,
  )
where

import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Domain.Types.Capability as DC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonRoleAssignment as DPRA
import qualified Domain.Types.RegistrationToken as DReg
import qualified Domain.Types.ResourceScope as DRS
import qualified Domain.Types.Role as DRole
import Kernel.Beam.Functions (FromTType' (..), ToTType' (..))
import Kernel.External.Encryption (DbHash (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Types.Beckn.City as City
import Kernel.Types.Id
import Storage.Beam.BeamFlow
import qualified Storage.Beam.Merchant as BeamM
import qualified Storage.Beam.Person as BeamP
import Storage.CachedQueries.AuthKeys
import qualified Storage.Queries.Capability as QCap
import qualified Storage.Queries.CapabilityEndpoint as QCE
import qualified Storage.Queries.Merchant as QM
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonResourceAccess as QPResource
import qualified Storage.Queries.PersonRoleAssignment as QPRA
import qualified Storage.Queries.RegistrationToken as QR
import qualified Storage.Queries.Role as QRole

-- | A person's row, without their secrets: the cached copy never holds the password hash or the TOTP secret, only
-- whether there is one ('withoutSecrets'). Code that needs the secret itself (a password change, a 2FA check) reads
-- the row with 'QP.findById', as it does today.
findPersonById :: BeamFlow m r => AuthVersions -> Id DP.Person -> m (Maybe DP.Person)
findPersonById versions personId = do
  let mbKey = (`personKey` personId) <$> versions.personVer
  cachedRow mbKey (fmap withoutSecrets <$> QP.findById personId) (\(row :: BeamP.Person) -> fromTType' row) (toTType' :: DP.Person -> BeamP.Person)

-- | A person with the password hash and TOTP secret blanked, keeping whether each is set: the password expiry check
-- and the 2FA enrolment checks read only that. A blank hash matches no password and a blank secret no code.
withoutSecrets :: DP.Person -> DP.Person
withoutSecrets person =
  person
    { DP.passwordHash = DbHash mempty <$ person.passwordHash,
      DP.secretKey = "" <$ person.secretKey
    }

-- | A session row, by its token, for the person the token was verified to be. A missing row (an ended session) is
-- not cached, so it is read again next time.
findSessionByToken :: BeamFlow m r => AuthVersions -> Id DP.Person -> Text -> m (Maybe DReg.RegistrationToken)
findSessionByToken versions personId token =
  cachedJust ((\version -> sessionKey version personId token) <$> versions.personVer) (QR.findByToken token)

-- | Every assignment a person has, whatever its status ('QPRA.findAllByPersonId').
findAllAssignmentsByPersonId :: BeamFlow m r => AuthVersions -> Id DP.Person -> m [DPRA.PersonRoleAssignment]
findAllAssignmentsByPersonId versions personId =
  cachedList ((`assignmentsKey` personId) <$> versions.personVer) (QPRA.findAllByPersonId personId)

findRoleById :: BeamFlow m r => AuthVersions -> Id DRole.Role -> m (Maybe DRole.Role)
findRoleById versions roleId = cachedJust ((`roleKey` roleId) <$> versions.rolesVer) (QRole.findById roleId)

-- | The roles that exist of these ids ('QRole.findAllByIds'), in one round trip (MGET); only the ones not cached are
-- read from the database, together, and cached.
findAllRolesByIds :: BeamFlow m r => AuthVersions -> [Id DRole.Role] -> m [DRole.Role]
findAllRolesByIds _ [] = pure []
findAllRolesByIds versions roleIds =
  case versions.rolesVer of
    Nothing -> QRole.findAllByIds (nub roleIds)
    Just version -> do
      let ids = nub roleIds
          keyOf = roleKey version
      found <- Map.fromList <$> Hedis.withCrossAppRedis (Hedis.mGetClusterWithKeys @DRole.Role (map keyOf ids))
      let missing = filter (\roleId -> not (Map.member (keyOf roleId) found)) ids
      fetched <- if null missing then pure [] else QRole.findAllByIds missing
      forM_ fetched $ \role -> Hedis.withCrossAppRedis $ Hedis.setExp (keyOf role.id) role cacheTtl
      pure (Map.elems found <> fetched)

-- | A merchant by its short id, as named in a request's URL.
findMerchantByShortId :: BeamFlow m r => AuthVersions -> ShortId DM.Merchant -> m (Maybe DM.Merchant)
findMerchantByShortId versions shortId = do
  let mbKey = (`merchantKey` shortId.getShortId) <$> versions.merchantsVer
  cachedRow mbKey (QM.findByShortId shortId) (\(row :: BeamM.Merchant) -> fromTType' row) (toTType' :: DM.Merchant -> BeamM.Merchant)

-- | The capability_endpoint rows of an endpoint. An endpoint with none is not cached, so one a migration adds is
-- picked up on the next request.
findAllCapabilitiesByEndpointId :: BeamFlow m r => Text -> m [DC.CapabilityEndpoint]
findAllCapabilitiesByEndpointId endpointId = do
  let key = endpointCapabilitiesKey endpointId
  Hedis.withCrossAppRedis (Hedis.safeGet key) >>= \case
    Just rows -> pure rows
    Nothing -> do
      rows <- QCE.findAllByEndpointId endpointId
      unless (null rows) $ Hedis.withCrossAppRedis $ Hedis.setExp key rows cacheTtl
      pure rows

findCapabilityById :: BeamFlow m r => Id DC.Capability -> m (Maybe DC.Capability)
findCapabilityById capabilityId = cachedJust (Just (capabilityKey capabilityId.getId)) (QCap.findById capabilityId)

-- | The resource ids a person may act on for a merchant, city and type ('QPResource.findResourceIds').
findResourceIds :: BeamFlow m r => AuthVersions -> Id DP.Person -> Id DM.Merchant -> City.City -> DRS.ResourceType -> m [Text]
findResourceIds versions personId merchantId city resourceType = do
  let mbKey = (\version -> resourceIdsKey version personId merchantId.getId (show city) (show resourceType)) <$> versions.personVer
  cachedList mbKey (QPResource.findResourceIds personId merchantId city resourceType)

-- | Merchants by id ('QM.findAllByIds'), in one round trip (MGET); the ones not cached are read together and cached.
findAllMerchantsByIds :: BeamFlow m r => AuthVersions -> [Id DM.Merchant] -> m [DM.Merchant]
findAllMerchantsByIds _ [] = pure []
findAllMerchantsByIds versions merchantIds =
  case versions.merchantsVer of
    Nothing -> QM.findAllByIds (nub merchantIds)
    Just version -> do
      let ids = nub merchantIds
          keyOf merchantId = merchantByIdKey version merchantId.getId
      rows <- Hedis.withCrossAppRedis (Hedis.mGetClusterWithKeys @BeamM.Merchant (map keyOf ids))
      cached <- catMaybes <$> mapM (fromTType' . snd) rows
      let found = map fst rows
          missing = filter (\merchantId -> keyOf merchantId `notElem` found) ids
      fetched <- if null missing then pure [] else QM.findAllByIds missing
      forM_ fetched $ \merchant -> Hedis.withCrossAppRedis $ Hedis.setExp (keyOf merchant.id) (toTType' merchant :: BeamM.Merchant) cacheTtl
      pure (cached <> fetched)

-- | Capabilities by id, in one round trip (MGET); the ones not cached are read and cached. The catalogue carries no
-- version ('capabilityKey').
findAllCapabilitiesByIds :: BeamFlow m r => [Id DC.Capability] -> m [DC.Capability]
findAllCapabilitiesByIds [] = pure []
findAllCapabilitiesByIds capabilityIds = do
  let ids = nub capabilityIds
      keyOf capabilityId = capabilityKey capabilityId.getId
  found <- Map.fromList <$> Hedis.withCrossAppRedis (Hedis.mGetClusterWithKeys @DC.Capability (map keyOf ids))
  let missing = filter (\capabilityId -> keyOf capabilityId `Map.notMember` found) ids
  fetched <- catMaybes <$> mapM QCap.findById missing
  forM_ fetched $ \capability -> Hedis.withCrossAppRedis $ Hedis.setExp (keyOf capability.id) capability cacheTtl
  pure (Map.elems found <> fetched)

-- | The cached value, else the database's, which is cached when there is one. With no key (its version could not be
-- read) the database is read and nothing is cached.
cachedJust :: (BeamFlow m r, FromJSON a, ToJSON a) => Maybe Text -> m (Maybe a) -> m (Maybe a)
cachedJust Nothing fetch = fetch
cachedJust (Just key) fetch =
  Hedis.withCrossAppRedis (Hedis.safeGet key) >>= \case
    Just value -> pure (Just value)
    Nothing -> do
      mbValue <- fetch
      whenJust mbValue $ \value -> Hedis.withCrossAppRedis $ Hedis.setExp key value cacheTtl
      pure mbValue

-- | 'cachedJust' for a row stored as its Beam row (the domain type has no JSON of its own).
cachedRow ::
  (BeamFlow m r, FromJSON row, ToJSON row) =>
  Maybe Text ->
  m (Maybe a) ->
  (row -> m (Maybe a)) ->
  (a -> row) ->
  m (Maybe a)
cachedRow Nothing fetch _ _ = fetch
cachedRow (Just key) fetch fromRow toRow =
  Hedis.withCrossAppRedis (Hedis.safeGet key) >>= \case
    Just row -> fromRow row
    Nothing -> do
      mbValue <- fetch
      whenJust mbValue $ \value -> Hedis.withCrossAppRedis $ Hedis.setExp key (toRow value) cacheTtl
      pure mbValue

-- | The cached list, else the database's, which is cached even when empty (versioned keys: a write retires it). With
-- no key the database is read and nothing is cached.
cachedList :: (BeamFlow m r, FromJSON a, ToJSON a) => Maybe Text -> m [a] -> m [a]
cachedList Nothing fetch = fetch
cachedList (Just key) fetch =
  Hedis.withCrossAppRedis (Hedis.safeGet key) >>= \case
    Just values -> pure values
    Nothing -> do
      values <- fetch
      Hedis.withCrossAppRedis $ Hedis.setExp key values cacheTtl
      pure values
