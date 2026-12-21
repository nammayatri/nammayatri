{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The keys and versions of the dashboard auth cache ('Storage.CachedQueries.Auth'): what every dashboard request
-- reads while it is authorized ('Tools.Auth.Verify.verifyDashboardUser'). The dashboard tables have no KV layer
-- (the kernel's KV is on for the application schemas only), so without this each of those reads is a Postgres
-- query.
--
-- Entries are never deleted one by one. Each is keyed by a version: a person's version for everything about one
-- person (their row, session rows, role assignments, resource access), one version for all roles, one for all
-- merchants. A write bumps the version after it has written the row ('bumpPersons', 'bumpRoles',
-- 'bumpMerchants'), so the next read misses and reads the database. A read that started before the write keeps the
-- version it read, so whatever it stores is under a version nobody reads any more: a stale row is never cached for
-- later requests.
--
-- The write functions of the query modules ('Storage.Queries.Person', 'RegistrationToken', 'PersonRoleAssignment',
-- 'PersonResourceAccess', 'Role', 'Merchant') bump the versions themselves, so no writer can forget to. Everything
-- lives in the Redis both applications share ('Hedis.withCrossAppRedis'): a change made on one server is seen on the
-- other at once. Every entry expires anyway ('cacheTtl'), which is what picks up rows changed outside the code (a SQL
-- script or a migration: the capability catalogue and a merchant's settings are only ever changed that way).
module Storage.CachedQueries.AuthKeys
  ( cacheTtl,
    AuthVersions (..),
    authVersions,
    personVersion,
    bumpPersons,
    rolesVersion,
    bumpRoles,
    merchantsVersion,
    bumpMerchants,
    personKey,
    sessionKey,
    assignmentsKey,
    resourceIdsKey,
    roleKey,
    merchantKey,
    merchantByIdKey,
    endpointCapabilitiesKey,
    capabilityKey,
  )
where

import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Role as DRole
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Types.TryException (TryException, withTryCatch)

cacheTtl :: Hedis.ExpirationTime
cacheTtl = 600

-- | Outlives every entry by far, so a version that expires and starts again cannot meet an entry of its old
-- numbers.
versionTtl :: Hedis.ExpirationTime
versionTtl = 2592000 -- 30 days

personVersionKey :: Id DP.Person -> Text
personVersionKey personId = "dsh:auth:ver:person:" <> personId.getId

rolesVersionKey :: Text
rolesVersionKey = "dsh:auth:ver:roles"

merchantsVersionKey :: Text
merchantsVersionKey = "dsh:auth:ver:merchants"

personVersion :: Hedis.HedisFlow m r => Id DP.Person -> m (Maybe Integer)
personVersion = readVersion . personVersionKey

rolesVersion :: Hedis.HedisFlow m r => m (Maybe Integer)
rolesVersion = readVersion rolesVersionKey

merchantsVersion :: Hedis.HedisFlow m r => m (Maybe Integer)
merchantsVersion = readVersion merchantsVersionKey

-- | The versions a request's cached reads are keyed by: read once, at the start of the request ('authVersions'), and
-- passed to every read, rather than read again by each. Nothing for one that could not be read ('readVersion').
data AuthVersions = AuthVersions
  { personVer :: Maybe Integer,
    rolesVer :: Maybe Integer,
    merchantsVer :: Maybe Integer
  }

-- | The person's, the roles' and the merchants' versions in one round trip (MGET), with the same rule as
-- 'readVersion' for one that is not there: it is created at 0 for later requests, and this request reads the
-- database for what it keys.
authVersions :: Hedis.HedisFlow m r => Id DP.Person -> m AuthVersions
authVersions personId = do
  let personKey' = personVersionKey personId
      keys = [personKey', rolesVersionKey, merchantsVersionKey]
  found <- Map.fromList <$> Hedis.withCrossAppRedis (Hedis.mGetClusterWithKeys @Integer keys)
  forM_ (filter (`Map.notMember` found) keys) $ \key ->
    void . withTryCatch "authCacheVersionInit" . Hedis.withCrossAppRedis $ Hedis.setNxExpire key versionTtl (0 :: Integer)
  pure
    AuthVersions
      { personVer = Map.lookup personKey' found,
        rolesVer = Map.lookup rolesVersionKey found,
        merchantsVer = Map.lookup merchantsVersionKey found
      }

-- | The current version, or Nothing when it cannot be told, and then the read goes to the database and nothing is
-- cached. A version is never assumed: Redis answers a failed read the same as a missing key, and taking either for 0
-- would read the entries of version 0 (the real ones of a person never bumped) after a revoke whose bump the failed
-- read missed. So a missing version is created at 0, without overwriting one that is there, for the requests after
-- this one; while Redis fails, that write fails too, and every read keeps going to the database.
readVersion :: Hedis.HedisFlow m r => Text -> m (Maybe Integer)
readVersion key =
  Hedis.withCrossAppRedis (Hedis.safeGet key) >>= \case
    Just version -> pure (Just version)
    Nothing -> do
      void . withTryCatch "authCacheVersionInit" . Hedis.withCrossAppRedis $ Hedis.setNxExpire key versionTtl (0 :: Integer)
      pure Nothing

-- | Call after writing the rows: everything cached about these people is retired.
bumpPersons :: (Hedis.HedisFlow m r, TryException m) => [Id DP.Person] -> m ()
bumpPersons personIds = forM_ (nub personIds) $ bump . personVersionKey

-- | Call after writing a role: every cached role is retired.
bumpRoles :: (Hedis.HedisFlow m r, TryException m) => m ()
bumpRoles = bump rolesVersionKey

-- | Call after writing a merchant: every cached merchant is retired.
bumpMerchants :: (Hedis.HedisFlow m r, TryException m) => m ()
bumpMerchants = bump merchantsVersionKey

bump :: (Hedis.HedisFlow m r, TryException m) => Text -> m ()
bump key = Hedis.withCrossAppRedis $ do
  void $ Hedis.incr Hedis.StrictCounter key
  Hedis.expire key versionTtl

personPrefix :: Integer -> Id DP.Person -> Text
personPrefix version personId = "dsh:auth:v" <> show version <> ":" <> personId.getId

personKey :: Integer -> Id DP.Person -> Text
personKey version personId = personPrefix version personId <> ":person"

sessionKey :: Integer -> Id DP.Person -> Text -> Text
sessionKey version personId token = personPrefix version personId <> ":session:" <> token

assignmentsKey :: Integer -> Id DP.Person -> Text
assignmentsKey version personId = personPrefix version personId <> ":assignments"

-- | The person's allowed resource ids of one type in one merchant and city.
resourceIdsKey :: Integer -> Id DP.Person -> Text -> Text -> Text -> Text
resourceIdsKey version personId merchantId city resourceType =
  personPrefix version personId <> ":resources:" <> merchantId <> ":" <> city <> ":" <> resourceType

roleKey :: Integer -> Id DRole.Role -> Text
roleKey version roleId = "dsh:auth:roles:v" <> show version <> ":" <> roleId.getId

merchantKey :: Integer -> Text -> Text
merchantKey version shortId = "dsh:auth:merchants:v" <> show version <> ":" <> shortId

-- | A merchant by its id, for reads that name merchants by id (the login tree's session check).
merchantByIdKey :: Integer -> Text -> Text
merchantByIdKey version merchantId = "dsh:auth:merchants:v" <> show version <> ":id:" <> merchantId

-- | The capability catalogue is changed by migrations only, so these keys carry no version: they expire.
endpointCapabilitiesKey :: Text -> Text
endpointCapabilitiesKey endpointId = "dsh:auth:endpoint:" <> endpointId

capabilityKey :: Text -> Text
capabilityKey capabilityId = "dsh:auth:capability:" <> capabilityId
