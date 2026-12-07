{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | A city's NY-fleet drivers (an "NYOwned" entry in person.driver_tag) as one Redis set, so the corporate-shuttle
-- allocator need not scan person for the tag on every batch. Every tag change goes through
-- Storage.Queries.PersonExtra.updateDriverTag, which adds or removes the driver here. The set also holds a marker
-- member, so a built set with no drivers is told apart from a missing one; the set and the marker expire together once
-- a day, and the next read scans person once and fills the set again (this also picks up tags changed straight in SQL).
-- Membership only means "has an NYOwned tag entry": the reader checks the tag's value, expiry and the driver's city
-- on the live row and drops members that no longer match.
module Storage.CachedQueries.NyOwnedDrivers
  ( nyOwnedTag,
    hasNyOwnedTag,
    getCityMembers,
    fillCity,
    syncDriver,
    dropMembers,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import qualified Lib.Yudhishthira.Types as LYT

-- | The driver tag of the NY-owned fleet ("NYOwned#true" on person.driver_tag).
nyOwnedTag :: Text
nyOwnedTag = "NYOwned"

-- | Whether the tags have an NYOwned entry ("NYOwned", "NYOwned#<value>" or "NYOwned#<value>#<expiry>"), whatever
-- its value or expiry.
hasNyOwnedTag :: Maybe [LYT.TagNameValueExpiry] -> Bool
hasNyOwnedTag = any ((== nyOwnedTag) . T.takeWhile (/= '#') . (.getTagNameValueExpiry)) . fromMaybe []

cityKey :: Id DMOC.MerchantOperatingCity -> Text
cityKey cityId = "CachedQueries:NyOwnedDrivers:v1:" <> cityId.getId

-- | Not a driver id (ids have no '#').
builtMarker :: Text
builtMarker = "#built"

rebuildAfterSeconds :: Redis.ExpirationTime
rebuildAfterSeconds = 24 * 60 * 60

-- | The city's members, or Nothing when the set has not been filled (or has expired): the caller then scans person
-- and calls 'fillCity'.
getCityMembers :: Redis.HedisFlow m r => Id DMOC.MerchantOperatingCity -> m (Maybe [Id DP.Person])
getCityMembers cityId = do
  members :: [Text] <- Redis.sMembers (cityKey cityId)
  pure $
    if builtMarker `elem` members
      then Just [Id member | member <- members, member /= builtMarker]
      else Nothing

-- | Adds the scanned drivers and the marker and restarts the day. Adding (not replacing) keeps a driver tagged while
-- the scan ran; a member whose tag went away is dropped by the reader.
fillCity :: Redis.HedisFlow m r => Id DMOC.MerchantOperatingCity -> [Id DP.Person] -> m ()
fillCity cityId driverIds = Redis.sAddExp (cityKey cityId) (builtMarker : map getId driverIds) rebuildAfterSeconds

-- | On a tag change: in the set if the new tags have NYOwned, out of it if only the old ones had. A driver with neither
-- costs nothing. Adding to a missing set leaves it without the marker, so the next read still fills it in full.
syncDriver :: Redis.HedisFlow m r => Id DMOC.MerchantOperatingCity -> Id DP.Person -> Maybe [LYT.TagNameValueExpiry] -> Maybe [LYT.TagNameValueExpiry] -> m ()
syncDriver cityId driverId oldTags newTags
  | hasNyOwnedTag newTags = Redis.sAdd (cityKey cityId) [driverId.getId]
  | hasNyOwnedTag oldTags = dropMembers cityId [driverId]
  | otherwise = pure ()

dropMembers :: Redis.HedisFlow m r => Id DMOC.MerchantOperatingCity -> [Id DP.Person] -> m ()
dropMembers cityId driverIds = unless (null driverIds) $ void $ Redis.srem (cityKey cityId) (map getId driverIds)
