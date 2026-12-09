{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-deprecations #-}

module Storage.CachedQueries.Merchant.MerchantPushNotification
  ( create,
    findAllByMerchantOpCityId,
    findMatchingMerchantPN,
    findAllByMerchantOpCityIdInRideFlow,
    findMatchingMerchantPNByKey,
    findMatchingMerchantPNInRideFlowByKey,
    clearCache,
    clearCacheById,
  )
where

import Control.Applicative ((<|>))
import Domain.Types.MerchantOperatingCity
import Domain.Types.MerchantPushNotification
import Domain.Types.TranslationKey (PushName, lookupNames, pushNameText)
import Domain.Types.TranslationKeys (DriverPushKey)
import Domain.Types.Trip
import qualified Kernel.External.Notification as Notification
import Kernel.External.Types
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Getter (invalidateConfigInMem)
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Yudhishthira.Types as LYT
import Storage.Beam.Yudhishthira ()
import Storage.ConfigPilot.Config.MerchantPushNotification (MerchantPushNotificationDimensions (..))
import qualified Storage.Queries.MerchantPushNotification as Queries
import qualified Tools.DynamicLogic as DynamicLogic

create :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => MerchantPushNotification -> m ()
create = Queries.create

findAllByMerchantOpCityId :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> Maybe [LYT.ConfigVersionMap] -> m [MerchantPushNotification]
findAllByMerchantOpCityId id mbConfigVersionMap =
  DynamicLogic.findAllConfigs (cast id) (LYT.DRIVER_CONFIG LYT.MerchantPushNotification) mbConfigVersionMap Nothing (Queries.findAllByMerchantOpCityId id)

findMatchingMerchantPN :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> PushName -> Maybe TripCategory -> Maybe Notification.SubCategory -> Maybe Language -> Maybe [LYT.ConfigVersionMap] -> m (Maybe MerchantPushNotification)
findMatchingMerchantPN merchantOperatingCityId pushName = findMatchingMerchantPNByNames merchantOperatingCityId [pushNameText pushName]

-- | The row for the first of several names of one message: the reader's language wins over
-- English, and an earlier name over a later one. So a row under a later name in the reader's
-- language beats an English row under an earlier name. A later name is only read when an
-- earlier one has no row in the reader's language.
-- The trip category's rows are looked for under every name before the rows without a trip
-- category, so a row without one under an earlier name never hides the trip category's row
-- under a later name.
findMatchingMerchantPNByNames :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> [Text] -> Maybe TripCategory -> Maybe Notification.SubCategory -> Maybe Language -> Maybe [LYT.ConfigVersionMap] -> m (Maybe MerchantPushNotification)
findMatchingMerchantPNByNames merchantOperatingCityId messageKeys tripCategory subCategory personLanguage mbConfigVersionMap = do
  (hasRows, mbPN) <- go (rowsOf tripCategory) messageKeys False Nothing
  if hasRows || isNothing tripCategory
    then pure mbPN
    else snd <$> go (fmap (filter (isNothing . (.tripCategory))) . rowsOf Nothing) messageKeys False Nothing
  where
    go _ [] hasRows english = pure (hasRows, english)
    go rowsOfName (messageKey : rest) hasRows english = do
      pns <- rowsOfName messageKey
      case find (\pn -> Just pn.language == personLanguage && pn.fcmSubCategory == subCategory) pns of
        Just pn -> pure (True, Just pn)
        Nothing -> go rowsOfName rest (hasRows || not (null pns)) (english <|> find (\pn -> pn.language == ENGLISH && pn.fcmSubCategory == subCategory) pns)
    rowsOf category messageKey =
      getConfig
        (MerchantPushNotificationDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, key = Just messageKey, tripCategory = category})
        (Just $ findAllByMessageKeyAndTripCategory merchantOperatingCityId messageKey category mbConfigVersionMap)

findAllByMessageKeyAndTripCategory :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> Text -> Maybe TripCategory -> Maybe [LYT.ConfigVersionMap] -> m [MerchantPushNotification]
findAllByMessageKeyAndTripCategory merchantOperatingCityId messageKey tripCategory mbConfigVersionMap =
  DynamicLogic.findAllConfigsWithCacheKey
    (cast merchantOperatingCityId)
    (LYT.DRIVER_CONFIG LYT.MerchantPushNotification)
    mbConfigVersionMap
    Nothing
    (Queries.findAllByMerchantOpCityIdAndMessageKeyAndTripCategory merchantOperatingCityId messageKey tripCategory)
    (makeMerchantOpCityIdAndMessageKeyAndTripCategory merchantOperatingCityId messageKey tripCategory)

findAllByMerchantOpCityIdInRideFlow :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> [LYT.ConfigVersionMap] -> m [MerchantPushNotification]
findAllByMerchantOpCityIdInRideFlow id configVersionMap =
  findAllByMerchantOpCityId id (Just configVersionMap)

-- | 'findMatchingMerchantPN' for a code-owned key: the row under the key's own name or its
-- legacy name, the reader's language first ('findMatchingMerchantPNByNames').
findMatchingMerchantPNByKey :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> DriverPushKey -> Maybe TripCategory -> Maybe Notification.SubCategory -> Maybe Language -> Maybe [LYT.ConfigVersionMap] -> m (Maybe MerchantPushNotification)
findMatchingMerchantPNByKey merchantOperatingCityId key = findMatchingMerchantPNByNames merchantOperatingCityId (lookupNames key)

findMatchingMerchantPNInRideFlowByKey :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> DriverPushKey -> Maybe TripCategory -> Maybe Notification.SubCategory -> Maybe Language -> [LYT.ConfigVersionMap] -> m (Maybe MerchantPushNotification)
findMatchingMerchantPNInRideFlowByKey merchantOperatingCityId key tripCategory subCategory personLanguage configVersionMap =
  findMatchingMerchantPNByKey merchantOperatingCityId key tripCategory subCategory personLanguage (Just configVersionMap)

makeMerchantOpCityIdAndMessageKeyAndTripCategory :: Id MerchantOperatingCity -> Text -> Maybe TripCategory -> Text
makeMerchantOpCityIdAndMessageKeyAndTripCategory id messageKey tripCategory = "CachedQueries:MerchantPushNotification:MerchantOperatingCityId-" <> id.getId <> ":MessageKey-" <> messageKey <> ":TripCategory-" <> show tripCategory

-- Call it after any update
clearCache :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> Text -> Maybe TripCategory -> m ()
clearCache merchantOpCityId messageKey tripCategory = do
  DynamicLogic.clearConfigCacheWithPrefix
    (makeMerchantOpCityIdAndMessageKeyAndTripCategory merchantOpCityId messageKey tripCategory)
    (cast merchantOpCityId)
    (LYT.DRIVER_CONFIG LYT.MerchantPushNotification)
    Nothing
  invalidateConfigInMem LYT.MerchantPushNotification

clearCacheById :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> m ()
clearCacheById merchantOpCityId = do
  DynamicLogic.clearConfigCache
    (cast merchantOpCityId)
    (LYT.DRIVER_CONFIG LYT.MerchantPushNotification)
    Nothing
  invalidateConfigInMem LYT.MerchantPushNotification
