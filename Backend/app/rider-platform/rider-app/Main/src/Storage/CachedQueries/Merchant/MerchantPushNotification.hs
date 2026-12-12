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
    createMany,
    findAllByMerchantOpCityId,
    findMatchingMerchantPN,
    findMatchingMerchantPNInRideFlow,
    findMatchingMerchantPNByNames,
    findMatchingMerchantPNByKey,
    findMatchingMerchantPNInRideFlowByKey,
    findAllByMerchantOpCityIdInRideFlow,
    clearCache,
    updateByPrimaryKey,
  )
where

import Control.Applicative ((<|>))
import Data.List (nub)
import Domain.Types.MerchantOperatingCity
import Domain.Types.MerchantPushNotification
import Domain.Types.TranslationKey (PushName, pushNameText, pushNames)
import Domain.Types.TranslationKeys (RiderPushKey)
import Domain.Types.Trip
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.Types as DLanguage
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Getter (invalidateConfigInMem)
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Yudhishthira.Types as LYT
import Storage.Beam.Yudhishthira ()
import Storage.ConfigPilot.Config.MerchantPushNotification (MerchantPushNotificationDimensions (..))
import qualified Storage.Queries.MerchantPushNotification as Queries

create :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => MerchantPushNotification -> m ()
create val = do
  Queries.create val
  clearCache val.merchantOperatingCityId val.key val.tripCategory

createMany :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [MerchantPushNotification] -> m ()
createMany vals = do
  Queries.createMany vals
  forM_ (nub $ map (\val -> (val.merchantOperatingCityId, val.key, val.tripCategory)) vals) $ \(merchantOpCityId, messageKey, tripCategory) ->
    Hedis.runInMultiCloudRedisWrite $ Hedis.del (makeMerchantOpCityIdAndMessageKeyAndTripCategory merchantOpCityId messageKey tripCategory)
  forM_ (nub $ map (.merchantOperatingCityId) vals) $ \merchantOpCityId ->
    Hedis.runInMultiCloudRedisWrite $ Hedis.del (makeMerchantOpCityIdAllKey merchantOpCityId)
  unless (null vals) $ invalidateConfigInMem LYT.MerchantPushNotificationRider

findAllByMerchantOpCityId :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> Maybe [LYT.ConfigVersionMap] -> m [MerchantPushNotification]
findAllByMerchantOpCityId id _mbConfigVersionMap =
  Hedis.safeGet (makeMerchantOpCityIdAllKey id) >>= \case
    Just configs -> return configs
    Nothing -> cacheAllMerchantPNs id /=<< Queries.findAllByMerchantOpCityId id

findMatchingMerchantPN :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> PushName -> Maybe TripCategory -> Maybe Notification.SubCategory -> Maybe DLanguage.Language -> Maybe [LYT.ConfigVersionMap] -> m (Maybe MerchantPushNotification)
findMatchingMerchantPN merchantOperatingCityId pushName = findMatchingMerchantPNByNames merchantOperatingCityId [pushName]

-- | The row for the first of several names of one message: the reader's language wins over
-- English, and an earlier name over a later one. So a row under a later name in the reader's
-- language beats an English row under an earlier name. A later name is only read when an
-- earlier one has no row in the reader's language.
-- The trip category's rows are looked for under every name before the rows without a trip
-- category, so a row without one under an earlier name never hides the trip category's row
-- under a later name.
findMatchingMerchantPNByNames :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> [PushName] -> Maybe TripCategory -> Maybe Notification.SubCategory -> Maybe DLanguage.Language -> Maybe [LYT.ConfigVersionMap] -> m (Maybe MerchantPushNotification)
findMatchingMerchantPNByNames merchantOperatingCityId names tripCategory subCategory personLanguage _mbConfigVersionMap = do
  let messageKeys = map pushNameText names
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
        Nothing -> go rowsOfName rest (hasRows || not (null pns)) (english <|> find (\pn -> pn.language == DLanguage.ENGLISH && pn.fcmSubCategory == subCategory) pns)
    rowsOf category messageKey =
      getConfig
        (MerchantPushNotificationDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, key = Just messageKey, tripCategory = category})
        (Just $ findAllByMessageKeyAndTripCategory merchantOperatingCityId messageKey category)

-- | 'findMatchingMerchantPN' for a code-owned key: the row under the key's own name or its
-- legacy name, the reader's language first ('findMatchingMerchantPNByNames').
findMatchingMerchantPNByKey :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> RiderPushKey -> Maybe TripCategory -> Maybe Notification.SubCategory -> Maybe DLanguage.Language -> Maybe [LYT.ConfigVersionMap] -> m (Maybe MerchantPushNotification)
findMatchingMerchantPNByKey merchantOperatingCityId key = findMatchingMerchantPNByNames merchantOperatingCityId (pushNames key)

findMatchingMerchantPNInRideFlowByKey :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> RiderPushKey -> Maybe TripCategory -> Maybe Notification.SubCategory -> Maybe DLanguage.Language -> [LYT.ConfigVersionMap] -> m (Maybe MerchantPushNotification)
findMatchingMerchantPNInRideFlowByKey merchantOperatingCityId key tripCategory subCategory personLanguage configVersionMap =
  findMatchingMerchantPNByKey merchantOperatingCityId key tripCategory subCategory personLanguage (Just configVersionMap)

findAllByMessageKeyAndTripCategory :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> Text -> Maybe TripCategory -> m [MerchantPushNotification]
findAllByMessageKeyAndTripCategory merchantOperatingCityId messageKey tripCategory =
  Hedis.safeGet (makeMerchantOpCityIdAndMessageKeyAndTripCategory merchantOperatingCityId messageKey tripCategory) >>= \case
    Just configs -> return configs
    Nothing ->
      cacheMerchantPNsByKey merchantOperatingCityId messageKey tripCategory
        /=<< Queries.findAllByMerchantOpCityAndMessageKeyAndTripCategory merchantOperatingCityId messageKey tripCategory

findMatchingMerchantPNInRideFlow :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> PushName -> Maybe TripCategory -> Maybe Notification.SubCategory -> Maybe DLanguage.Language -> [LYT.ConfigVersionMap] -> m (Maybe MerchantPushNotification)
findMatchingMerchantPNInRideFlow merchantOperatingCityId pushName tripCategory subCategory personLanguage configVersionMap =
  findMatchingMerchantPN merchantOperatingCityId pushName tripCategory subCategory personLanguage (Just configVersionMap)

findAllByMerchantOpCityIdInRideFlow :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> [LYT.ConfigVersionMap] -> m [MerchantPushNotification]
findAllByMerchantOpCityIdInRideFlow id configVersionMap =
  findAllByMerchantOpCityId id (Just configVersionMap)

cacheAllMerchantPNs :: (CacheFlow m r) => Id MerchantOperatingCity -> [MerchantPushNotification] -> m ()
cacheAllMerchantPNs cityId configs = do
  expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
  Hedis.setExp (makeMerchantOpCityIdAllKey cityId) configs expTime

cacheMerchantPNsByKey :: (CacheFlow m r) => Id MerchantOperatingCity -> Text -> Maybe TripCategory -> [MerchantPushNotification] -> m ()
cacheMerchantPNsByKey cityId messageKey tripCategory configs = do
  expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
  Hedis.setExp (makeMerchantOpCityIdAndMessageKeyAndTripCategory cityId messageKey tripCategory) configs expTime

makeMerchantOpCityIdAllKey :: Id MerchantOperatingCity -> Text
makeMerchantOpCityIdAllKey id = "CachedQueries:MerchantPushNotification:MerchantOperatingCityId-" <> id.getId <> "-all"

makeMerchantOpCityIdAndMessageKeyAndTripCategory :: Id MerchantOperatingCity -> Text -> Maybe TripCategory -> Text
makeMerchantOpCityIdAndMessageKeyAndTripCategory id messageKey tripCategory = "CachedQueries:MerchantPushNotification:MerchantOperatingCityId-" <> id.getId <> ":MessageKey-" <> messageKey <> ":TripCategory-" <> show tripCategory

clearCache :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> Text -> Maybe TripCategory -> m ()
clearCache merchantOpCityId messageKey tripCategory = do
  Hedis.runInMultiCloudRedisWrite $ Hedis.del (makeMerchantOpCityIdAndMessageKeyAndTripCategory merchantOpCityId messageKey tripCategory)
  Hedis.runInMultiCloudRedisWrite $ Hedis.del (makeMerchantOpCityIdAllKey merchantOpCityId)
  invalidateConfigInMem LYT.MerchantPushNotificationRider

updateByPrimaryKey :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => MerchantPushNotification -> m ()
updateByPrimaryKey cfg = do
  Queries.updateByPrimaryKey cfg
  clearCache cfg.merchantOperatingCityId cfg.key cfg.tripCategory
