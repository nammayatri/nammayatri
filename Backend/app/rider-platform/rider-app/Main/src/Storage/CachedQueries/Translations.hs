-- | The readers of the @translations@ table.
--
-- 'findTextByKey' reads one key and returns a 'KeyText'. The caller takes what it needs from it:
--
-- * an API field: @translatedTextWithFallback english \<$> findTextByKey city language key@
-- * an optional API field: @optionalTranslatedText fallback \<$> findTextByKey city language key@
-- * any other text, or to act on a key with no row: @storedText \<$> findTextByKey city language key@
--
-- 'findTextByKeyInTable' is for the WhatsApp bot only.
--
-- A name a config row holds or builds is read as @Untyped_Key name@.
module Storage.CachedQueries.Translations (findTextByKey, findTextByKeyInTable, clearCache) where

import Control.Applicative ((<|>))
import qualified Data.Text
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantOperatingCity as DMerchantOperatingCity
import Domain.Types.TranslationKey (KeyText, keyName, lookupNames, mkKeyText)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import qualified Domain.Types.Translations
import qualified Kernel.External.Types as Lang
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Storage.InMem as IM
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.Translation (TranslationDimensions (..))
import qualified Storage.Queries.Translations as Queries

findByMerchantOpCityIdMessageKeyLanguage ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> Data.Text.Text -> Lang.Language -> m (Kernel.Prelude.Maybe Domain.Types.Translations.Translations))
findByMerchantOpCityIdMessageKeyLanguage merchantOperatingCityId messageKey language = do
  let citySpecificKey = makeKey messageKey language (Just $ Kernel.Types.Id.getId merchantOperatingCityId)
      globalKey = makeKey messageKey language Nothing
  Hedis.safeGet citySpecificKey >>= \case
    Just cached -> pure (Just cached)
    Nothing ->
      Hedis.safeGet globalKey >>= \case
        Just cached -> pure (Just cached)
        Nothing -> do
          result <- Queries.findByMerchantOpCityIdMessageKeyLanguage merchantOperatingCityId messageKey language
          whenJust result $ \dataToBeCached -> do
            expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
            let cacheKey = makeKey messageKey language (Kernel.Types.Id.getId <$> dataToBeCached.merchantOperatingCityId)
            Hedis.setExp cacheKey dataToBeCached expTime
          pure result

makeKey :: Text -> Lang.Language -> Maybe Text -> Text
makeKey messageKey language mbCityId =
  "CachedQueries:Translations:"
    <> ":MessageKey-"
    <> show messageKey
    <> ":Language-"
    <> show language
    <> ":City-"
    <> fromMaybe "" mbCityId

-- | Drops the cached rows of a key in a language, the city's and the shared one, on every pod.
clearCache :: (CacheFlow m r, MonadFlow m) => Id DMerchantOperatingCity.MerchantOperatingCity -> Text -> Lang.Language -> m ()
clearCache cityId messageKey language = do
  Hedis.runInMultiCloudRedisWrite $ mapM_ (Hedis.del . makeKey messageKey language) [Just cityId.getId, Nothing]
  IM.refreshInMem (Data.Text.intercalate ":" ["Translations", cityId.getId, messageKey])

findByMerchantOpCityIdMessageKeyLanguageWithInMemcache :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMerchantOperatingCity.MerchantOperatingCity -> Text -> Lang.Language -> m (Maybe Domain.Types.Translations.Translations)
findByMerchantOpCityIdMessageKeyLanguageWithInMemcache moid messageKey language = do
  IM.withInMemCache ["Translations", moid.getId, messageKey, show language] 3600 $ do
    findByMerchantOpCityIdMessageKeyLanguage moid messageKey language

-- | Reads one key. A reader with no language reads English.
--
-- * Names: the key's own name, then its legacy name. The legacy name is read only when the own
--   name has no row in the reader's language.
-- * Rows: each name is read once through config pilot: the city's row, then the shared one, and
--   the English row when the language has none (see "Storage.ConfigPilot.Config.Translation").
-- * Untyped key: its one stored name, read by 'findRowByName'.
findTextByKey :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMerchantOperatingCity.MerchantOperatingCity -> Maybe Lang.Language -> RiderTranslationKey -> m KeyText
findTextByKey cityId mbLanguage key = go (lookupNames key) Nothing
  where
    language = fromMaybe Lang.ENGLISH mbLanguage
    go [] english = pure (mkKeyText Nothing english)
    go (name : rest) english = do
      mbRow <- byName name
      case mbRow of
        Just row | row.language == language -> pure (mkKeyText (Just row.message) english)
        _ -> go rest (english <|> ((.message) <$> mbRow))
    byName name = case key of
      Untyped_Key _ -> findRowByName cityId language name
      _ ->
        getConfig
          (TranslationDimensions {merchantOperatingCityId = Just cityId.getId, messageKey = name, language = Just language})
          (Just (inLanguage name |<|>| (if language == Lang.ENGLISH then pure Nothing else inTable name Lang.ENGLISH)))
    -- When config pilot is unavailable the table is read. It answers a missing language with the
    -- shared English row; that is left to the English read, so the city's English row comes first.
    inLanguage name = (>>= \row -> if row.language == language then Just row else Nothing) <$> inTable name language
    inTable = findByMerchantOpCityIdMessageKeyLanguageWithInMemcache cityId

-- | The row stored under one name (an untyped key's, or a tier name stored as text): config pilot
-- first, else the table.
findRowByName :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMerchantOperatingCity.MerchantOperatingCity -> Lang.Language -> Text -> m (Maybe Domain.Types.Translations.Translations)
findRowByName cityId language name =
  getConfig
    (TranslationDimensions {merchantOperatingCityId = Just cityId.getId, messageKey = name, language = Just language})
    (Just (findByMerchantOpCityIdMessageKeyLanguageWithInMemcache cityId name language))

-- | Reads a key's own name from the table only, without config pilot. The table answers a missing
-- language with the shared English row. For the WhatsApp bot's rows.
findTextByKeyInTable :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMerchantOperatingCity.MerchantOperatingCity -> Lang.Language -> RiderTranslationKey -> m KeyText
findTextByKeyInTable cityId language key = found <$> findByMerchantOpCityIdMessageKeyLanguageWithInMemcache cityId (keyName key) language
  where
    found = \case
      Just row | row.language == language -> mkKeyText (Just row.message) Nothing
      mbRow -> mkKeyText Nothing ((.message) <$> mbRow)
