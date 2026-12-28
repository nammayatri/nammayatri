{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The readers of the @translations@ table.
--
-- 'findTextByKey' reads one key and returns a 'KeyText'. The caller takes what it needs from it:
--
-- * an API field: @translatedTextWithFallback english \<$> findTextByKey city language key@
-- * an optional API field: @optionalTranslatedText fallback \<$> findTextByKey city language key@
-- * any other text, or to act on a key with no row: @storedText \<$> findTextByKey city language key@
--
-- Many keys at once:
--
-- * 'findTextsByKeys': each key read once (wallet items, fare split).
-- * 'findTextsByKeysInBatch': a whole key set in one query (document forms, onboarding stages
--   and flows, fleet types).
--
-- A name a config row holds or builds is read as @Untyped_Key name@.
module Storage.CachedQueries.Translations (findTextByKey, findTextsByKeys, findTextsByKeysInBatch) where

import Control.Applicative ((<|>))
import qualified Crypto.Hash as Hash
import qualified Data.List as DL
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.TranslationKey (KeyText, keyName, lookupNames, mkKeyText)
import Domain.Types.TranslationKeys (TranslationKey)
import qualified Domain.Types.Translations as DTranslations
import Kernel.External.Types (Language (..))
import Kernel.Prelude
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Yudhishthira.Types as LYT
import Storage.ConfigPilot.Config.Translation (TranslationDimensions (..))
import qualified Storage.Queries.TranslationsExtra as QTE

-- | Reads one key.
--
-- * Names: the key's own name, then its legacy name. The legacy name is read only when the own
--   name has no row in the reader's language.
-- * Rows: for each name, the city's row, then the shared one
--   (see "Storage.ConfigPilot.Config.Translation").
findTextByKey :: (CacheFlow m r, EsqDBFlow m r) => Maybe (Id DMOC.MerchantOperatingCity) -> Language -> TranslationKey -> m KeyText
findTextByKey mbCityId language key = go (lookupNames key) Nothing
  where
    go [] english = pure (mkKeyText Nothing english)
    go (name : rest) english = do
      mbRow <- findRowByName mbCityId language name
      case mbRow of
        Just row | row.language == language -> pure (mkKeyText (Just row.message) english)
        _ -> go rest (english <|> ((.message) <$> mbRow))

-- | Reads each distinct key once and returns a lookup; the caller gives each use its own default.
-- A key that was not in the list has no text.
findTextsByKeys :: (CacheFlow m r, EsqDBFlow m r) => Maybe (Id DMOC.MerchantOperatingCity) -> Language -> [TranslationKey] -> m (TranslationKey -> KeyText)
findTextsByKeys mbCityId language keys = do
  texts <- foldM (\seen key -> if any ((== keyName key) . fst) seen then pure seen else (\found -> (keyName key, found) : seen) <$> findTextByKey mbCityId language key) [] keys
  pure $ \key -> fromMaybe (mkKeyText Nothing Nothing) (lookup (keyName key) texts)

-- | Reads a whole key set in one query and returns a lookup. No query when there are no keys.
--
-- * Row picked per key: the reader's language, else English; a city row before a shared one.
--   A key that was not in the set has no text.
-- * Read path: the table directly, by the keys' own names. No config pilot, no legacy names.
-- * Cost: kept in the pod's memory where in-memory caching is enabled; one query per call where
--   it is not.
-- * Cache name: under the driver translations' config-pilot prefix, so a save that clears the
--   translations' cache (the dashboard translation editor, NammaTag) clears it on every pod. It
--   carries a digest of the keys: one document type has several forms, and a digest keeps the
--   name short enough for that clear to match.
findTextsByKeysInBatch :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> Language -> [TranslationKey] -> m (TranslationKey -> KeyText)
findTextsByKeysInBatch merchantOpCityId language keys = do
  let keysDigest = show $ Hash.hashWith Hash.SHA256 (TE.encodeUtf8 (T.intercalate "," (DL.sort (map keyName keys))))
  rows <- if null keys then pure [] else IM.withInMemCache ["ConfigPilot", show LYT.TranslationDriver, merchantOpCityId.getId, keysDigest] 3600 $ QTE.findAllByMessageKeys merchantOpCityId (map keyName keys)
  let wanted r = r.language `elem` [language, ENGLISH]
      rank r = (if r.language == language then 0 else 1 :: Int, if isJust r.merchantOperatingCityId then 0 else 1 :: Int)
      best = Map.fromListWith (\a b -> if rank a <= rank b then a else b) [(r.messageKey, r) | r <- rows, wanted r]
  pure $ \key -> case Map.lookup (keyName key) best of
    Just row | row.language == language -> mkKeyText (Just row.message) Nothing
    mbRow -> mkKeyText Nothing ((.message) <$> mbRow)

-- | The row stored under one name.
--
-- * Through config pilot: in the language, else in English; the city's row before the shared one.
-- * When config pilot is unavailable: the shared row in the language, else the shared English row.
findRowByName :: (CacheFlow m r, EsqDBFlow m r) => Maybe (Id DMOC.MerchantOperatingCity) -> Language -> Text -> m (Maybe DTranslations.Translations)
findRowByName mbCityId language name =
  getConfig
    (TranslationDimensions {merchantOperatingCityId = getId <$> mbCityId, messageKey = name, language = Just language})
    (Just (QTE.findByErrorAndLanguage name language))
