module Storage.Queries.TranslationsExtra where

import qualified Database.Beam as B
import qualified Domain.Types.MerchantOperatingCity as DMerchantOperatingCity
import qualified Domain.Types.Translations
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import qualified Kernel.External.Types as Lang
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, throwError)
import qualified Sequelize as Se
import qualified Storage.Beam.Translations as Beam
import Storage.Queries.OrphanInstances.Translations ()

deleteById :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Domain.Types.Translations.Translations -> m ()
deleteById translationId = deleteWithKV [Se.Is Beam.id $ Se.Eq (getId translationId)]

findAllByMessageKey :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> m [Domain.Types.Translations.Translations]
findAllByMessageKey messageKey = findAllWithKV [Se.Is Beam.messageKey $ Se.Eq messageKey]

-- | The city's and the shared rows stored under any of the names, in one read. The dashboard
-- reads a domain's keys and their legacy names with it.
findAllByMessageKeys :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMerchantOperatingCity.MerchantOperatingCity -> [Text] -> m [Domain.Types.Translations.Translations]
findAllByMessageKeys _ [] = pure []
findAllByMessageKeys cityId keys =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.messageKey $ Se.In keys,
          Se.Or [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just $ getId cityId), Se.Is Beam.merchantOperatingCityId $ Se.Eq Nothing]
        ]
    ]

findAllByMerchantOperatingCityId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMerchantOperatingCity.MerchantOperatingCity -> m [Domain.Types.Translations.Translations]
findAllByMerchantOperatingCityId merchantOperatingCityId = findAllWithKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just $ getId merchantOperatingCityId)]

-- | Every name stored for the city or shared, each once, read from the database. The dashboard
-- uses it to list the stored names that no key reads.
findNamesByCityOrShared :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMerchantOperatingCity.MerchantOperatingCity -> m [Text]
findNamesByCityOrShared cityId = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.aggregate_ (B.group_ . Beam.messageKey) $
            B.filter_'
              ( \row ->
                  (Beam.merchantOperatingCityId row B.==?. B.val_ (Just (getId cityId)))
                    B.||?. B.sqlBool_ (B.isNothing_ (Beam.merchantOperatingCityId row))
              )
              $ B.all_ (translationsOnly translationsDB)
  either (\err -> throwError $ InternalError ("Translation names read failed: " <> show err)) pure res

-- | A handle on the translations table alone, for 'findNamesByCityOrShared'. The shared table
-- list of Storage.Beam.Common cannot be used: that module is outside the allowlist of the
-- translation-keys-only hook.
newtype TranslationsDB f = TranslationsDB {translationsOnly :: f (B.TableEntity Beam.TranslationsT)}
  deriving (Generic, B.Database be)

translationsDB :: B.DatabaseSettings be TranslationsDB
translationsDB = B.defaultDbSettings `B.withDbModification` B.dbModification {translationsOnly = Beam.translationsTable}

-- | Reads straight from Postgres (findOneWithDb, not findOneWithKV) for all 3
-- levels. WhatsApp bot rows (see feature-migrations/0047, 0050) are seeded via
-- raw SQL, not the app's own create path, so they never populate the KV/Redis
-- secondary-key index that findOneWithKV checks first -- confirmed live: a
-- row verified present in Postgres still resolved to Nothing through
-- findOneWithKV. Bypassing KV here means always hitting the real table, which
-- is what a correctness-critical, no-fallback lookup (WhatsappBot.Adapter.
-- Translations.resolveField throws on Nothing) needs.
findByMerchantOpCityIdMessageKeyLanguage :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMerchantOperatingCity.MerchantOperatingCity -> Text -> Lang.Language -> m (Maybe Domain.Types.Translations.Translations)
findByMerchantOpCityIdMessageKeyLanguage moid messageKey language = do
  -- Level 1: Try city-specific translation with requested language
  maybeCityTranslation <- findOneWithDb [Se.And [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just $ getId moid), Se.Is Beam.messageKey $ Se.Eq messageKey, Se.Is Beam.language $ Se.Eq language]]
  case maybeCityTranslation of
    Just translation -> return (Just translation)
    Nothing -> do
      -- Level 2: Try global translation (NULL city) with requested language
      maybeGlobalTranslation <- findOneWithDb [Se.And [Se.Is Beam.merchantOperatingCityId $ Se.Eq Nothing, Se.Is Beam.messageKey $ Se.Eq messageKey, Se.Is Beam.language $ Se.Eq language]]
      case maybeGlobalTranslation of
        Just translation -> return (Just translation)
        Nothing ->
          -- Level 3: Try global translation (NULL city) with English fallback
          findOneWithDb [Se.And [Se.Is Beam.merchantOperatingCityId $ Se.Eq Nothing, Se.Is Beam.messageKey $ Se.Eq messageKey, Se.Is Beam.language $ Se.Eq Lang.ENGLISH]]
