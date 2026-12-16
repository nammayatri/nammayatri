module Storage.Queries.TranslationsExtra where

import qualified Database.Beam as B
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Translations
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import qualified Kernel.External.Types
import Kernel.Prelude
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.Error (GenericError (InternalError))
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, throwError)
import qualified Sequelize as Se
import qualified Storage.Beam.Translations as BeamEMT
import Storage.Queries.OrphanInstances.Translations ()

-- Extra code goes here --

-- | The shared row (no city) in the language, else in English: the read used when the
-- config-pilot lookup is unavailable, so it never serves one city's row to another.
findByErrorAndLanguage :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> Kernel.External.Types.Language -> m (Maybe Domain.Types.Translations.Translations)
findByErrorAndLanguage messageKey language = IM.withInMemCache ["FOT", messageKey, show language] 3600 $ do
  maybeTranslation <- findOneWithKV [Se.And [Se.Is BeamEMT.messageKey $ Se.Eq messageKey, Se.Is BeamEMT.language $ Se.Eq language, Se.Is BeamEMT.merchantOperatingCityId $ Se.Eq Nothing]]
  case maybeTranslation of
    Just translation -> return (Just translation)
    Nothing -> findOneWithKV [Se.And [Se.Is BeamEMT.messageKey $ Se.Eq messageKey, Se.Is BeamEMT.language $ Se.Eq Kernel.External.Types.ENGLISH, Se.Is BeamEMT.merchantOperatingCityId $ Se.Eq Nothing]]

isTranslationExist :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> Kernel.External.Types.Language -> m Bool
isTranslationExist messageKey language = do
  isJust <$> findOneWithKV [Se.And [Se.Is BeamEMT.messageKey $ Se.Eq messageKey, Se.Is BeamEMT.language $ Se.Eq language, Se.Is BeamEMT.merchantOperatingCityId $ Se.Eq Nothing]]

findAllByMessageKey :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Text -> m [Domain.Types.Translations.Translations]
findAllByMessageKey messageKey = findAllWithKV [Se.Is BeamEMT.messageKey $ Se.Eq messageKey]

-- | The city's and the shared rows stored under any of the names, in one read: the caller picks the language.
findAllByMessageKeys :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> [Text] -> m [Domain.Types.Translations.Translations]
findAllByMessageKeys _ [] = pure []
findAllByMessageKeys cityId keys =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamEMT.messageKey $ Se.In keys,
          Se.Or [Se.Is BeamEMT.merchantOperatingCityId $ Se.Eq (Just cityId.getId), Se.Is BeamEMT.merchantOperatingCityId $ Se.Eq Nothing]
        ]
    ]

-- | Every name stored for the city or shared, each once, read from the database. The dashboard
-- uses it to list the stored names that no key reads.
findNamesByCityOrShared :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> m [Text]
findNamesByCityOrShared cityId = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.aggregate_ (B.group_ . BeamEMT.messageKey) $
            B.filter_'
              ( \row ->
                  (BeamEMT.merchantOperatingCityId row B.==?. B.val_ (Just cityId.getId))
                    B.||?. B.sqlBool_ (B.isNothing_ (BeamEMT.merchantOperatingCityId row))
              )
              $ B.all_ (translationsOnly translationsDB)
  either (\err -> throwError $ InternalError ("Translation names read failed: " <> show err)) pure res

-- | A handle on the translations table alone, for 'findNamesByCityOrShared'. The shared table
-- list of Storage.Beam.Common cannot be used: that module is outside the allowlist of the
-- translation-keys-only hook.
newtype TranslationsDB f = TranslationsDB {translationsOnly :: f (B.TableEntity BeamEMT.TranslationsT)}
  deriving (Generic, B.Database be)

translationsDB :: B.DatabaseSettings be TranslationsDB
translationsDB = B.defaultDbSettings `B.withDbModification` B.dbModification {translationsOnly = BeamEMT.translationsTable}
