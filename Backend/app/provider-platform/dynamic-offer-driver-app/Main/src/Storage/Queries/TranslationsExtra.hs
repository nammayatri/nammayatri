module Storage.Queries.TranslationsExtra where

import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Translations
import Kernel.Beam.Functions
import qualified Kernel.External.Types
import Kernel.Prelude
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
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

-- | Every row stored under any of the names, whatever its city, in one read: the caller picks the
-- city and the language.
findAllByMessageKeys :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Text] -> m [Domain.Types.Translations.Translations]
findAllByMessageKeys [] = pure []
findAllByMessageKeys keys = findAllWithKV [Se.Is BeamEMT.messageKey $ Se.In keys]

-- | Every row of the city and every shared row, read from the database: the dashboard lists the
-- stored names no key reads and then reads their rows by name.
findAllByCityOrShared :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> m [Domain.Types.Translations.Translations]
findAllByCityOrShared cityId = findAllWithDb [Se.Or [Se.Is BeamEMT.merchantOperatingCityId $ Se.Eq (Just cityId.getId), Se.Is BeamEMT.merchantOperatingCityId $ Se.Eq Nothing]]
