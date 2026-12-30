module Domain.Action.Dashboard.AppManagement.DisplayTagTranslation
  ( syncDisplayTagTranslations,
    deleteDisplayTagTranslations,
    findDisplayTagTranslations,
  )
where

import Data.List (nub)
import qualified Domain.Types.DisplayTag as DDT
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Translations as DTranslations
import Environment (Flow)
import qualified Environment as Fields
import qualified Kernel.External.Types as Lang
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Getter (invalidateConfigInMem)
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.DisplayTag (displayTagMessageKey)
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.Queries.Translations as QTranslations
import qualified Storage.Queries.TranslationsExtra as QTranslationsExtra

syncDisplayTagTranslations :: Id DMOC.MerchantOperatingCity -> Text -> [(Lang.Language, Text)] -> Flow ()
syncDisplayTagTranslations merchantOperatingCityId messageKey labels = do
  existing <- findCityTranslations merchantOperatingCityId messageKey
  now <- getCurrentTime
  forM_ labels $ \(language, message) ->
    case find ((== language) . (.language)) existing of
      Just row -> when (row.message /= message) $ QTranslations.updateByPrimaryKey row {DTranslations.message = message, DTranslations.updatedAt = now}
      Nothing -> do
        translationId <- generateGUID
        QTranslations.create
          DTranslations.Translations
            { id = translationId,
              messageKey,
              language,
              message,
              merchantOperatingCityId = Just merchantOperatingCityId,
              createdAt = now,
              updatedAt = now
            }
  let keptLanguages = map fst labels
  forM_ (filter ((`notElem` keptLanguages) . (.language)) existing) $ QTranslationsExtra.deleteById . (.id)
  invalidateConfigInMem LYT.TranslationRider
  forM_ (nub $ keptLanguages <> map (.language) existing) $ CQTranslations.clearCache merchantOperatingCityId messageKey

deleteDisplayTagTranslations :: Id DMOC.MerchantOperatingCity -> Text -> Flow ()
deleteDisplayTagTranslations merchantOperatingCityId messageKey = syncDisplayTagTranslations merchantOperatingCityId messageKey []

findDisplayTagTranslations :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> DDT.DisplayTagEntityType -> [Text] -> m [(Text, Lang.Language, Text)]
findDisplayTagTranslations merchantOperatingCityId entityType tags = do
  let tagByKey = map (\tag -> (displayTagMessageKey entityType tag, tag)) tags
  translations <- QTranslationsExtra.findAllByMessageKeys merchantOperatingCityId (map fst tagByKey)
  pure
    [ (tag, translation.language, translation.message)
      | translation <- translations,
        translation.merchantOperatingCityId == Just merchantOperatingCityId,
        Just tag <- [lookup translation.messageKey tagByKey]
    ]

findCityTranslations :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Text -> m [DTranslations.Translations]
findCityTranslations merchantOperatingCityId messageKey =
  filter ((== Just merchantOperatingCityId) . (.merchantOperatingCityId)) <$> QTranslationsExtra.findAllByMessageKey messageKey
