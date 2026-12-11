module SharedLogic.DisplayTag
  ( maxDisplayTagLength,
    maxDisplayTagLabelLength,
    normalizeDisplayTag,
    displayTagMessageKey,
    validateDisplayTagStyle,
    validateDisplayTagLabel,
    findDisplayTagsByTags,
    nonBlank,
  )
where

import Data.Char (isHexDigit)
import qualified Data.Text as T
import qualified Domain.Types.DisplayTag as DDT
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InvalidRequest))
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.CachedQueries.DisplayTag as CQDisplayTag

maxDisplayTagLength :: Int
maxDisplayTagLength = 20

maxDisplayTagLabelLength :: Int
maxDisplayTagLabelLength = 30

maxDisplayTagDimension :: Int
maxDisplayTagDimension = 48

normalizeDisplayTag :: Text -> Maybe Text
normalizeDisplayTag = nonBlank . T.intercalate "_" . T.words . T.toUpper . T.replace "_" " "

displayTagMessageKey :: DDT.DisplayTagEntityType -> Text -> Text
displayTagMessageKey entityType tag = "DisplayTag." <> show entityType <> "." <> tag

validateDisplayTagStyle :: (MonadFlow m) => DDT.DisplayTagStyle -> m DDT.DisplayTagStyle
validateDisplayTagStyle style = do
  light <- validateColors "light" style.light
  dark <- mapM (validateColors "dark") style.dark
  borderRadius <- mapM (validateDimension "borderRadius") style.borderRadius
  borderWidth <- mapM (validateDimension "borderWidth") style.borderWidth
  paddingHorizontal <- mapM (validateDimension "paddingHorizontal") style.paddingHorizontal
  paddingVertical <- mapM (validateDimension "paddingVertical") style.paddingVertical
  pure DDT.DisplayTagStyle {light, dark, borderRadius, borderWidth, paddingHorizontal, paddingVertical}
  where
    validateColors theme colors = do
      backgroundColor <- validateColor (theme <> ".backgroundColor") colors.backgroundColor
      textColor <- validateColor (theme <> ".textColor") colors.textColor
      borderColor <- validateColor (theme <> ".borderColor") colors.borderColor
      pure DDT.DisplayTagColors {backgroundColor, textColor, borderColor}
    validateColor field = mapM (hexColor field) . (>>= nonBlank)
    hexColor field rawColor = do
      let color = T.toUpper rawColor
          digits = T.drop 1 color
      unless (T.isPrefixOf "#" color && T.length digits `elem` [6, 8] && T.all isHexDigit digits) $
        throwError (InvalidRequest $ field <> " must be a hex colour like #1A7433 or #1A7433CC")
      pure color
    validateDimension field value = do
      unless (value >= 0 && value <= maxDisplayTagDimension) $
        throwError (InvalidRequest $ field <> " must be between 0 and " <> show maxDisplayTagDimension)
      pure value

validateDisplayTagLabel :: (MonadFlow m) => Text -> m Text
validateDisplayTagLabel rawLabel = do
  label <- fromMaybeM (InvalidRequest "Tag label cannot be empty") (nonBlank rawLabel)
  when (T.length label > maxDisplayTagLabelLength) $
    throwError (InvalidRequest $ "Tag label " <> label <> " is longer than " <> show maxDisplayTagLabelLength <> " characters")
  pure label

findDisplayTagsByTags :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> DDT.DisplayTagEntityType -> [Text] -> m [DDT.DisplayTag]
findDisplayTagsByTags _ _ [] = pure []
findDisplayTagsByTags merchantOperatingCityId entityType tags = do
  displayTags <- CQDisplayTag.findAllByMerchantOperatingCityIdAndEntityType merchantOperatingCityId entityType
  pure $ mapMaybe (\tag -> find ((== tag) . (.tag)) displayTags) tags

nonBlank :: Text -> Maybe Text
nonBlank text = mfilter (not . T.null) (Just (T.strip text))
