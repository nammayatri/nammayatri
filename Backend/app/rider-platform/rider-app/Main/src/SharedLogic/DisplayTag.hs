module SharedLogic.DisplayTag
  ( maxDisplayTagLength,
    maxDisplayTagLabelLength,
    normalizeDisplayTag,
    displayTagMessageKey,
    displayTagErrors,
    displayTagNameErrors,
    displayTagChangeErrors,
    displayTagLabelErrors,
    displayTagStyleErrors,
    normalizeDisplayTagStyle,
    validateDisplayTagStyle,
    validateDisplayTagLabel,
    findDisplayTagsByTags,
    nonBlank,
  )
where

import Data.Char (isAsciiUpper, isDigit, isHexDigit)
import qualified Data.Text as T
import qualified Domain.Types.DisplayTag as DDT
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InvalidRequest))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Storage.CachedQueries.DisplayTag as CQDisplayTag
import Storage.ConfigPilot.Config.DisplayTag (DisplayTagDimensions (..))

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

displayTagErrors :: DDT.DisplayTag -> [Text]
displayTagErrors displayTag =
  displayTagNameErrors displayTag.tag
    <> displayTagLabelErrors displayTag.label
    <> maybe [] displayTagStyleErrors displayTag.style

displayTagChangeErrors :: DDT.DisplayTag -> DDT.DisplayTag -> [Text]
displayTagChangeErrors stored patched =
  ["tag cannot change, create a new display tag instead" | patched.tag /= stored.tag]
    <> ["entityType cannot change, create a new display tag instead" | patched.entityType /= stored.entityType]
    <> ["id cannot change" | patched.id /= stored.id]
    <> ["merchantId cannot change" | patched.merchantId /= stored.merchantId]
    <> ["merchantOperatingCityId cannot change" | patched.merchantOperatingCityId /= stored.merchantOperatingCityId]
    <> displayTagErrors patched

displayTagNameErrors :: Text -> [Text]
displayTagNameErrors tag =
  [ "Tag " <> tag <> " must be upper case words joined by _, like " <> fromMaybe "STUDENT_PASS" (normalizeDisplayTag tag)
    | normalizeDisplayTag tag /= Just tag
  ]
    <> ["Tag " <> tag <> " can only have the letters A to Z, digits and _" | normalizeDisplayTag tag == Just tag, not (T.all (\c -> isAsciiUpper c || isDigit c || c == '_') tag)]
    <> ["Tag " <> tag <> " is longer than " <> show maxDisplayTagLength <> " characters" | T.length tag > maxDisplayTagLength]

displayTagLabelErrors :: Text -> [Text]
displayTagLabelErrors rawLabel = case nonBlank rawLabel of
  Nothing -> ["Tag label cannot be empty"]
  Just label -> ["Tag label " <> label <> " is longer than " <> show maxDisplayTagLabelLength <> " characters" | T.length label > maxDisplayTagLabelLength]

displayTagStyleErrors :: DDT.DisplayTagStyle -> [Text]
displayTagStyleErrors style =
  colorsErrors "light" style.light
    <> maybe [] (colorsErrors "dark") style.dark
    <> dimensionErrors "borderRadius" style.borderRadius
    <> dimensionErrors "borderWidth" style.borderWidth
    <> dimensionErrors "paddingHorizontal" style.paddingHorizontal
    <> dimensionErrors "paddingVertical" style.paddingVertical
  where
    colorsErrors theme colors =
      colorErrors (theme <> ".backgroundColor") colors.backgroundColor
        <> colorErrors (theme <> ".textColor") colors.textColor
        <> colorErrors (theme <> ".borderColor") colors.borderColor
    colorErrors field = maybe [] $ \color ->
      let digits = T.drop 1 color
       in [field <> " must be a hex colour like #1A7433 or #1A7433CC" | not (T.isPrefixOf "#" color && T.length digits `elem` [6, 8] && T.all isHexDigit digits)]
    dimensionErrors field = maybe [] $ \value ->
      [field <> " must be between 0 and " <> show maxDisplayTagDimension | value < 0 || value > maxDisplayTagDimension]

validateDisplayTagStyle :: (MonadFlow m) => DDT.DisplayTagStyle -> m DDT.DisplayTagStyle
validateDisplayTagStyle style = do
  let normalized = normalizeDisplayTagStyle style
  whenJust (listToMaybe (displayTagStyleErrors normalized)) (throwError . InvalidRequest)
  pure normalized

normalizeDisplayTagStyle :: DDT.DisplayTagStyle -> DDT.DisplayTagStyle
normalizeDisplayTagStyle style =
  style
    { DDT.light = normalizeColors style.light,
      DDT.dark = normalizeColors <$> style.dark
    }
  where
    normalizeColors colors =
      DDT.DisplayTagColors
        { backgroundColor = normalizeColor colors.backgroundColor,
          textColor = normalizeColor colors.textColor,
          borderColor = normalizeColor colors.borderColor
        }
    normalizeColor = fmap T.toUpper . (>>= nonBlank)

validateDisplayTagLabel :: (MonadFlow m) => Text -> m Text
validateDisplayTagLabel rawLabel = do
  whenJust (listToMaybe (displayTagLabelErrors rawLabel)) (throwError . InvalidRequest)
  fromMaybeM (InvalidRequest "Tag label cannot be empty") (nonBlank rawLabel)

findDisplayTagsByTags :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> DDT.DisplayTagEntityType -> [Text] -> m [DDT.DisplayTag]
findDisplayTagsByTags _ _ [] = pure []
findDisplayTagsByTags merchantOperatingCityId entityType tags = do
  displayTags <- getConfig (DisplayTagDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, entityType = Just entityType, configId = Nothing}) (Just (CQDisplayTag.findAllByMerchantOperatingCityIdAndEntityType merchantOperatingCityId entityType))
  pure $ mapMaybe (\tag -> find ((== tag) . (.tag)) displayTags) tags

nonBlank :: Text -> Maybe Text
nonBlank text = mfilter (not . T.null) (Just (T.strip text))
