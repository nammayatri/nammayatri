{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Driver "preferred area" preference: stored entirely as tags on
-- 'person.driverTag' (no dedicated driver_information columns), matched
-- against the ride's DROP location only (no pickup, no weighting).
--
-- Storage shape, following the existing "one value per tag name" convention
-- (same one 'PetDriver#"true"' already uses):
--
--   cells method  -> one tag per selected cell: "AreaPreference_<geohash>#<areaName>"
--   radius method -> one tag: "AreaPreferenceRadius#<lat>&<lon>&<radiusMeters>"
--
-- The two are mutually exclusive; the write path (Domain.Action.UI.DriverAreaPreference)
-- clears the other method's tags before writing the active one.
--
-- Everything here is pure -- no DB, no Redis, no monad -- so it can be exercised
-- directly in a repl/test without standing up the pooling stack.
module SharedLogic.DriverPool.AreaPreference
  ( DriverAreaPreference (..),
    minSelectableCellsDefault,
    areaPreferenceCellTagPrefix,
    areaPreferenceCellTagName,
    areaPreferenceRadiusTagName,
    areaPreferenceEnabledTagName,
    mkCellTagValue,
    mkRadiusTagValue,
    mkEnabledTagValue,
    parseRadiusTagValue,
    driverAreaPreferenceFromTags,
    areaPreferenceTagNamesToClear,
    tagNamesForSelection,
    withAreaSelection,
    withAreaEnabled,
    matchesRadius,
    dropAreaMatch,
    isAreaPreferenceEnabled,
    isAreaPreferenceEnabledJson,
    distancePreferenceEnabledTagName,
    isDistancePreferenceEnabledJson,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import EulerHS.Prelude hiding (id)
import Kernel.External.Maps (LatLong (..))
import Kernel.Types.Common
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT

-- | A driver's preferred area, in exactly one of the two supported forms. The two
-- are mutually exclusive by product decision, so this is a sum type rather than a
-- record of optional halves.
data DriverAreaPreference
  = -- | Driver painted a set of geohash cells on the map. Each cell is paired with
    -- its display area name (carried in the tag value, so re-showing it never needs
    -- an extra lookup at read time).
    PreferredGeohashCells [(Text, Maybe Text)]
  | -- | Driver dropped a pin and grew a radius around it.
    PreferredRadius LatLong Meters
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

-- | Fallback minimum when a city has no configured value. Kept only as a safety
-- net -- the real minimum is meant to come from TransporterConfig.
minSelectableCellsDefault :: Int
minSelectableCellsDefault = 4

-- | Namespace prefix for cell tags, so the write path can find-and-clear exactly
-- this driver's area-preference tags without disturbing any other feature's tags,
-- and so a raw geohash string is never mistaken for an unrelated tag name.
areaPreferenceCellTagPrefix :: Text
areaPreferenceCellTagPrefix = "AreaPreference_"

areaPreferenceCellTagName :: Text -> Text
areaPreferenceCellTagName geohash = areaPreferenceCellTagPrefix <> geohash

areaPreferenceRadiusTagName :: Text
areaPreferenceRadiusTagName = "AreaPreferenceRadius"

-- | Toggles matching on/off independently of the driver's saved selection
-- (radius/cell tags are left untouched by a toggle -- see
-- 'Domain.Action.UI.DriverAreaPreference.postDriverAreaPreferenceUpdateInfo').
-- Absent tag => enabled, so drivers who set a preference before this toggle
-- existed keep matching without needing to re-opt-in.
areaPreferenceEnabledTagName :: Text
areaPreferenceEnabledTagName = "AreaPreferenceEnabled"

-- | Tag value for a cell tag: just the area name (empty when the cell has no
-- mapping row -- the driver picked it, so it must not silently vanish).
mkCellTagValue :: Maybe Text -> Text
mkCellTagValue = fromMaybe ""

-- | Tag value for the radius tag: "lat&lon&radiusMeters", the same '&'-joined
-- multi-value convention 'Lib.Yudhishthira.Tools.Utils.parseTagValueFromText'
-- already parses tag values with.
mkRadiusTagValue :: LatLong -> Meters -> Text
mkRadiusTagValue center radius =
  T.intercalate "&" [showT center.lat, showT center.lon, showT (getMeters radius)]
  where
    showT :: Show a => a -> Text
    showT = T.pack . show

mkEnabledTagValue :: Bool -> Text
mkEnabledTagValue enabled = if enabled then "true" else "false"

parseEnabledTagValue :: Text -> Maybe Bool
parseEnabledTagValue = \case
  "true" -> Just True
  "false" -> Just False
  _ -> Nothing

parseRadiusTagValue :: Text -> Maybe (LatLong, Meters)
parseRadiusTagValue value = case T.splitOn "&" value of
  [latText, lonText, radiusText] -> do
    lat <- readDouble latText
    lon <- readDouble lonText
    radius <- readDouble radiusText
    pure (LatLong lat lon, Meters (round radius))
  _ -> Nothing
  where
    readDouble t = case TR.double t of
      Right (d, "") -> Just d
      _ -> Nothing

-- | Reconstruct the active preference (if any) from a driver's raw tag list.
-- The radius tag wins if a row somehow carries both -- that state should be
-- unreachable (the write path clears the other method's tags in the same
-- update), but must degrade to a sane preference rather than silently
-- matching on the wrong method.
driverAreaPreferenceFromTags :: [LYT.TagNameValueExpiry] -> Maybe DriverAreaPreference
driverAreaPreferenceFromTags tags =
  case mapMaybe asRadiusTag tags of
    (pref : _) -> Just pref
    [] -> case mapMaybe asCellTag tags of
      [] -> Nothing
      cells -> Just (PreferredGeohashCells cells)
  where
    asRadiusTag tag = do
      (name, value) <- splitTagNameValue tag
      guard (name == areaPreferenceRadiusTagName)
      (center, radius) <- parseRadiusTagValue value
      pure $ PreferredRadius center radius
    asCellTag tag = do
      (name, value) <- splitTagNameValue tag
      geohash <- T.stripPrefix areaPreferenceCellTagPrefix name
      pure (geohash, if T.null value then Nothing else Just value)

splitTagNameValue :: LYT.TagNameValueExpiry -> Maybe (Text, Text)
splitTagNameValue (LYT.TagNameValueExpiry txt) = case T.splitOn "#" txt of
  (name : value : _) -> Just (name, value)
  [name] -> Just (name, "")
  _ -> Nothing

-- | Read the enabled toggle from a driver's raw tag list -- used by the
-- driver-facing read/write path (Domain.Action.UI.DriverAreaPreference).
isAreaPreferenceEnabled :: [LYT.TagNameValueExpiry] -> Bool
isAreaPreferenceEnabled tags =
  case [value | tag <- tags, Just (name, value) <- [splitTagNameValue tag], name == areaPreferenceEnabledTagName] of
    (value : _) -> fromMaybe hasSelectionDefault (parseEnabledTagValue value)
    [] -> hasSelectionDefault
  where
    hasSelectionDefault = isJust (driverAreaPreferenceFromTags tags)

isAreaPreferenceEnabledJson :: A.Value -> Bool
isAreaPreferenceEnabledJson (A.Object tagsObj) =
  case KM.lookup (A.fromText areaPreferenceEnabledTagName) tagsObj of
    Just (A.Bool enabled) -> enabled
    Just (A.String value) -> fromMaybe hasSelectionDefault (parseEnabledTagValue value)
    _ -> hasSelectionDefault
  where
    hasSelectionDefault =
      KM.member (A.fromText areaPreferenceRadiusTagName) tagsObj
        || any (T.isPrefixOf areaPreferenceCellTagPrefix . A.toText) (KM.keys tagsObj)
isAreaPreferenceEnabledJson _ = False

-- | Set to "false" by a fleet that disables its drivers' trip-distance preference.
distancePreferenceEnabledTagName :: Text
distancePreferenceEnabledTagName = "DistancePreferenceEnabled"

isDistancePreferenceEnabledJson :: A.Value -> Bool
isDistancePreferenceEnabledJson tags =
  case Yudhishthira.accessTagKey (LYT.TagName distancePreferenceEnabledTagName) tags of
    Just (A.Bool enabled) -> enabled
    Just (A.String value) -> fromMaybe True (parseEnabledTagValue value)
    _ -> True

-- | Every tag name that must be cleared before writing a new selection --
-- both the radius tag and every existing cell tag, regardless of which
-- method is being replaced.
areaPreferenceTagNamesToClear :: [LYT.TagNameValueExpiry] -> [Text]
areaPreferenceTagNamesToClear tags =
  [name | tag <- tags, Just (name, _) <- [splitTagNameValue tag], isAreaPreferenceTagName name]
  where
    isAreaPreferenceTagName name = name == areaPreferenceRadiusTagName || areaPreferenceCellTagPrefix `T.isPrefixOf` name

-- | The tag name/value pairs to write for a given selection.
tagNamesForSelection :: DriverAreaPreference -> [(Text, Text)]
tagNamesForSelection = \case
  PreferredGeohashCells cells -> [(areaPreferenceCellTagName geohash, mkCellTagValue areaName) | (geohash, areaName) <- cells]
  PreferredRadius center radius -> [(areaPreferenceRadiusTagName, mkRadiusTagValue center radius)]

-- | Replace the driver's area tags with this selection (the enabled toggle is left as is).
withAreaSelection :: DriverAreaPreference -> [LYT.TagNameValueExpiry] -> [LYT.TagNameValueExpiry]
withAreaSelection pref tags = retained <> newTags
  where
    cleared = areaPreferenceTagNamesToClear tags
    retained = filter (maybe True ((`notElem` cleared) . fst) . splitTagNameValue) tags
    newTags = [LYT.TagNameValueExpiry (name <> "#" <> value) | (name, value) <- tagNamesForSelection pref]

withAreaEnabled :: Bool -> [LYT.TagNameValueExpiry] -> [LYT.TagNameValueExpiry]
withAreaEnabled enabled tags =
  filter (\t -> (fst <$> splitTagNameValue t) /= Just areaPreferenceEnabledTagName) tags
    <> [LYT.TagNameValueExpiry (areaPreferenceEnabledTagName <> "#" <> mkEnabledTagValue enabled)]

-- | True when the ride's drop point falls inside the driver's chosen radius.
-- Drop only -- pickup is deliberately not considered (product decision: the
-- preference is about where the driver ends up, not where they start).
--
-- Cell-method matching has no equivalent function here: at match time it's a
-- direct tag-name lookup against the driver's raw tag blob (does a tag named
-- 'areaPreferenceCellTagName dropGeohash' exist?), which is cheaper than
-- reconstructing a 'DriverAreaPreference' per driver per batch just to test
-- membership. See 'SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers.Handle.Internal.DriverPool.areaCheck'.
matchesRadius :: LatLong -> Meters -> LatLong -> Bool
matchesRadius center radius dropPoint =
  highPrecMetersToMeters (distanceBetweenInMeters center dropPoint) <= radius

-- | Whether the ride's drop is in the driver's preferred area, read from the driver's
-- tags as 'Yudhishthira.convertTags' renders them. Nothing when the preference is off
-- or the drop is unknown.
dropAreaMatch :: A.Value -> Maybe LatLong -> Maybe Text -> Maybe Bool
dropAreaMatch driverTags mbDropPoint mbDropGeohash
  | not (isAreaPreferenceEnabledJson driverTags) = Nothing
  | otherwise = case driverTags of
    A.Object tagsObj
      | Just radiusValue <- lookupTagValue areaPreferenceRadiusTagName tagsObj,
        Just (center, radius) <- parseRadiusTagValue radiusValue ->
        matchesRadius center radius <$> mbDropPoint
      | any (T.isPrefixOf areaPreferenceCellTagPrefix . A.toText) (KM.keys tagsObj) ->
        (\dropGeohash -> KM.member (A.fromText (areaPreferenceCellTagName dropGeohash)) tagsObj) <$> mbDropGeohash
    _ -> Nothing
  where
    -- convertTags turns an '&'-joined tag value into a JSON array of strings
    -- (one element per '&' part), so the radius tag's value round-trips as
    -- ["lat","lon","radiusMeters"] rather than a single string.
    lookupTagValue name tagsObj = do
      v <- KM.lookup (A.fromText name) tagsObj
      case v of
        A.Array arr -> do
          parts <- traverse (\case A.String t -> Just t; _ -> Nothing) (toList arr)
          pure (T.intercalate "&" parts)
        A.String t -> Just t
        _ -> Nothing
