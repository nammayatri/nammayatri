{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Translation keys: every user-facing string the backend looks up by name is one constructor
-- of a key type.
--
-- * Typed key: the constructor is @Domain_Field Value@ and its 'show' is the stored form
--   @Domain.Field.Value@, so the database, the dashboard and the code spell a key the same way.
-- * Legacy name: a key that replaced an older free-text name keeps it as its 'legacyKeyName',
--   and a lookup asks for both.
-- * Untyped key: a name the code does not own (held by a config row, or sent by another
--   service). Its 'show' is the name as given. Never built from a string literal.
module Domain.Types.TranslationKey
  ( -- * Keys
    IsTranslationKey (..),
    keyName,
    lookupNames,
    legacyOrKeyName,
    dotted,
    dottedConstructorName,

    -- * What a read of a key found
    KeyText,
    mkKeyText,
    storedText,
    hasTextInUserLanguage,

    -- * The text of an API field
    TranslatedText,
    translatedTextWithFallback,
    optionalTranslatedText,
    textAsReceived,
    translatedTextToText,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Text as T
import GHC.Generics
import Kernel.Prelude

class Show k => IsTranslationKey k where
  -- | Every key the code can list; the dashboard editor and 'parseKey' read it. Keys named by free
  -- text or by data (untyped keys) are not in it.
  allKeys :: [k]

  -- | The name the same lookup used before the key became an enum.
  legacyKeyName :: k -> Maybe Text
  legacyKeyName _ = Nothing

  -- | Reads the stored form or the legacy form of a key in 'allKeys'.
  parseKey :: Text -> Maybe k
  parseKey t = find (\k -> keyName k == t || legacyKeyName k == Just t) allKeys

-- | The key's stored name.
keyName :: Show k => k -> Text
keyName = show

-- | The stored names a lookup asks for, the key's own name first.
lookupNames :: IsTranslationKey k => k -> [Text]
lookupNames k = keyName k : maybe [] pure (legacyKeyName k)

-- | The name the code used before the key became an enum, else the key's own: for text that
-- leaves the backend (app payloads, Redis entries) and so must not change with the key.
legacyOrKeyName :: IsTranslationKey k => k -> Text
legacyOrKeyName k = fromMaybe (keyName k) (legacyKeyName k)

dotted :: [Text] -> String
dotted = T.unpack . T.intercalate "."

-- | The stored form of a constructor without arguments: @Domain_Field_Value@ printed as
-- @Domain.Field.Value@. Constructors with arguments spell their own 'show' case.
dottedConstructorName :: (Generic a, GConstructorName (Rep a)) => a -> String
dottedConstructorName = map (\c -> if c == '_' then '.' else c) . gConstructorName . from

class GConstructorName f where
  gConstructorName :: f p -> String

instance GConstructorName f => GConstructorName (D1 d f) where
  gConstructorName (M1 x) = gConstructorName x

instance (GConstructorName f, GConstructorName g) => GConstructorName (f :+: g) where
  gConstructorName (L1 x) = gConstructorName x
  gConstructorName (R1 x) = gConstructorName x

instance Constructor c => GConstructorName (C1 c f) where
  gConstructorName = conName

-- | What a read of a key found: its text in the reader's language, and its English text.
--
-- Only each app's "Storage.CachedQueries.Translations" makes one ('mkKeyText'), so text taken
-- from it always belongs to a key.
data KeyText = KeyText (Maybe Text) (Maybe Text)

-- | The constructor of 'KeyText', for "Storage.CachedQueries.Translations" only: the
-- @translation-keys-only@ pre-commit hook rejects it elsewhere.
mkKeyText :: Maybe Text -> Maybe Text -> KeyText
mkKeyText = KeyText

-- | The key's text: in the reader's language, else English, else 'Nothing' (the key has no row).
storedText :: KeyText -> Maybe Text
storedText (KeyText inLanguage english) = inLanguage <|> english

-- | Whether the read found the key's text in the reader's language ('storedText' is then that text, not the English one).
hasTextInUserLanguage :: KeyText -> Bool
hasTextInUserLanguage (KeyText inLanguage _) = isJust inLanguage

-- | Translatable text in the reader's language: the type of an API field a user reads.
--
-- * Built from what a key read found ('translatedTextWithFallback', 'optionalTranslatedText'),
--   or with 'textAsReceived'. Never from a string literal.
-- * Sent as a plain string, like 'Text'.
newtype TranslatedText = TranslatedText Text
  deriving stock (Generic)
  deriving newtype (Show, Eq, ToJSON, FromJSON, ToSchema)

-- | An API field: the key's text, else the fallback (the code's English, or the text ops typed).
translatedTextWithFallback :: Text -> KeyText -> TranslatedText
translatedTextWithFallback fallback = TranslatedText . fromMaybe fallback . storedText

-- | An optional API field: the key's text, else the fallback when there is one.
optionalTranslatedText :: Maybe Text -> KeyText -> Maybe TranslatedText
optionalTranslatedText fallback = fmap TranslatedText . (<|> fallback) . storedText

-- | For text that comes from outside the code and is shown as given: typed by ops (a gate's own name),
-- typed by a user, or sent by another service. Never a string literal: translatable text belongs to a key.
textAsReceived :: Text -> TranslatedText
textAsReceived = TranslatedText

translatedTextToText :: TranslatedText -> Text
translatedTextToText (TranslatedText text) = text
