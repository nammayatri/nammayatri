{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Encode a value directly as an Aeson 'Object' without going through 'Value'
-- and a partial 'Object' pattern match.
--
-- Invariant: if 'ToJSONObject' compiles for a type (via the generic default), then
-- @'Object' ('toJSONObject' x) == 'toJSON' x@ for the same 'Options', provided
-- those 'Options' still make aeson emit an object (see below). Unsupported
-- shapes (sums, positional products, nullary constructors) are rejected at
-- compile time — aeson encodes those as arrays/tags, not objects.
--
-- Supported: single-constructor record types and record newtypes. Field values
-- reuse their 'ToJSON' instances. Use 'genericToJSONObject' for custom 'Options'.
--
-- === 'Options' support
--
-- Honoured (affect the produced object; keep in sync with aeson):
--
-- * 'fieldLabelModifier'
-- * 'omitNothingFields'
--
-- Ignored (no effect on encoding here — decode-only or unused for our subset):
--
-- * 'allowOmittedFields'
-- * 'rejectUnknownFields'
-- * 'constructorTagModifier' — only affects sum/enum tags; those shapes are
--   'TypeError'd and never reach encoding
-- * 'allNullaryToStringTag' — same: nullary/'U1' is 'TypeError'd
-- * 'sumEncoding' — same: @(':+:')@ is 'TypeError'd (unless combined with a
--   divergence flag below)
--
-- Can diverge from aeson if not left at defaults — we still emit a flat field
-- 'Object', while aeson changes shape. Not rejected at compile time ('Options'
-- is runtime); do not enable if you rely on
-- @'Object' ('toJSONObject' x) == 'toJSON' x@:
--
-- * 'unwrapUnaryRecords' — aeson encodes a unary record as the inner 'Value',
--   not an object; @a -> 'Object'@ cannot match that
-- * 'tagSingleConstructors' — aeson wraps the record in a sum-style tagged
--   object; we keep a flat field object
module Domain.Tools.JSON
  ( ToJSONObject (..),
    genericToJSONObject,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Object, Options (..), defaultOptions)
import EulerHS.Prelude
import GHC.Generics
import GHC.TypeLits (ErrorMessage (..), TypeError)

class ToJSONObject a where
  toJSONObject :: a -> Object
  default toJSONObject :: (Generic a, GToJSONObject (Rep a)) => a -> Object
  toJSONObject = genericToJSONObject defaultOptions

genericToJSONObject :: (Generic a, GToJSONObject (Rep a)) => Options -> a -> Object
genericToJSONObject opts = gToJSONObject opts . from

class GToJSONObject f where
  gToJSONObject :: Options -> f p -> Object

instance GToJSONObject f => GToJSONObject (D1 c f) where
  gToJSONObject opts (M1 x) = gToJSONObject opts x

instance GToJSONObject f => GToJSONObject (C1 c f) where
  gToJSONObject opts (M1 x) = gToJSONObject opts x

instance (GToJSONObject a, GToJSONObject b) => GToJSONObject (a :*: b) where
  -- Right-biased like aeson object construction: later fields win on key collision.
  gToJSONObject opts (a :*: b) = gToJSONObject opts b <> gToJSONObject opts a

-- Named record fields only ('Just name). Positional fields use 'Nothing and are rejected below.
instance {-# OVERLAPPING #-} (Selector ('MetaSel ('Just name) su ss ds), A.ToJSON a) => GToJSONObject (S1 ('MetaSel ('Just name) su ss ds) (Rec0 (Maybe a))) where
  gToJSONObject opts m@(M1 (K1 mb)) = case mb of
    Nothing | omitNothingFields opts -> KM.empty
    _ -> KM.singleton (fieldKey opts m) (A.toJSON mb)

instance {-# OVERLAPPABLE #-} (Selector ('MetaSel ('Just name) su ss ds), A.ToJSON a) => GToJSONObject (S1 ('MetaSel ('Just name) su ss ds) (Rec0 a)) where
  gToJSONObject opts m@(M1 (K1 x)) = KM.singleton (fieldKey opts m) (A.toJSON x)

instance
  TypeError
    ( 'Text "ToJSONObject only supports named record fields; positional constructors are encoded as JSON arrays by aeson"
    ) =>
  GToJSONObject (S1 ('MetaSel 'Nothing su ss ds) (Rec0 a))
  where
  gToJSONObject = error "ToJSONObject: unreachable positional field"

instance
  TypeError
    ( 'Text "ToJSONObject does not support nullary constructors; aeson encodes them as JSON arrays, not objects"
    ) =>
  GToJSONObject U1
  where
  gToJSONObject = error "ToJSONObject: unreachable nullary constructor"

instance
  TypeError
    ( 'Text "ToJSONObject does not support sum types"
    ) =>
  GToJSONObject (a :+: b)
  where
  gToJSONObject = error "ToJSONObject: unreachable sum type"

fieldKey :: Selector s => Options -> S1 s f p -> Key.Key
fieldKey opts m = Key.fromString (fieldLabelModifier opts (selName m))
