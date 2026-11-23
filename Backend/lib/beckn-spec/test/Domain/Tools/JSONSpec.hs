module Domain.Tools.JSONSpec (spec) where

import qualified Beckn.Types.Core.Taxi.Common.FulfillmentInfo as F
import qualified Beckn.Types.Core.Taxi.Common.Tags as T
import Data.Aeson
import Data.Time (UTCTime (..), fromGregorian)
import Domain.Tools.JSON
import Kernel.Prelude
import Kernel.Utils.JSON (removeNullFields, stripPrefixUnderscoreIfAny)
import Test.Hspec

-- | Invariant: if ToJSONObject derives, then Object (toJSONObject x) == toJSON x.
-- Unsupported shapes are rejected at compile time (TypeError). Uncomment locally
-- to verify each fails to compile:
--
-- data SumNullary = SumA | SumB | SumC
--   deriving (Generic, ToJSONObject)
--
-- data SumProd = SumProd1 {f :: Text, g :: Text} | SumProd2 | SumProd3 {h :: Text}
--   deriving (Generic, ToJSONObject)
--
-- data Positional = Positional Text Text
--   deriving (Generic, ToJSONObject)
--
-- data Nullary = Nullary
--   deriving (Generic, ToJSONObject)
--
-- -- If these ever compiled again without matching ToJSON, the equality tests
-- -- below would (and must) fail — do not weaken matchesToJSON.
data Record = Record
  { a :: Text,
    b :: Int
  }
  deriving (Generic, Show, ToJSON, ToJSONObject)

newtype RecordNewtype = RecordNewtype {h :: Text}
  deriving (Generic, Show, ToJSON, ToJSONObject)

data WithMaybe = WithMaybe
  { required :: Text,
    optional :: Maybe Int
  }
  deriving (Generic, Show)

omitOpts :: Options
omitOpts = removeNullFields

instance ToJSON WithMaybe where
  toJSON = genericToJSON omitOpts

instance ToJSONObject WithMaybe where
  toJSONObject = genericToJSONObject omitOpts

data Prefixed = Prefixed
  { _type :: Text,
    value :: Text
  }
  deriving (Generic, Show)

prefixOpts :: Options
prefixOpts = stripPrefixUnderscoreIfAny

instance ToJSON Prefixed where
  toJSON = genericToJSON prefixOpts

instance ToJSONObject Prefixed where
  toJSONObject = genericToJSONObject prefixOpts

data PrefixedOmit = PrefixedOmit
  { _type :: Text,
    optional :: Maybe Text
  }
  deriving (Generic, Show)

prefixedOmitOpts :: Options
prefixedOmitOpts =
  stripPrefixUnderscoreIfAny
    { omitNothingFields = True
    }

instance ToJSON PrefixedOmit where
  toJSON = genericToJSON prefixedOmitOpts

instance ToJSONObject PrefixedOmit where
  toJSONObject = genericToJSONObject prefixedOmitOpts

-- | Interleaved collision groups via fieldLabelModifier:
-- a/c/e → "x" (triple), b/d → "y" (pair). Helper must match aeson (last wins).
data CollidingLabels = CollidingLabels
  { a :: Int,
    b :: Int,
    c :: Int,
    d :: Int,
    e :: Int
  }
  deriving (Generic, Show)

collideOpts :: Options
collideOpts =
  defaultOptions
    { fieldLabelModifier = \case
        "a" -> "x"
        "b" -> "y"
        "c" -> "x"
        "d" -> "y"
        "e" -> "x"
        other -> other
    }

instance ToJSON CollidingLabels where
  toJSON = genericToJSON collideOpts

instance ToJSONObject CollidingLabels where
  toJSONObject = genericToJSONObject collideOpts

matchesToJSON :: (ToJSON a, ToJSONObject a) => a -> Expectation
matchesToJSON x = Object (toJSONObject x) `shouldBe` toJSON x

spec :: Spec
spec = describe "ToJSONObject" $ do
  describe "defaultOptions records" $ do
    it "record fields" $
      matchesToJSON Record {a = "x", b = 1}
    it "record newtype" $
      matchesToJSON RecordNewtype {h = "x"}

  describe "Options" $ do
    it "omitNothingFields omits Nothing" $
      matchesToJSON WithMaybe {required = "r", optional = Nothing}
    it "omitNothingFields keeps Just" $
      matchesToJSON WithMaybe {required = "r", optional = Just 7}
    it "fieldLabelModifier strips underscore prefix" $
      matchesToJSON Prefixed {_type = "RIDE", value = "v"}
    it "fieldLabelModifier + omitNothingFields" $ do
      matchesToJSON PrefixedOmit {_type = "RIDE", optional = Nothing}
      matchesToJSON PrefixedOmit {_type = "RIDE", optional = Just "x"}
    it "fieldLabelModifier interleaved collisions match aeson (last wins)" $
      matchesToJSON CollidingLabels {a = 1, b = 2, c = 3, d = 4, e = 5}

  describe "FulfillmentInfo (production Options)" $ do
    it "all optional fields Nothing" $
      matchesToJSON minimalFulfillment
    it "optional fields populated" $
      matchesToJSON populatedFulfillment

minimalFulfillment :: F.FulfillmentInfo
minimalFulfillment =
  F.FulfillmentInfo
    { F.id = "ride-1",
      F.start =
        F.StartInfo
          { F.authorization = Nothing,
            F.location = F.Location {F.gps = F.Gps {F.lat = 12.9, F.lon = 77.6}},
            F.time = Nothing
          },
      F.end = Nothing,
      F.agent = Nothing,
      F._type = "RIDE",
      F.vehicle = Nothing,
      F.tags = Nothing,
      F.person = F.Person {F.tags = Nothing}
    }

populatedFulfillment :: F.FulfillmentInfo
populatedFulfillment =
  minimalFulfillment
    { F.start =
        F.StartInfo
          { F.authorization = Just F.Authorization {_type = "OTP", token = "tok"},
            F.location = F.Location {F.gps = F.Gps {F.lat = 12.9, F.lon = 77.6}},
            F.time = Just F.TimeTimestamp {F.timestamp = sampleTime}
          },
      F.end =
        Just
          F.EndInfo
            { F.location = F.Location {F.gps = F.Gps {F.lat = 13.0, F.lon = 77.7}},
              F.time = Just F.TimeTimestamp {F.timestamp = sampleTime}
            },
      F.agent =
        Just
          F.Agent
            { F.name = "Driver",
              F.rateable = True,
              F.phone = Just "+910000000000",
              F.image = Nothing,
              F.tags = Nothing
            },
      F.vehicle =
        Just
          F.Vehicle
            { F.model = "Model",
              F.variant = "SEDAN",
              F.color = "White",
              F.registration = "KA01AB1234"
            },
      F.tags =
        Just $
          T.TG
            [ T.TagGroup
                { T.display = False,
                  T.code = "info",
                  T.name = "Info",
                  T.list = [T.Tag {T.display = Just True, T.code = Just "k", T.name = Just "K", T.value = Just "v"}]
                }
            ],
      F.person =
        F.Person
          { F.tags =
              Just $
                T.TG
                  [ T.TagGroup
                      { T.display = True,
                        T.code = "person",
                        T.name = "Person",
                        T.list = []
                      }
                  ]
          }
    }

sampleTime :: UTCTime
sampleTime = UTCTime (fromGregorian 2024 1 1) 0
