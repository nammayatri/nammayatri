{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Read many columns of a ClickHouse row as one value. A query isn't limited to 16 columns, an
-- unexpected value empties its own field instead of failing every row, and a column that the table
-- doesn't have (the BT ClickHouse lacks some) comes back empty.
module Storage.Clickhouse.ColumnValues
  ( ColumnValues,
    columnValues,
    textValue,
    readValue,
    numberValue,
    boolValue,
    timeValue,
    textListValue,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as LBS
import qualified Data.HashMap.Strict as HM
import qualified Data.List as List
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Time as Time
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH

-- | Column name to its value as text. NULL is left out.
newtype ColumnValues = ColumnValues (HM.HashMap Text Text)
  deriving newtype (Show, Read)

-- | Every row must have its id: without it the columns weren't read by name, and all the fields
-- would silently come back empty.
instance CH.ClickhouseValue ColumnValues where
  fromClickhouseValue (CH.String str) = case A.decodeStrict . TE.encodeUtf8 $ T.pack str of
    Just values | HM.member "id" values -> pure . ColumnValues $ HM.mapMaybe valueText values
    _ -> fail "Expected a JSON object with the row's columns"
    where
      valueText = \case
        A.Null -> Nothing
        A.String value -> Just value
        value -> Just . TE.decodeUtf8 . LBS.toStrict $ A.encode value
  fromClickhouseValue _ = fail "Expected a JSON object with the row's columns"

-- | The expression that reads the given columns, skipping the ones the table doesn't have.
columnValues :: [String] -> CH.FieldModification table ColumnValues
columnValues columns = fromString $ "formatRowNoNewline('JSONEachRow', COLUMNS('^(" <> List.intercalate "|" ("id" : columns) <> ")$'))"

textValue :: Text -> ColumnValues -> Maybe Text
textValue column (ColumnValues values) = case T.strip <$> HM.lookup column values of
  Just "" -> Nothing
  mbValue -> mbValue

readValue :: Read a => Text -> ColumnValues -> Maybe a
readValue column values = readMaybe . T.unpack =<< textValue column values

numberValue :: Text -> ColumnValues -> Maybe Double
numberValue = readValue

boolValue :: Text -> ColumnValues -> Maybe Bool
boolValue column values =
  textValue column values >>= \value -> case T.toLower value of
    "true" -> Just True
    "1" -> Just True
    "false" -> Just False
    "0" -> Just False
    _ -> Nothing

-- | A time stored as a timestamp or as epoch seconds. An unset time is stored as 1970-01-01, so
-- anything before 2000 is treated as unset.
timeValue :: Text -> ColumnValues -> Maybe UTCTime
timeValue column values = do
  value <- T.unpack <$> textValue column values
  time <- parseTimestamp value <|> (posixSecondsToUTCTime . realToFrac <$> readMaybe @Double value)
  guard $ time >= Time.UTCTime (Time.fromGregorian 2000 1 1) 0
  pure time
  where
    parseTimestamp = Time.parseTimeM @Maybe True Time.defaultTimeLocale "%Y-%m-%d %H:%M:%S%Q"

-- | The texts of an array column.
textListValue :: Text -> ColumnValues -> [Text]
textListValue column values =
  filter (not . T.null) . catMaybes . fromMaybe [] $ A.decodeStrict . TE.encodeUtf8 =<< textValue column values
