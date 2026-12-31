{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Turn a toll bulk-upload body into CSV bytes.
-- A .csv file is returned unchanged. A .xlsx workbook's first worksheet is
-- rendered as CSV so the existing named-record parser can read it. Old .xls
-- (OLE) workbooks are rejected.
module Toll.SharedLogic.TollSheet
  ( spreadsheetToCsv,
  )
where

import qualified Codec.Archive.Zip as Zip
import Codec.Xlsx
import Control.Exception (evaluate)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Csv as Csv
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Vector as V
import Kernel.Prelude

zipMagic :: LBS.ByteString
zipMagic = LBS.pack [0x50, 0x4B, 0x03, 0x04]

oleMagic :: LBS.ByteString
oleMagic = LBS.pack [0xD0, 0xCF, 0x11, 0xE0]

-- The named CSV decoder reads these twelve toll columns.
maxTollUploadColumns :: Int
maxTollUploadColumns = 12

-- A city toll workbook is small: the Hyderabad sheet is about 130 KB and
-- 463 rows. These caps reject a zip bomb before the workbook is decoded.
maxTollUploadCompressedBytes :: Integer
maxTollUploadCompressedBytes = 2 * 1024 * 1024

maxTollUploadUncompressedBytes :: Integer
maxTollUploadUncompressedBytes = 8 * 1024 * 1024

maxTollUploadRows :: Int
maxTollUploadRows = 5000

-- Shared strings are stored once in the workbook and expanded into every
-- referring cell. Zip byte caps do not bound that rendered text.
maxTollUploadRenderedChars :: Int
maxTollUploadRenderedChars = 8 * 1024 * 1024

boolColumns :: [Text]
boolColumns =
  [ "is_auto_rickshaw_allowed",
    "is_two_wheeler_allowed",
    "is_auto_rickshaw_toll_charge_applicable",
    "is_two_wheeler_toll_charge_applicable"
  ]

spreadsheetToCsv :: LBS.ByteString -> IO (Either Text LBS.ByteString)
spreadsheetToCsv bs
  | LBS.isPrefixOf oleMagic bs =
    pure $ Left "Old .xls workbooks are not supported. Save the file as .xlsx or .csv."
  | LBS.isPrefixOf zipMagic bs = xlsxToCsv bs
  | otherwise = pure $ Right bs

xlsxToCsv :: LBS.ByteString -> IO (Either Text LBS.ByteString)
xlsxToCsv bs = do
  bounds <- checkXlsxZipBounds bs
  pure $ do
    bounds
    workbook <- case toXlsxEither bs of
      Left err -> Left $ "Unable to read xlsx workbook: " <> show err
      Right parsed -> Right parsed
    sheet <-
      maybe (Left "xlsx workbook has no sheet") (Right . snd) $
        listToMaybe workbook._xlSheets
    when (length (toRows sheet._wsCells) > maxTollUploadRows) $
      Left $
        "xlsx sheet has more than " <> show maxTollUploadRows <> " rows"
    rawRows <- sheetRows sheet
    rows <- alignRows $ dropEmpty rawRows
    checkRenderedSize rows
    case rows of
      [] -> Left "xlsx sheet is empty"
      _ -> Right $ Csv.encode $ map V.fromList rows

-- Inflate each zip entry only far enough to count the bytes it actually
-- produces. The uncompressed size in the uploaded directory is ignored,
-- because the uploader controls that value.
checkXlsxZipBounds :: LBS.ByteString -> IO (Either Text ())
checkXlsxZipBounds bs
  | toInteger (LBS.length bs) > maxTollUploadCompressedBytes =
    pure $ Left "xlsx file is larger than 2 MB"
  | otherwise =
    case Zip.toArchiveOrFail bs of
      Left err -> pure $ Left $ "Unable to read xlsx workbook: " <> T.pack err
      Right archive -> checkInflatedEntries (Zip.zEntries archive) 0

checkInflatedEntries :: [Zip.Entry] -> Integer -> IO (Either Text ())
checkInflatedEntries [] _ = pure $ Right ()
checkInflatedEntries (entry : rest) total = do
  measured <- measureInflatedBytes entry
  case measured of
    Left err -> pure $ Left err
    Right inflatedBytes
      | inflatedBytes > maxTollUploadUncompressedBytes
          || total + inflatedBytes > maxTollUploadUncompressedBytes ->
        pure $ Left "xlsx workbook expands beyond 8 MB"
      | otherwise -> checkInflatedEntries rest (total + inflatedBytes)

measureInflatedBytes :: Zip.Entry -> IO (Either Text Integer)
measureInflatedBytes entry = do
  -- take (limit + 1) stops inflating once the cap is crossed, so a lying
  -- directory size cannot expand the whole entry into memory.
  result <-
    try @_ @SomeException $
      evaluate $
        toInteger $
          LBS.length $
            LBS.take
              (fromInteger (maxTollUploadUncompressedBytes + 1))
              (Zip.fromEntry entry)
  pure $ case result of
    Left _ -> Left "Unable to read xlsx workbook"
    Right inflatedBytes -> Right inflatedBytes

sheetRows :: Worksheet -> Either Text [[Text]]
sheetRows sheet =
  reverse . snd
    <$> foldM addRenderedRow (0, []) [cells | (_, cells) <- toRows sheet._wsCells]

addRenderedRow :: (Int, [[Text]]) -> [(ColumnIndex, Cell)] -> Either Text (Int, [[Text]])
addRenderedRow (total, acc) cells = do
  row <- rowTexts cells
  let total' = total + renderedChars row
  when (total' > maxTollUploadRenderedChars) $
    Left "xlsx sheet renders beyond 8 MB"
  pure (total', row : acc)

checkRenderedSize :: [[Text]] -> Either Text ()
checkRenderedSize rows =
  when (sum (map renderedChars rows) > maxTollUploadRenderedChars) $
    Left "xlsx sheet renders beyond 8 MB"

renderedChars :: [Text] -> Int
renderedChars = sum . map T.length

-- | Excel columns are 1-based. Missing cells become empty CSV fields.
-- A used cell past the toll column count is rejected so a sparse header
-- cannot expand every row to thousands of CSV fields.
rowTexts :: [(ColumnIndex, Cell)] -> Either Text [Text]
rowTexts cells = do
  placed <-
    Map.fromList
      <$> traverse
        ( \(ColumnIndex columnIndex, cell) -> do
            value <- cellText cell
            pure (columnIndex, value)
        )
        cells
  let width = usedWidth placed
  when (width > maxTollUploadColumns) $
    Left $
      "xlsx sheet has more than " <> show maxTollUploadColumns <> " columns"
  pure [Map.findWithDefault "" columnIndex placed | columnIndex <- [1 .. width]]

usedWidth :: Map.Map Int Text -> Int
usedWidth placed =
  maybe 0 fst $ Map.lookupMax $ Map.filter (not . T.null) placed

cellText :: Cell -> Either Text Text
cellText cell =
  case (cell._cellFormula, cell._cellValue) of
    (Just _, Nothing) ->
      Left "xlsx sheet contains a formula with no cached result"
    (_, Nothing) -> Right ""
    (_, Just (CellText value)) -> Right $ T.strip value
    (_, Just (CellRich runs)) -> Right $ T.strip $ T.concat $ map (._richTextRunText) runs
    (_, Just (CellBool True)) -> Right "True"
    (_, Just (CellBool False)) -> Right "False"
    (_, Just (CellDouble value)) -> Right $ normalizeDouble value
    (_, Just (CellError err)) ->
      Left $ "xlsx sheet contains an Excel error: " <> show err

-- Excel stores a typed boolean as 0/1, and a pasted FALSE/TRUE as text.
-- The CSV parser reads Haskell Bool, which only accepts True and False.
-- Apply this only on the boolean columns so names and ids stay unchanged.
normalizeBoolText :: Text -> Text
normalizeBoolText raw =
  case T.toLower (T.strip raw) of
    "true" -> "True"
    "false" -> "False"
    _ -> T.strip raw

normalizeDouble :: Double -> Text
normalizeDouble value =
  let asInt = round value :: Integer
   in if fromInteger asInt == value
        then show asInt
        else show value

dropEmpty :: [[Text]] -> [[Text]]
dropEmpty = filter (not . all T.null)

alignRows :: [[Text]] -> Either Text [[Text]]
alignRows [] = Right []
alignRows (header : rest) = do
  let trimmed = reverse $ dropWhile T.null $ reverse header
      n = length trimmed
      pad row = take n (row ++ repeat "")
      boolIdxs =
        [ idx
          | (idx, name) <- zip [0 :: Int ..] trimmed,
            T.toLower (T.strip name) `elem` boolColumns
        ]
      normalizeRow row =
        [ if idx `elem` boolIdxs then normalizeBoolText value else value
          | (idx, value) <- zip [0 :: Int ..] (pad row)
        ]
  when (n > maxTollUploadColumns) $
    Left $
      "xlsx sheet has more than " <> show maxTollUploadColumns <> " columns"
  when (any ((> n) . length) rest) $
    Left "xlsx data row has more columns than the header"
  pure $ trimmed : map normalizeRow rest
