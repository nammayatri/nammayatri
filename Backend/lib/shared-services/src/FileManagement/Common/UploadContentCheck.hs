module FileManagement.Common.UploadContentCheck
  ( DetectedContent (..),
    UploadContentProblem (..),
    detectContent,
    fitsFileType,
    uploadContentProblem,
    problemMessage,
    rejectOrLog,
    checkUploadContent,
    pdfActiveContentFinding,
    containsPdfName,
  )
where

import qualified AWS.S3 as S3
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.Word (Word8)
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Utils.Common

data DetectedContent
  = JPEG
  | PNG
  | GIF
  | WEBP
  | HEIF
  | PDF
  | ISOMedia
  | Matroska
  | Ogg
  | WAV
  | MPEGAudio
  | AVI
  | MPEGVideo
  deriving (Show, Eq)

data UploadContentProblem
  = UnrecognizedContent
  | ContentNotAllowed S3.FileType DetectedContent
  | PdfActiveContent BS.ByteString
  deriving (Show, Eq)

detectContent :: BS.ByteString -> Maybe DetectedContent
detectContent bs
  | "\xFF\xD8\xFF" `BS.isPrefixOf` bs = Just JPEG
  | "\x89\x50\x4E\x47\x0D\x0A\x1A\x0A" `BS.isPrefixOf` bs = Just PNG
  | "GIF87a" `BS.isPrefixOf` bs || "GIF89a" `BS.isPrefixOf` bs = Just GIF
  | "%PDF-" `BS.isPrefixOf` bs = Just PDF
  | "RIFF" `BS.isPrefixOf` bs = case riffForm of
    "WEBP" -> Just WEBP
    "WAVE" -> Just WAV
    "AVI " -> Just AVI
    _ -> Nothing
  | "\x1A\x45\xDF\xA3" `BS.isPrefixOf` bs = Just Matroska
  | "OggS" `BS.isPrefixOf` bs = Just Ogg
  | "ID3" `BS.isPrefixOf` bs = Just MPEGAudio
  | "\x00\x00\x01\xBA" `BS.isPrefixOf` bs || "\x00\x00\x01\xB3" `BS.isPrefixOf` bs = Just MPEGVideo
  | plausibleIsoStart && isoBox == "ftyp" = Just $ if isoBrand `elem` heifBrands then HEIF else ISOMedia
  | plausibleIsoStart && isoBox `elem` ["moov", "mdat", "wide", "free", "skip"] = Just ISOMedia
  | isMpegAudioFrame = Just MPEGAudio
  | otherwise = Nothing
  where
    riffForm = BS.take 4 (BS.drop 8 bs)
    isoBox = BS.take 4 (BS.drop 4 bs)
    isoBrand = BS.take 4 (BS.drop 8 bs)
    heifBrands = ["heic", "heix", "hevc", "hevx", "heim", "heis", "mif1", "msf1", "avif", "avis"]
    plausibleIsoStart = BS.length bs >= 8 && BS.index bs 0 == 0x00
    isMpegAudioFrame = case BS.unpack (BS.take 3 bs) of
      [0xFF, b1, b2] -> (b1 .&. 0xF0) == 0xF0 && validMpegFrame b1 b2
      _ -> False
    validMpegFrame b1 b2
      | (b1 .&. 0x06) == 0x00 = (b2 .&. 0x3C) /= 0x3C
      | otherwise =
        (b1 .&. 0x18) /= 0x08
          && (b2 .&. 0xF0) /= 0xF0
          && (b2 .&. 0xF0) /= 0x00
          && (b2 .&. 0x0C) /= 0x0C

fitsFileType :: S3.FileType -> DetectedContent -> Bool
fitsFileType fileType content = case fileType of
  S3.Image -> content `elem` [JPEG, PNG, GIF, WEBP, HEIF]
  S3.PDF -> content == PDF
  S3.Audio -> content `elem` [ISOMedia, Matroska, Ogg, WAV, MPEGAudio]
  S3.Video -> content `elem` [ISOMedia, Matroska, AVI, MPEGVideo]
  _ -> False

uploadContentProblem :: S3.FileType -> BS.ByteString -> Maybe UploadContentProblem
uploadContentProblem fileType content = case detectContent content of
  Nothing -> Just UnrecognizedContent
  Just detected
    | not (fitsFileType fileType detected) -> Just (ContentNotAllowed fileType detected)
    | detected == PDF -> PdfActiveContent <$> pdfActiveContentFinding content
    | otherwise -> Nothing

problemMessage :: UploadContentProblem -> Text
problemMessage = \case
  UnrecognizedContent -> "Unsupported file. Only image, audio, video and PDF files are accepted."
  ContentNotAllowed fileType _ -> "The uploaded file content does not match its declared type " <> show fileType <> "."
  PdfActiveContent _ -> "This PDF contains scripts, embedded files or interactive forms and cannot be accepted. Please upload a plain document."

rejectOrLog :: (MonadThrow m, Log m) => Bool -> Text -> UploadContentProblem -> m ()
rejectOrLog enforce source problem
  | enforce = throwError $ InvalidRequest (problemMessage problem)
  | otherwise = logWarning $ "UploadContentCheck:shadow: " <> source <> " would have rejected the upload: " <> show problem

checkUploadContent :: (MonadThrow m, Log m) => Bool -> Text -> S3.FileType -> BS.ByteString -> m ()
checkUploadContent enforce source fileType content =
  whenJust (uploadContentProblem fileType content) (rejectOrLog enforce source)

-- | PDF names that make a viewer do something other than display a page. A scanned certificate
-- has no reason to carry any of these, and each is a documented execution or exfiltration vector.
--
-- Deliberately excludes @/OpenAction@ and @/AA@: both are routinely present in benign documents
-- to set an initial zoom or page, and are only dangerous when they reference a @/JavaScript@
-- action, which is itself on this list. Also excludes @/URI@, which is an ordinary hyperlink.
pdfActiveContentNames :: [BS.ByteString]
pdfActiveContentNames =
  [ "/JavaScript",
    "/JS",
    "/Launch",
    "/EmbeddedFile",
    "/EmbeddedFiles",
    "/XFA",
    "/RichMedia",
    "/SubmitForm",
    "/ImportData"
  ]

-- | The first active-content name present in a PDF, if any.
--
-- Best effort by construction. PDF allows these names to live inside a compressed object stream
-- (@/ObjStm@ with a @/FlateDecode@ filter), where a raw byte scan cannot see them; that limit
-- remains. Names are matched token by token: each @/@-prefixed name token is isolated on the raw
-- bytes, its @#XX@ hex escapes decoded, and the whole decoded name compared for equality. So
-- @/J#53@ is caught as @/JS@, while a benign name carrying an escaped delimiter such as
-- @/JS#20Name@ (which is the single name @/JS Name@) is not mistaken for @/JS@. It raises the cost
-- of the attack; it does not make a stored PDF trustworthy, so the viewer rendering these must
-- still treat them as untrusted.
pdfActiveContentFinding :: BS.ByteString -> Maybe BS.ByteString
pdfActiveContentFinding bs =
  let names = map decodePdfNameHexEscapes (pdfNameTokens bs)
   in find (`elem` names) pdfActiveContentNames

-- | Whether a PDF contains @name@ as a complete name token (after decoding @#XX@ escapes). The
-- exact match on the whole decoded token is what keeps @/JS@ from matching @/JSName@ or the benign
-- escaped-delimiter name @/JS#20Name@.
containsPdfName :: BS.ByteString -> BS.ByteString -> Bool
containsPdfName name bs = name `elem` map decodePdfNameHexEscapes (pdfNameTokens bs)

-- | Split PDF content into its name tokens: each @/@ starts a name that runs over regular
-- characters until the next PDF whitespace or delimiter (ISO 32000-1 tables 1 and 2). @#XX@ escape
-- bytes are regular characters, so they stay inside the token for 'decodePdfNameHexEscapes'.
pdfNameTokens :: BS.ByteString -> [BS.ByteString]
pdfNameTokens = go
  where
    go bs = case BS.elemIndex 0x2F bs of -- 0x2F = '/'
      Nothing -> []
      Just i ->
        let (nameChars, rest) = BS.span (not . isPdfDelimiter) (BS.drop (i + 1) bs)
         in BS.cons 0x2F nameChars : go rest
    isPdfDelimiter c = c `BS.elem` "\0\t\n\f\r ()<>[]{}/%"

-- | Decode PDF name hex escapes (@#@ followed by two hex digits) to the byte they denote, so a name
-- written as @/J#61vaScript@ is scanned as @/JavaScript@. A @#@ that is not followed by two hex
-- digits is left as-is, so literal names pass through unchanged.
decodePdfNameHexEscapes :: BS.ByteString -> BS.ByteString
decodePdfNameHexEscapes bs = case BS.split 0x23 bs of -- 0x23 = '#'
  [] -> bs
  (firstChunk : rest) -> BS.concat (firstChunk : map decodeChunk rest)
  where
    decodeChunk chunk
      | BS.length chunk >= 2,
        Just hi <- hexVal (BS.index chunk 0),
        Just lo <- hexVal (BS.index chunk 1) =
        BS.cons (fromIntegral (hi * 16 + lo)) (BS.drop 2 chunk)
      | otherwise = BS.cons 0x23 chunk
    hexVal :: Word8 -> Maybe Int
    hexVal w
      | w >= 0x30 && w <= 0x39 = Just (fromIntegral w - 0x30)
      | w >= 0x41 && w <= 0x46 = Just (fromIntegral w - 0x41 + 10)
      | w >= 0x61 && w <= 0x66 = Just (fromIntegral w - 0x61 + 10)
      | otherwise = Nothing
