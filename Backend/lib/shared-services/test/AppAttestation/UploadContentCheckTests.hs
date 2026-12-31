module UploadContentCheckTests (uploadContentCheckTests) where

import qualified AWS.S3 as S3
import qualified Data.ByteString as BS
import FileManagement.Common.UploadContentCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Prelude

uploadContentCheckTests :: TestTree
uploadContentCheckTests =
  testGroup
    "UploadContentCheck"
    [ testDetectContent,
      testUploadContentProblem,
      testPdfActiveContent
    ]

jpeg, png, gif, webp, heic, mp4, m4a, legacyMov, freeMov, webm, ogg, wav, mp3WithTag, mp3Frame, mpeg25Frame, aacAdts, avi, mpegVideo, plainPdf, pdfWithScript, pdfWithHexScript, pdfWithHexJs, pdfWithEscapedDelimiterName, pdfWithLiteralHash, textAsIsoAtom, mpegFalseFrame, textFile, htmlFile :: BS.ByteString
jpeg = BS.pack [0xFF, 0xD8, 0xFF, 0xE0, 0x00, 0x10] <> "JFIF"
png = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, 0x00, 0x00, 0x00, 0x0D] <> "IHDR"
gif = "GIF89a" <> BS.pack [0x01, 0x00]
webp = "RIFF" <> BS.pack [0x24, 0x00, 0x00, 0x00] <> "WEBPVP8 "
heic = BS.pack [0x00, 0x00, 0x00, 0x18] <> "ftypheic" <> BS.pack [0x00, 0x00, 0x00, 0x00]
mp4 = BS.pack [0x00, 0x00, 0x00, 0x20] <> "ftypisom" <> BS.pack [0x00, 0x00, 0x02, 0x00]
m4a = BS.pack [0x00, 0x00, 0x00, 0x1C] <> "ftypM4A " <> BS.pack [0x00, 0x00, 0x00, 0x00]
legacyMov = BS.pack [0x00, 0x00, 0x00, 0x08] <> "wide" <> BS.pack [0x00, 0x00, 0x10, 0x00] <> "mdat"
freeMov = BS.pack [0x00, 0x00, 0x00, 0x08] <> "free" <> BS.pack [0x00, 0x00, 0x10, 0x00] <> "mdat"
webm = BS.pack [0x1A, 0x45, 0xDF, 0xA3, 0x9F, 0x42, 0x86, 0x81]
ogg = "OggS" <> BS.pack [0x00, 0x02]
wav = "RIFF" <> BS.pack [0x24, 0x00, 0x00, 0x00] <> "WAVEfmt "
mp3WithTag = "ID3" <> BS.pack [0x04, 0x00]
mp3Frame = BS.pack [0xFF, 0xFB, 0x90, 0x64]
mpeg25Frame = BS.pack [0xFF, 0xE3, 0x80, 0x00]
aacAdts = BS.pack [0xFF, 0xF1, 0x50, 0x80]
avi = "RIFF" <> BS.pack [0x24, 0x00, 0x00, 0x00] <> "AVI LIST"
mpegVideo = BS.pack [0x00, 0x00, 0x01, 0xBA, 0x44]
plainPdf = "%PDF-1.7\n1 0 obj\n<< /Type /Catalog /OpenAction [3 0 R /Fit] >>\nendobj\n%%EOF"
pdfWithScript = "%PDF-1.7\n1 0 obj\n<< /OpenAction << /S /JavaScript /JS (app.alert(1)) >> >>\nendobj\n%%EOF"
pdfWithHexScript = "%PDF-1.7\n<< /OpenAction << /S /J#61vaScript >> >>\n%%EOF"
pdfWithHexJs = "%PDF-1.7\n<< /S /J#53 >>\n%%EOF"
pdfWithEscapedDelimiterName = "%PDF-1.7\n<< /OpenAction << /S /JS#20Name >> >>\n%%EOF"
pdfWithLiteralHash = "%PDF-1.7\n<< /Title (a#zz b) >>\n%%EOF"
textAsIsoAtom = "The free lunch is not a movie file at all!!"
mpegFalseFrame = BS.pack [0xFF, 0xFE, 0x00, 0x11]
textFile = "hello, this is a text file renamed to .jpg"
htmlFile = "<html><script>alert(document.cookie)</script></html>"

testDetectContent :: TestTree
testDetectContent =
  testGroup
    "detectContent"
    [ testCase "JPEG" $ detectContent jpeg @?= Just JPEG,
      testCase "PNG" $ detectContent png @?= Just PNG,
      testCase "GIF" $ detectContent gif @?= Just GIF,
      testCase "WEBP" $ detectContent webp @?= Just WEBP,
      testCase "HEIC" $ detectContent heic @?= Just HEIF,
      testCase "MP4" $ detectContent mp4 @?= Just ISOMedia,
      testCase "M4A" $ detectContent m4a @?= Just ISOMedia,
      testCase "QuickTime without ftyp" $ detectContent legacyMov @?= Just ISOMedia,
      testCase "QuickTime starting with a free atom" $ detectContent freeMov @?= Just ISOMedia,
      testCase "WebM" $ detectContent webm @?= Just Matroska,
      testCase "Ogg" $ detectContent ogg @?= Just Ogg,
      testCase "WAV" $ detectContent wav @?= Just WAV,
      testCase "MP3 with ID3 tag" $ detectContent mp3WithTag @?= Just MPEGAudio,
      testCase "MP3 frame" $ detectContent mp3Frame @?= Just MPEGAudio,
      testCase "MPEG-2.5 frame (tagless)" $ detectContent mpeg25Frame @?= Just MPEGAudio,
      testCase "AAC ADTS" $ detectContent aacAdts @?= Just MPEGAudio,
      testCase "AVI" $ detectContent avi @?= Just AVI,
      testCase "MPEG program stream" $ detectContent mpegVideo @?= Just MPEGVideo,
      testCase "PDF" $ detectContent plainPdf @?= Just PDF,
      testCase "text file" $ detectContent textFile @?= Nothing,
      testCase "HTML file" $ detectContent htmlFile @?= Nothing,
      testCase "a text file whose bytes 4-7 spell 'free' is not read as ISO media" $ detectContent textAsIsoAtom @?= Nothing,
      testCase "an FF FE prefix with a reserved frame header is not MPEG audio" $ detectContent mpegFalseFrame @?= Nothing,
      testCase "empty file" $ detectContent "" @?= Nothing
    ]

testUploadContentProblem :: TestTree
testUploadContentProblem =
  testGroup
    "uploadContentProblem"
    [ testCase "a JPEG uploaded as an image is accepted" $ uploadContentProblem S3.Image jpeg @?= Nothing,
      testCase "a PNG uploaded as an image is accepted" $ uploadContentProblem S3.Image png @?= Nothing,
      testCase "a HEIC uploaded as an image is accepted" $ uploadContentProblem S3.Image heic @?= Nothing,
      testCase "a text file renamed to an image is rejected" $ uploadContentProblem S3.Image textFile @?= Just UnrecognizedContent,
      testCase "an HTML file renamed to an image is rejected" $ uploadContentProblem S3.Image htmlFile @?= Just UnrecognizedContent,
      testCase "an empty file is rejected" $ uploadContentProblem S3.Image "" @?= Just UnrecognizedContent,
      testCase "a PDF uploaded as an image is rejected" $ uploadContentProblem S3.Image plainPdf @?= Just (ContentNotAllowed S3.Image PDF),
      testCase "a JPEG uploaded as a PDF is rejected" $ uploadContentProblem S3.PDF jpeg @?= Just (ContentNotAllowed S3.PDF JPEG),
      testCase "a text file renamed to a PDF is rejected" $ uploadContentProblem S3.PDF textFile @?= Just UnrecognizedContent,
      testCase "a plain PDF is accepted" $ uploadContentProblem S3.PDF plainPdf @?= Nothing,
      testCase "a PDF carrying JavaScript is rejected" $ uploadContentProblem S3.PDF pdfWithScript @?= Just (PdfActiveContent "/JavaScript"),
      testCase "a PDF with a hex-escaped JavaScript action is rejected" $ uploadContentProblem S3.PDF pdfWithHexScript @?= Just (PdfActiveContent "/JavaScript"),
      testCase "a benign PDF with an escaped-delimiter name is accepted" $ uploadContentProblem S3.PDF pdfWithEscapedDelimiterName @?= Nothing,
      testCase "an M4A recording is accepted as audio" $ uploadContentProblem S3.Audio m4a @?= Nothing,
      testCase "an MP3 is accepted as audio" $ uploadContentProblem S3.Audio mp3Frame @?= Nothing,
      testCase "an AAC stream is accepted as audio" $ uploadContentProblem S3.Audio aacAdts @?= Nothing,
      testCase "a WebM recording is accepted as audio" $ uploadContentProblem S3.Audio webm @?= Nothing,
      testCase "a WAV is accepted as audio" $ uploadContentProblem S3.Audio wav @?= Nothing,
      testCase "a JPEG uploaded as audio is rejected" $ uploadContentProblem S3.Audio jpeg @?= Just (ContentNotAllowed S3.Audio JPEG),
      testCase "an MP4 is accepted as video" $ uploadContentProblem S3.Video mp4 @?= Nothing,
      testCase "a QuickTime movie is accepted as video" $ uploadContentProblem S3.Video legacyMov @?= Nothing,
      testCase "a free-atom QuickTime is accepted as video" $ uploadContentProblem S3.Video freeMov @?= Nothing,
      testCase "an AVI is accepted as video" $ uploadContentProblem S3.Video avi @?= Nothing,
      testCase "an MPEG video is accepted as video" $ uploadContentProblem S3.Video mpegVideo @?= Nothing,
      testCase "a WAV uploaded as video is rejected" $ uploadContentProblem S3.Video wav @?= Just (ContentNotAllowed S3.Video WAV),
      testCase "a text file with a free-atom name is rejected as video" $ uploadContentProblem S3.Video textAsIsoAtom @?= Just UnrecognizedContent,
      testCase "a file type that is only a link is never accepted as an upload" $ uploadContentProblem S3.ImageLink jpeg @?= Just (ContentNotAllowed S3.ImageLink JPEG)
    ]

testPdfActiveContent :: TestTree
testPdfActiveContent =
  testGroup
    "pdfActiveContentFinding"
    [ testCase "a plain PDF with an OpenAction to a page has nothing active" $ pdfActiveContentFinding plainPdf @?= Nothing,
      testCase "a PDF with a JavaScript action is found" $ pdfActiveContentFinding pdfWithScript @?= Just "/JavaScript",
      testCase "a /JSName key is not mistaken for /JS" $ pdfActiveContentFinding "%PDF-1.7\n<< /JSName (x) >>" @?= Nothing,
      testCase "an embedded file is found" $ pdfActiveContentFinding "%PDF-1.7\n<< /Type /EmbeddedFile >>" @?= Just "/EmbeddedFile",
      testCase "a hex-escaped /JavaScript name is decoded and found" $ pdfActiveContentFinding pdfWithHexScript @?= Just "/JavaScript",
      testCase "an obfuscated /J#53 is decoded to /JS and found" $ pdfActiveContentFinding pdfWithHexJs @?= Just "/JS",
      testCase "a benign /JS#20Name (/JS Name) is not mistaken for /JS" $ pdfActiveContentFinding pdfWithEscapedDelimiterName @?= Nothing,
      testCase "a lone # that is not a hex escape is left alone" $ pdfActiveContentFinding pdfWithLiteralHash @?= Nothing
    ]
