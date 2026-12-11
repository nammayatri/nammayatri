-- | Types shared by every permit type.
module SharedLogic.Permit.Types where

import Data.Aeson (eitherDecode, encode)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.Char as Char
import Data.OpenApi (ToSchema (..), fromAesonOptions, genericDeclareNamedSchema)
import qualified Data.Text as T
import qualified Domain.Types.DocumentVerificationConfig as DVC
import Kernel.Beam.Lib.UtilsTH (mkBeamInstancesForEnumAndList)
import Kernel.Prelude
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import Kernel.Utils.TH (mkHttpInstancesForEnum)

type PermitFlow m r = (MonadFlow m, EsqDBFlow m r, CacheFlow m r, MonadMask m)

-- | The kinds of permit. Written by hand because, while there is only one kind, the
-- derived JSON of a single-constructor type is an empty array instead of its name.
data PermitType = PICNIC
  deriving (Eq, Ord, Show, Read, Generic, ToParamSchema)

permitTypeJson :: A.Options
permitTypeJson = A.defaultOptions {A.tagSingleConstructors = True}

instance ToJSON PermitType where
  toJSON = A.genericToJSON permitTypeJson

instance FromJSON PermitType where
  parseJSON = A.genericParseJSON permitTypeJson

instance ToSchema PermitType where
  declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions permitTypeJson)

$(mkBeamInstancesForEnumAndList ''PermitType)

$(mkHttpInstancesForEnum ''PermitType)

-- | When a rule is checked: on the citizen's submission, on the official's decision, or at a checkpoint.
data PermitRuleStage = SUBMIT | REVIEW | SCAN
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, Enum, Bounded)

$(mkBeamInstancesForEnumAndList ''PermitRuleStage)

-- | What a matching rule does. FLAG marks a checkpoint for an intensified check.
data PermitRuleOutcome = BLOCK | ESCALATE | WARN | REQUIRE_DOCUMENT | FLAG
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, Enum, Bounded)

$(mkBeamInstancesForEnumAndList ''PermitRuleOutcome)

data EmergencyContact = EmergencyContact
  { name :: Text,
    number :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

-- | Why a step was stopped or flagged. A finding from a district rule carries the rule's
-- conditions, and the UI words it. A check written in code carries its own message.
data RuleFinding = RuleFinding
  { code :: Text,
    outcome :: PermitRuleOutcome,
    clause :: Maybe Text,
    conditions :: Maybe A.Value,
    message :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

-- | A check written in code that stops the step.
codeFinding :: Text -> Text -> Text -> RuleFinding
codeFinding code clause message = RuleFinding {code, outcome = BLOCK, clause = Just clause, conditions = Nothing, message = Just message}

data ScanResult = GREEN | AMBER | RED
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON, ToSchema)

-- | A document's media type and file extension, read from the file's own first bytes and
-- never from what the caller claims: a JPG or PNG photo, or a PDF.
documentFileType :: BS.ByteString -> Maybe (Text, Text)
documentFileType bytes
  | BS.pack [0xFF, 0xD8, 0xFF] `BS.isPrefixOf` bytes = Just ("image/jpeg", "jpg")
  | BS.pack [0x89, 0x50, 0x4E, 0x47] `BS.isPrefixOf` bytes = Just ("image/png", "png")
  | BS.pack [0x25, 0x50, 0x44, 0x46, 0x2D] `BS.isPrefixOf` bytes = Just ("application/pdf", "pdf")
  | otherwise = Nothing

isMobileNumber :: Text -> Bool
isMobileNumber mobile = T.length mobile == 10 && T.all Char.isDigit mobile && T.take 1 mobile `elem` ["6", "7", "8", "9"]

isOtpCode :: Text -> Bool
isOtpCode code = T.length code == 4 && T.all Char.isDigit code

documentPermitType :: PermitType -> DVC.DocumentPermitType
documentPermitType PICNIC = DVC.PICNIC

data PermitDocumentType
  = RC
  | INSURANCE
  | PUC
  | ROAD_TAX
  | FITNESS
  | VEHICLE_PERMIT
  | SPEED_LIMITER
  | DRIVING_LICENCE
  | CHALLAN_STATUS
  | APPLICANT_AADHAAR
  | DRIVER_AADHAAR
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema, Enum, Bounded)

$(mkHttpInstancesForEnum ''PermitDocumentType)

data PermitVerificationStatus = PENDING | VERIFIED | FAILED | UNAVAILABLE
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

-- | The driver app's document type each permit document is stored as.
toDocumentType :: PermitDocumentType -> DVC.DocumentType
toDocumentType = \case
  RC -> DVC.VehicleRegistrationCertificate
  INSURANCE -> DVC.VehicleInsurance
  PUC -> DVC.VehiclePUC
  ROAD_TAX -> DVC.RoadTax
  FITNESS -> DVC.VehicleFitnessCertificate
  VEHICLE_PERMIT -> DVC.VehiclePermit
  SPEED_LIMITER -> DVC.SpeedLimiter
  DRIVING_LICENCE -> DVC.DriverLicense
  CHALLAN_STATUS -> DVC.ChallanStatus
  APPLICANT_AADHAAR -> DVC.ApplicantAadhaar
  DRIVER_AADHAAR -> DVC.DriverAadhaar

fromDocumentType :: DVC.DocumentType -> Maybe PermitDocumentType
fromDocumentType documentType = find ((== documentType) . toDocumentType) [minBound .. maxBound]
