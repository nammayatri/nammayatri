module Domain.Types.CommonDocumentData where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Aeson.Types as AT
import qualified Data.ByteString.Lazy as BSL
import Data.OpenApi (ToSchema)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime)
import qualified Domain.Types.DocumentVerificationConfig as DVC
import GHC.Generics (Generic)
import Kernel.External.Encryption (DbHash)
import Sequelize.SQLObject (SQLObject (..), ToSQLObject (..))
import Tools.OpenAPIInstances ()
import Prelude

data TaxDetailsDocumentData = TaxDetailsDocumentData
  { identifierNumber :: T.Text,
    expiryDate :: Maybe UTCTime
  }
  deriving (Show, Eq, Ord, Generic, A.ToJSON, A.FromJSON, ToSchema)

data BusinessDocumentData = BusinessDocumentData
  { identifierNumber :: T.Text,
    expiryDate :: Maybe UTCTime
  }
  deriving (Show, Eq, Ord, Generic, A.ToJSON, A.FromJSON, ToSchema)

data VehicleFrontDocumentData = VehicleFrontDocumentData
  { rcId :: T.Text
  }
  deriving (Show, Eq, Ord, Generic, A.ToJSON, A.FromJSON, ToSchema)

data VehicleFrontInteriorDocumentData = VehicleFrontInteriorDocumentData
  { rcId :: T.Text
  }
  deriving (Show, Eq, Ord, Generic, A.ToJSON, A.FromJSON, ToSchema)

data VehicleBackInteriorDocumentData = VehicleBackInteriorDocumentData
  { rcId :: T.Text
  }
  deriving (Show, Eq, Ord, Generic, A.ToJSON, A.FromJSON, ToSchema)

data EncryptedDocumentValue = EncryptedDocumentValue
  { encrypted :: T.Text,
    hash :: DbHash
  }
  deriving (Show, Eq, Ord, Generic, A.ToJSON, A.FromJSON, ToSchema)

data UdyamDocumentData = UdyamDocumentData
  { udyamNumber :: EncryptedDocumentValue,
    enterpriseName :: Maybe T.Text,
    enterpriseType :: Maybe T.Text,
    verificationProvider :: Maybe T.Text,
    extraFields :: Maybe A.Value
  }
  deriving (Show, Eq, Ord, Generic, ToSchema)

instance A.ToJSON UdyamDocumentData where
  toJSON d = withExtraFields d.extraFields (A.genericToJSON A.defaultOptions d)

instance A.FromJSON UdyamDocumentData where
  parseJSON = parseKeepingExtraFields (A.genericToJSON A.defaultOptions) (A.genericParseJSON A.defaultOptions)

data PanDocumentData = PanDocumentData
  { panNumber :: EncryptedDocumentValue,
    panType :: Maybe T.Text,
    nameOnCard :: Maybe T.Text,
    nameOnGovtDB :: Maybe T.Text,
    dateOfBirth :: Maybe UTCTime,
    verifiedBy :: Maybe T.Text,
    extraFields :: Maybe A.Value
  }
  deriving (Show, Eq, Ord, Generic, ToSchema)

instance A.ToJSON PanDocumentData where
  toJSON d = withExtraFields d.extraFields (A.genericToJSON A.defaultOptions d)

instance A.FromJSON PanDocumentData where
  parseJSON = parseKeepingExtraFields (A.genericToJSON A.defaultOptions) (A.genericParseJSON A.defaultOptions)

data GstDocumentData = GstDocumentData
  { gstNumber :: EncryptedDocumentValue,
    legalName :: Maybe T.Text,
    tradeName :: Maybe T.Text,
    address :: Maybe T.Text,
    constitutionOfBusiness :: Maybe T.Text,
    typeOfRegistration :: Maybe T.Text,
    panNumber :: Maybe T.Text,
    dateOfLiability :: Maybe UTCTime,
    validFrom :: Maybe UTCTime,
    validUpto :: Maybe UTCTime,
    isProvisional :: Maybe Bool,
    pincode :: Maybe T.Text,
    stateName :: Maybe T.Text,
    verifiedBy :: Maybe T.Text,
    extraFields :: Maybe A.Value
  }
  deriving (Show, Eq, Ord, Generic, ToSchema)

instance A.ToJSON GstDocumentData where
  toJSON d = withExtraFields d.extraFields (A.genericToJSON A.defaultOptions d)

instance A.FromJSON GstDocumentData where
  parseJSON = parseKeepingExtraFields (A.genericToJSON A.defaultOptions) (A.genericParseJSON A.defaultOptions)

data AadhaarDocumentData = AadhaarDocumentData
  { aadhaarNumber :: Maybe EncryptedDocumentValue,
    maskedAadhaarNumber :: Maybe T.Text,
    nameOnCard :: Maybe T.Text,
    dateOfBirth :: Maybe T.Text,
    driverGender :: Maybe T.Text,
    address :: Maybe T.Text,
    extraFields :: Maybe A.Value
  }
  deriving (Show, Eq, Ord, Generic, ToSchema)

instance A.ToJSON AadhaarDocumentData where
  toJSON d = withExtraFields d.extraFields (A.genericToJSON A.defaultOptions d)

instance A.FromJSON AadhaarDocumentData where
  parseJSON = withOwnKey "aadhaarNumber" (parseKeepingExtraFields (A.genericToJSON A.defaultOptions) (A.genericParseJSON A.defaultOptions))

data DlDocumentData = DlDocumentData
  { licenseNumber :: Maybe EncryptedDocumentValue,
    driverName :: Maybe T.Text,
    driverDob :: Maybe UTCTime,
    licenseExpiry :: Maybe UTCTime,
    classOfVehicles :: Maybe [T.Text],
    dateOfIssue :: Maybe UTCTime,
    vehicleCategory :: Maybe T.Text,
    extraFields :: Maybe A.Value
  }
  deriving (Show, Eq, Ord, Generic, ToSchema)

instance A.ToJSON DlDocumentData where
  toJSON d = withExtraFields d.extraFields (A.genericToJSON A.defaultOptions d)

instance A.FromJSON DlDocumentData where
  parseJSON = withOwnKey "licenseNumber" (parseKeepingExtraFields (A.genericToJSON A.defaultOptions) (A.genericParseJSON A.defaultOptions))

data PermitDocumentData = PermitDocumentData
  { permitNumber :: EncryptedDocumentValue,
    permitExpiry :: UTCTime,
    regionCovered :: T.Text,
    issueDate :: Maybe UTCTime,
    nameOfPermitHolder :: Maybe T.Text,
    purposeOfJourney :: Maybe T.Text,
    extraFields :: Maybe A.Value
  }
  deriving (Show, Eq, Ord, Generic, ToSchema)

instance A.ToJSON PermitDocumentData where
  toJSON d = withExtraFields d.extraFields (A.genericToJSON A.defaultOptions d)

instance A.FromJSON PermitDocumentData where
  parseJSON = parseKeepingExtraFields (A.genericToJSON A.defaultOptions) (A.genericParseJSON A.defaultOptions)

data PucDocumentData = PucDocumentData
  { pucNumber :: Maybe EncryptedDocumentValue,
    pucExpiry :: UTCTime,
    testDate :: Maybe UTCTime,
    extraFields :: Maybe A.Value
  }
  deriving (Show, Eq, Ord, Generic, ToSchema)

instance A.ToJSON PucDocumentData where
  toJSON d = withExtraFields d.extraFields (A.genericToJSON A.defaultOptions d)

instance A.FromJSON PucDocumentData where
  parseJSON = withOwnKey "pucNumber" (parseKeepingExtraFields (A.genericToJSON A.defaultOptions) (A.genericParseJSON A.defaultOptions))

data InsuranceDocumentData = InsuranceDocumentData
  { policyNumber :: EncryptedDocumentValue,
    policyExpiry :: UTCTime,
    policyProvider :: T.Text,
    insuredName :: Maybe T.Text,
    issueDate :: Maybe UTCTime,
    limitsOfLiability :: Maybe T.Text,
    extraFields :: Maybe A.Value
  }
  deriving (Show, Eq, Ord, Generic, ToSchema)

instance A.ToJSON InsuranceDocumentData where
  toJSON d = withExtraFields d.extraFields (A.genericToJSON A.defaultOptions d)

instance A.FromJSON InsuranceDocumentData where
  parseJSON = parseKeepingExtraFields (A.genericToJSON A.defaultOptions) (A.genericParseJSON A.defaultOptions)

data FitnessDocumentData = FitnessDocumentData
  { applicationNumber :: EncryptedDocumentValue,
    fitnessExpiry :: UTCTime,
    categoryOfVehicle :: Maybe T.Text,
    inspectingAuthority :: Maybe T.Text,
    inspectingOn :: Maybe UTCTime,
    nextInspectionDate :: Maybe UTCTime,
    receiptDate :: Maybe UTCTime,
    extraFields :: Maybe A.Value
  }
  deriving (Show, Eq, Ord, Generic, ToSchema)

instance A.ToJSON FitnessDocumentData where
  toJSON d = withExtraFields d.extraFields (A.genericToJSON A.defaultOptions d)

instance A.FromJSON FitnessDocumentData where
  parseJSON = parseKeepingExtraFields (A.genericToJSON A.defaultOptions) (A.genericParseJSON A.defaultOptions)

data NocDocumentData = NocDocumentData
  { nocNumber :: EncryptedDocumentValue,
    nocExpiry :: UTCTime,
    extraFields :: Maybe A.Value
  }
  deriving (Show, Eq, Ord, Generic, ToSchema)

instance A.ToJSON NocDocumentData where
  toJSON d = withExtraFields d.extraFields (A.genericToJSON A.defaultOptions d)

instance A.FromJSON NocDocumentData where
  parseJSON = parseKeepingExtraFields (A.genericToJSON A.defaultOptions) (A.genericParseJSON A.defaultOptions)

withOwnKey :: T.Text -> (A.Value -> AT.Parser a) -> A.Value -> AT.Parser a
withOwnKey key parse value = case value of
  A.Object fields | AKM.member (AK.fromText key) fields -> parse value
  _ -> fail ("documentData has no " <> T.unpack key)

extraFieldsKey :: AK.Key
extraFieldsKey = AK.fromText "extraFields"

extraFieldsObject :: Maybe A.Value -> A.Object
extraFieldsObject = \case
  Just (A.Object fields) -> fields
  _ -> AKM.empty

nonEmptyExtraFields :: A.Object -> Maybe A.Value
nonEmptyExtraFields fields = if AKM.null fields then Nothing else Just (A.Object fields)

withExtraFields :: Maybe A.Value -> A.Value -> A.Value
withExtraFields extras = \case
  A.Object known -> A.Object (AKM.union (AKM.delete extraFieldsKey known) (extraFieldsObject extras))
  other -> other

parseKeepingExtraFields :: (a -> A.Value) -> (A.Value -> AT.Parser a) -> A.Value -> AT.Parser a
parseKeepingExtraFields encodeKnown parse value = case value of
  A.Object given -> do
    parsed <- parse (A.Object (AKM.delete extraFieldsKey given))
    let known = case encodeKnown parsed of
          A.Object fields -> AKM.delete extraFieldsKey fields
          _ -> AKM.empty
        extras = AKM.difference given known
    if AKM.null extras
      then pure parsed
      else parse (A.Object (AKM.insert extraFieldsKey (A.Object extras) given))
  _ -> parse value

data CommonDocumentData
  = TaxDetailsDocument TaxDetailsDocumentData (Maybe A.Value)
  | BusinessLicenseDocument BusinessDocumentData (Maybe A.Value)
  | VehicleFrontDocument VehicleFrontDocumentData (Maybe A.Value)
  | VehicleFrontInteriorDocument VehicleFrontInteriorDocumentData (Maybe A.Value)
  | VehicleBackInteriorDocument VehicleBackInteriorDocumentData (Maybe A.Value)
  | UdyamData UdyamDocumentData
  | PanData PanDocumentData
  | GstData GstDocumentData
  | AadhaarData AadhaarDocumentData
  | DriverLicenseData DlDocumentData
  | PermitData PermitDocumentData
  | PucData PucDocumentData
  | InsuranceData InsuranceDocumentData
  | FitnessData FitnessDocumentData
  | NocData NocDocumentData
  | GenericData A.Value
  deriving (Show, Eq, Ord, Generic, A.ToJSON, A.FromJSON, ToSchema)

pattern TaxDetailsData :: TaxDetailsDocumentData -> CommonDocumentData
pattern TaxDetailsData d <-
  TaxDetailsDocument d _
  where
    TaxDetailsData d = TaxDetailsDocument d Nothing

pattern BusinessLicenseData :: BusinessDocumentData -> CommonDocumentData
pattern BusinessLicenseData d <-
  BusinessLicenseDocument d _
  where
    BusinessLicenseData d = BusinessLicenseDocument d Nothing

pattern VehicleFrontData :: VehicleFrontDocumentData -> CommonDocumentData
pattern VehicleFrontData d <-
  VehicleFrontDocument d _
  where
    VehicleFrontData d = VehicleFrontDocument d Nothing

pattern VehicleFrontInteriorData :: VehicleFrontInteriorDocumentData -> CommonDocumentData
pattern VehicleFrontInteriorData d <-
  VehicleFrontInteriorDocument d _
  where
    VehicleFrontInteriorData d = VehicleFrontInteriorDocument d Nothing

pattern VehicleBackInteriorData :: VehicleBackInteriorDocumentData -> CommonDocumentData
pattern VehicleBackInteriorData d <-
  VehicleBackInteriorDocument d _
  where
    VehicleBackInteriorData d = VehicleBackInteriorDocument d Nothing

{-# COMPLETE TaxDetailsData, BusinessLicenseData, VehicleFrontData, VehicleFrontInteriorData, VehicleBackInteriorData, UdyamData, PanData, GstData, AadhaarData, DriverLicenseData, PermitData, PucData, InsuranceData, FitnessData, NocData, GenericData #-}

instance {-# OVERLAPPING #-} ToSQLObject CommonDocumentData where
  convertToSQLObject = SQLObjectValue . TE.decodeUtf8 . BSL.toStrict . A.encode

isOwnVerifiedData :: CommonDocumentData -> Bool
isOwnVerifiedData = \case
  PanData _ -> True
  GstData _ -> True
  UdyamData _ -> True
  AadhaarData _ -> True
  DriverLicenseData _ -> True
  PermitData _ -> True
  PucData _ -> True
  InsuranceData _ -> True
  FitnessData _ -> True
  NocData _ -> True
  _ -> False

verifiedFormatDocumentTypes :: [DVC.DocumentType]
verifiedFormatDocumentTypes = [DVC.UDYAMCertificate, DVC.PanCard, DVC.GSTCertificate, DVC.AadhaarCard, DVC.DriverLicense, DVC.VehiclePermit, DVC.VehiclePUC, DVC.VehicleFitnessCertificate, DVC.VehicleNOC]

parseCommonDocumentDataByType :: DVC.DocumentType -> T.Text -> Either T.Text CommonDocumentData
parseCommonDocumentDataByType docType raw = case docType of
  DVC.TAXDetails -> withLeftoverFields TaxDetailsDocument
  DVC.BusinessLicense -> withLeftoverFields BusinessLicenseDocument
  DVC.VehicleFront -> withLeftoverFields VehicleFrontDocument
  DVC.VehicleFrontInterior -> withLeftoverFields VehicleFrontInteriorDocument
  DVC.VehicleBackInterior -> withLeftoverFields VehicleBackInteriorDocument
  DVC.UDYAMCertificate -> typedOrReject UdyamData
  DVC.PanCard -> typedOrReject PanData
  DVC.GSTCertificate -> typedOrReject GstData
  DVC.AadhaarCard -> typedOrReject AadhaarData
  DVC.DriverLicense -> typedOrReject DriverLicenseData
  DVC.VehiclePermit -> typedOrReject PermitData
  DVC.VehiclePUC -> typedOrReject PucData
  DVC.VehicleInsurance -> typedOrReject InsuranceData
  DVC.VehicleFitnessCertificate -> typedOrReject FitnessData
  DVC.VehicleNOC -> typedOrReject NocData
  _ -> Right (rawCommonDocumentData raw)
  where
    decoded :: A.FromJSON a => Either T.Text a
    decoded = case A.eitherDecodeStrict (TE.encodeUtf8 raw) of
      Right a -> Right a
      Left err -> Left ("documentData does not match the expected shape for " <> T.pack (show docType) <> ": " <> T.pack err)
    typedOrReject :: A.FromJSON a => (a -> CommonDocumentData) -> Either T.Text CommonDocumentData
    typedOrReject mk = mk <$> decoded
    withLeftoverFields :: (A.ToJSON a, A.FromJSON a) => (a -> Maybe A.Value -> CommonDocumentData) -> Either T.Text CommonDocumentData
    withLeftoverFields mk = do
      a <- decoded
      pure $ case (documentValue (rawCommonDocumentData raw), A.toJSON a) of
        (A.Object given, A.Object known) -> mk a (nonEmptyExtraFields (AKM.difference given known))
        _ -> mk a Nothing

parseCommonDocumentDataSafe :: DVC.DocumentType -> T.Text -> CommonDocumentData
parseCommonDocumentDataSafe docType raw = case parseCommonDocumentDataByType docType raw of
  Right a -> a
  Left _ -> rawCommonDocumentData raw

rawCommonDocumentData :: T.Text -> CommonDocumentData
rawCommonDocumentData raw = case A.eitherDecodeStrict (TE.encodeUtf8 raw) of
  Right v -> GenericData v
  Left _ -> GenericData (A.String raw)

documentValue :: CommonDocumentData -> A.Value
documentValue = \case
  TaxDetailsDocument d extras -> withExtraFields extras (A.toJSON d)
  BusinessLicenseDocument d extras -> withExtraFields extras (A.toJSON d)
  VehicleFrontDocument d extras -> withExtraFields extras (A.toJSON d)
  VehicleFrontInteriorDocument d extras -> withExtraFields extras (A.toJSON d)
  VehicleBackInteriorDocument d extras -> withExtraFields extras (A.toJSON d)
  UdyamData d -> A.toJSON d
  PanData d -> A.toJSON d
  GstData d -> A.toJSON d
  AadhaarData d -> A.toJSON d
  DriverLicenseData d -> A.toJSON d
  PermitData d -> A.toJSON d
  PucData d -> A.toJSON d
  InsuranceData d -> A.toJSON d
  FitnessData d -> A.toJSON d
  NocData d -> A.toJSON d
  GenericData v -> v

renderCommonDocumentData :: CommonDocumentData -> T.Text
renderCommonDocumentData documentData = case documentValue documentData of
  A.String t -> t
  v -> TE.decodeUtf8 (BSL.toStrict (A.encode v))

extraFieldsOf :: CommonDocumentData -> A.Object
extraFieldsOf = \case
  TaxDetailsDocument _ extras -> extraFieldsObject extras
  BusinessLicenseDocument _ extras -> extraFieldsObject extras
  VehicleFrontDocument _ extras -> extraFieldsObject extras
  VehicleFrontInteriorDocument _ extras -> extraFieldsObject extras
  VehicleBackInteriorDocument _ extras -> extraFieldsObject extras
  UdyamData d -> extraFieldsObject d.extraFields
  PanData d -> extraFieldsObject d.extraFields
  GstData d -> extraFieldsObject d.extraFields
  AadhaarData d -> extraFieldsObject d.extraFields
  DriverLicenseData d -> extraFieldsObject d.extraFields
  PermitData d -> extraFieldsObject d.extraFields
  PucData d -> extraFieldsObject d.extraFields
  InsuranceData d -> extraFieldsObject d.extraFields
  FitnessData d -> extraFieldsObject d.extraFields
  NocData d -> extraFieldsObject d.extraFields
  GenericData _ -> AKM.empty

carryOverFields :: CommonDocumentData -> CommonDocumentData -> CommonDocumentData
carryOverFields _ new@(GenericData _) = new
carryOverFields previous new = case (documentValue new, documentValue previous) of
  (A.Object newFields, A.Object previousFields) ->
    let ownExtras = extraFieldsOf new
        known = AKM.difference newFields ownExtras
        extras = AKM.union ownExtras (AKM.difference previousFields known)
     in replaceExtraFields known extras new
  _ -> new

replaceExtraFields :: A.Object -> A.Object -> CommonDocumentData -> CommonDocumentData
replaceExtraFields known extras = \case
  TaxDetailsDocument d _ -> TaxDetailsDocument d (nonEmptyExtraFields extras)
  BusinessLicenseDocument d _ -> BusinessLicenseDocument d (nonEmptyExtraFields extras)
  VehicleFrontDocument d _ -> VehicleFrontDocument d (nonEmptyExtraFields extras)
  VehicleFrontInteriorDocument d _ -> VehicleFrontInteriorDocument d (nonEmptyExtraFields extras)
  VehicleBackInteriorDocument d _ -> VehicleBackInteriorDocument d (nonEmptyExtraFields extras)
  UdyamData d -> UdyamData (reparsed d)
  PanData d -> PanData (reparsed d)
  GstData d -> GstData (reparsed d)
  AadhaarData d -> AadhaarData (reparsed d)
  DriverLicenseData d -> DriverLicenseData (reparsed d)
  PermitData d -> PermitData (reparsed d)
  PucData d -> PucData (reparsed d)
  InsuranceData d -> InsuranceData (reparsed d)
  FitnessData d -> FitnessData (reparsed d)
  NocData d -> NocData (reparsed d)
  GenericData v -> GenericData v
  where
    reparsed :: A.FromJSON a => a -> a
    reparsed d = case A.fromJSON (A.Object (AKM.union known extras)) of
      A.Success withExtras -> withExtras
      A.Error _ -> d
