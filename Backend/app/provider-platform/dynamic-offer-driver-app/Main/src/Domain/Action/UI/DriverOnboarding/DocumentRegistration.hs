{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.DriverOnboarding.DocumentRegistration
  ( validateDocument,
    ValidateDocumentImageRequest (..),
    ValidateDocumentImageResponse (..),
    getOCRResultRC,
    getOCRResultDL,
    getOCRResultPAN,
  )
where

import qualified Data.Text as T
import qualified Domain.Action.UI.DriverOnboarding.DriverLicense as DL
import qualified Domain.Action.UI.DriverOnboarding.Image as Image
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.FleetOwnerDocumentVerificationConfig as Fields
import qualified Domain.Types.Image as Domain hiding (SelfieFetchStatus (..))
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as Person
import Domain.Types.VehicleCategory
import Environment
import qualified Kernel.External.Verification.Idfy.Types.Response as Fields
import qualified Kernel.External.Verification.Types as VT
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import SharedLogic.DriverOnboarding (convertUTCTimetoDate, isFleetRole, parseDateTime, preProcessDocumentIdentifier, removeSpaceAndDash)
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Image as QImage
import qualified Storage.Queries.Person as QPerson
import Tools.Error
import qualified Tools.OcrProviderResponse as OcrLog
import qualified Tools.Verification as Verification

data ValidateDocumentImageRequest = ValidateDocumentImageRequest
  { image :: Text,
    imageType :: DVC.DocumentType,
    vehicleCategory :: Maybe VehicleCategory,
    allowOperatorSwitch :: Maybe Bool
  }
  deriving (Generic, ToSchema, ToJSON, FromJSON)

data ValidateDocumentImageResponse = ValidateDocumentImageResponse
  { imageId :: Id Domain.Image,
    documentNumber :: Maybe Text,
    dateOfBirth :: Maybe Text,
    nameOnCard :: Maybe Text,
    isVerified :: Bool,
    -- | RC-specific OCR fields (populated when imageType = VehicleRegistrationCertificate)
    vehicleClass :: Maybe Text,
    manufacturer :: Maybe Text,
    vehicleModel :: Maybe Text,
    fuelType :: Maybe Text,
    colour :: Maybe Text,
    chassisNumber :: Maybe Text,
    engineNumber :: Maybe Text,
    registrationDate :: Maybe Text,
    ownerName :: Maybe Text,
    ocrProvider :: Maybe VT.VerificationService
  }
  deriving (Generic, ToSchema, ToJSON, FromJSON)

validateDocument ::
  Bool ->
  (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  ValidateDocumentImageRequest ->
  Flow ValidateDocumentImageResponse
validateDocument isDashboard ids req = do
  resp <- validateDocumentImage isDashboard ids req
  persistImageMetadata resp
  pure resp

validateDocumentImage ::
  Bool ->
  (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  ValidateDocumentImageRequest ->
  Flow ValidateDocumentImageResponse
validateDocumentImage isDashboard (personId, merchantId, merchantOpCityId) ValidateDocumentImageRequest {..} = do
  logDebug $ "DocumentRegistration.validateDocument: Starting validation for personId=" <> show personId <> ", imageType=" <> show imageType
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  imageResponse <- Image.validateImage isDashboard Nothing Nothing (personId, merchantId, merchantOpCityId) Image.ImageValidateRequest {image = image, imageType = imageType, rcNumber = Nothing, validationStatus = Nothing, workflowTransactionId = Nothing, vehicleCategory = Nothing, sdkFailureReason = Nothing, fileExtension = Nothing}
  let imageId :: Id Domain.Image = imageResponse.imageId
  let imageData = image
  logDebug $ "DocumentRegistration.validateDocument: Image validated successfully, imageId=" <> show imageId
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  operatingCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  isImageValidationRequired <-
    if isFleetRole person.role
      then do
        -- Role-aware fleet config (in-mem cached); default to requiring validation when none exists.
        mbDocConfig <- SStatus.findFleetDocVerificationConfig merchantOpCityId imageType person.role
        return $ maybe True (.isImageValidationRequired) mbDocConfig
      else do
        docConfigs <-
          listToMaybe
            <$> DocConfigs.findDocConfigs
              DocConfigs.DocConfigContext
                { merchantOperatingCityId = person.merchantOperatingCityId,
                  requestorId = person.id,
                  docsRequired = DocConfigs.All,
                  documentType = Just imageType,
                  vehicleCategory = Just (fromMaybe CAR vehicleCategory)
                }
        return $ maybe True (.isImageValidationRequired) docConfigs
  logDebug $ "DocumentRegistration.validateDocument: isImageValidationRequired=" <> show isImageValidationRequired
  if not isImageValidationRequired
    then do
      return $ emptyValidateDocumentImageResponse imageId
    else do
      case imageType of
        DVC.DriverLicense -> do
          Hedis.withCrossAppRedis $ Hedis.del ("providerPlatform:InternalOCR:DriverLicense:" <> personId.getId)
          resp <- Verification.extractDLImage merchantId merchantOpCityId (Verification.ExtractImageReq {image1 = imageData, image2 = Nothing, driverId = personId.getId}) allowOperatorSwitch
          logDebug $ "DocumentRegistration.validateDocument: Extracted DL Image successfully, resp=" <> show resp
          now <- getCurrentTime
          newId <- generateGUID
          fork "ocrProviderResponseLog" $
            OcrLog.pushOcrProviderResponse newId merchantId.getId merchantOpCityId.getId (T.pack . show <$> resp.provider) "DriverLicense" (T.pack $ show resp) now
          if resp.provider == Just VT.InternalOCR
            then return $ (emptyValidateDocumentImageResponse imageId) {ocrProvider = Just VT.InternalOCR}
            else case resp.extractedDL of
              Just extractedDL -> do
                let documentNumber = preProcessDocumentIdentifier transporterConfig <$> extractedDL.dlNumber
                let dateOfBirth = fmap convertUTCTimetoDate (parseDateTime =<< extractedDL.dateOfBirth)
                let nameOnCard = extractedDL.nameOnCard
                DL.cacheExtractedDl personId documentNumber (show operatingCity.city)
                DL.cacheExtractedDlName personId nameOnCard
                logDebug $ "DocumentRegistration.validateDocument: Validation completed, returning response with documentNumber=" <> show documentNumber <> ", dateOfBirth=" <> show dateOfBirth
                pure $ (emptyValidateDocumentImageResponse imageId) {documentNumber, dateOfBirth, nameOnCard, ocrProvider = resp.provider}
              Nothing ->
                return $ emptyValidateDocumentImageResponse imageId
        DVC.VehicleRegistrationCertificate -> do
          Hedis.withCrossAppRedis $ Hedis.del ("providerPlatform:InternalOCR:RegistrationCertificate:" <> personId.getId)
          resp <- Verification.extractRCImage merchantId merchantOpCityId (Verification.ExtractImageReq {image1 = imageData, image2 = Nothing, driverId = personId.getId}) allowOperatorSwitch
          now <- getCurrentTime
          newId <- generateGUID
          fork "ocrProviderResponseLog" $
            OcrLog.pushOcrProviderResponse newId merchantId.getId merchantOpCityId.getId (T.pack . show <$> resp.provider) "VehicleRegistrationCertificate" (T.pack $ show resp) now
          if resp.provider == Just VT.InternalOCR
            then return $ (emptyValidateDocumentImageResponse imageId) {ocrProvider = Just VT.InternalOCR}
            else case resp.extractedRC of
              Just extractedRC -> do
                let documentNumber = preProcessDocumentIdentifier transporterConfig <$> extractedRC.rcNumber
                logDebug $ "DocumentRegistration.validateDocument: RC OCR completed, rcNumber=" <> show documentNumber
                pure $
                  (emptyValidateDocumentImageResponse imageId)
                    { documentNumber,
                      vehicleClass = extractedRC.vehicleClass,
                      manufacturer = extractedRC.manufacturer,
                      vehicleModel = extractedRC.model,
                      fuelType = extractedRC.fuelType,
                      colour = extractedRC.colour,
                      chassisNumber = extractedRC.chassisNumber,
                      engineNumber = extractedRC.engineNumber,
                      registrationDate = extractedRC.registrationDate,
                      ownerName = extractedRC.ownerName,
                      ocrProvider = resp.provider
                    }
              Nothing ->
                return $ emptyValidateDocumentImageResponse imageId
        DVC.PanCard -> do
          Hedis.withCrossAppRedis $ Hedis.del ("providerPlatform:InternalOCR:PanCard:" <> personId.getId)
          resp <- Verification.extractPanImageWithPriorityList merchantId merchantOpCityId (Verification.ExtractImageReq {image1 = imageData, image2 = Nothing, driverId = personId.getId}) allowOperatorSwitch
          now <- getCurrentTime
          newId <- generateGUID
          fork "ocrProviderResponseLog" $
            OcrLog.pushOcrProviderResponse newId merchantId.getId merchantOpCityId.getId (T.pack . show <$> resp.provider) "PanCard" (T.pack $ show resp) now
          if resp.provider == Just VT.InternalOCR
            then return $ (emptyValidateDocumentImageResponse imageId) {ocrProvider = Just VT.InternalOCR}
            else case resp.extractedPan of
              Just extractedPan -> do
                let documentNumber = removeSpaceAndDash <$> extractedPan.id_number
                let nameOnCard = extractedPan.name_on_card
                let dateOfBirth = fmap convertUTCTimetoDate (parseDateTime =<< extractedPan.date_of_birth)
                pure $ (emptyValidateDocumentImageResponse imageId) {documentNumber, nameOnCard, dateOfBirth, ocrProvider = resp.provider}
              Nothing ->
                return $ emptyValidateDocumentImageResponse imageId
        _ -> return $ emptyValidateDocumentImageResponse imageId

persistImageMetadata :: ValidateDocumentImageResponse -> Flow ()
persistImageMetadata resp =
  unless (T.null resp.imageId.getId || metadata == emptyImageMetadata) $
    QImage.updateMetadata (Just metadata) resp.imageId
  where
    metadata = mkImageMetadata resp

mkImageMetadata :: ValidateDocumentImageResponse -> Domain.ImageMetadata
mkImageMetadata ValidateDocumentImageResponse {..} =
  Domain.ImageMetadata
    { documentNumber,
      nameOnCard,
      dateOfBirth,
      vehicleClass,
      manufacturer,
      vehicleModel,
      fuelType,
      colour,
      chassisNumber,
      engineNumber,
      registrationDate,
      ownerName
    }

emptyImageMetadata :: Domain.ImageMetadata
emptyImageMetadata =
  Domain.ImageMetadata
    { documentNumber = Nothing,
      nameOnCard = Nothing,
      dateOfBirth = Nothing,
      vehicleClass = Nothing,
      manufacturer = Nothing,
      vehicleModel = Nothing,
      fuelType = Nothing,
      colour = Nothing,
      chassisNumber = Nothing,
      engineNumber = Nothing,
      registrationDate = Nothing,
      ownerName = Nothing
    }

emptyValidateDocumentImageResponse :: Id Domain.Image -> ValidateDocumentImageResponse
emptyValidateDocumentImageResponse imageId =
  ValidateDocumentImageResponse
    { imageId,
      documentNumber = Nothing,
      dateOfBirth = Nothing,
      nameOnCard = Nothing,
      isVerified = True,
      vehicleClass = Nothing,
      manufacturer = Nothing,
      vehicleModel = Nothing,
      fuelType = Nothing,
      colour = Nothing,
      chassisNumber = Nothing,
      engineNumber = Nothing,
      registrationDate = Nothing,
      ownerName = Nothing,
      ocrProvider = Nothing
    }

getOCRResultRC ::
  Id Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Text ->
  Flow ValidateDocumentImageResponse
getOCRResultRC personId merchantOpCityId mbImageId = do
  resp <- getOCRResultRC' personId merchantOpCityId mbImageId
  persistImageMetadata resp
  pure resp

getOCRResultRC' ::
  Id Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Text ->
  Flow ValidateDocumentImageResponse
getOCRResultRC' personId merchantOpCityId mbImageId = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  mbRC <- Verification.getOCRResultRC personId.getId
  let resolvedImageId = maybe (Id "") Id mbImageId
  case mbRC of
    Nothing -> pure $ emptyValidateDocumentImageResponse resolvedImageId
    Just rc -> do
      whenJust rc.errorMessage $ \errMsg -> throwError (OCRExtractionFailed errMsg)
      pure $
        (emptyValidateDocumentImageResponse resolvedImageId)
          { documentNumber = preProcessDocumentIdentifier transporterConfig <$> rc.rcNumber,
            vehicleClass = rc.vehicleClass,
            manufacturer = rc.manufacturer,
            vehicleModel = rc.model,
            fuelType = rc.fuelType,
            colour = rc.colour,
            chassisNumber = rc.chassisNumber,
            engineNumber = rc.engineNumber,
            registrationDate = rc.registrationDate,
            ownerName = rc.ownerName,
            ocrProvider = Just VT.InternalOCR
          }

getOCRResultDL ::
  Id Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Text ->
  Flow ValidateDocumentImageResponse
getOCRResultDL personId merchantOpCityId mbImageId = do
  resp <- getOCRResultDL' personId merchantOpCityId mbImageId
  persistImageMetadata resp
  pure resp

getOCRResultDL' ::
  Id Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Text ->
  Flow ValidateDocumentImageResponse
getOCRResultDL' personId merchantOpCityId mbImageId = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  mbDL <- Verification.getOCRResultDL personId.getId
  let resolvedImageId = maybe (Id "") Id mbImageId
  case mbDL of
    Nothing -> pure $ emptyValidateDocumentImageResponse resolvedImageId
    Just dl -> do
      whenJust dl.errorMessage $ \errMsg -> throwError (OCRExtractionFailed errMsg)
      operatingCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
      let documentNumber = preProcessDocumentIdentifier transporterConfig <$> dl.dlNumber
      let dateOfBirth = fmap convertUTCTimetoDate (parseDateTime =<< dl.dateOfBirth)
      let nameOnCard = dl.nameOnCard
      DL.cacheExtractedDl personId documentNumber (show operatingCity.city)
      DL.cacheExtractedDlName personId nameOnCard
      pure $
        (emptyValidateDocumentImageResponse resolvedImageId)
          { documentNumber,
            nameOnCard,
            dateOfBirth,
            ocrProvider = Just VT.InternalOCR
          }

getOCRResultPAN ::
  Id Person.Person ->
  Maybe Text ->
  Flow ValidateDocumentImageResponse
getOCRResultPAN personId mbImageId = do
  resp <- getOCRResultPAN' personId mbImageId
  persistImageMetadata resp
  pure resp

getOCRResultPAN' ::
  Id Person.Person ->
  Maybe Text ->
  Flow ValidateDocumentImageResponse
getOCRResultPAN' personId mbImageId = do
  mbPAN <- Verification.getOCRResultPAN personId.getId
  let resolvedImageId = maybe (Id "") Id mbImageId
  case mbPAN of
    Nothing -> pure $ emptyValidateDocumentImageResponse resolvedImageId
    Just pan -> do
      whenJust pan.errorMessage $ \errMsg -> throwError (OCRExtractionFailed errMsg)
      pure $
        (emptyValidateDocumentImageResponse resolvedImageId)
          { documentNumber = removeSpaceAndDash <$> pan.panNumber,
            nameOnCard = pan.nameOnCard,
            dateOfBirth = fmap convertUTCTimetoDate (parseDateTime =<< pan.dateOfBirth),
            ocrProvider = Just VT.InternalOCR
          }
