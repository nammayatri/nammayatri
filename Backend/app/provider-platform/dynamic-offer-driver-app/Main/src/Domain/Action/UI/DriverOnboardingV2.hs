module Domain.Action.UI.DriverOnboardingV2 where

import qualified API.Types.UI.DriverOnboardingV2
import qualified API.Types.UI.DriverOnboardingV2 as APITypes
import qualified AWS.S3 as S3
import qualified Control.Monad.Catch as C
import qualified Control.Monad.Extra as CME
import Crypto.Random (getRandomBytes)
import qualified Dashboard.Common as DC
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BSL
import qualified Data.List as DL
import Data.Maybe
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Action.UI.DriverOnboarding.BankAccountVerification as BankAccountVerification
import qualified Domain.Action.UI.DriverOnboarding.DLTakeover as DLTakeover
import qualified Domain.Action.UI.DriverOnboarding.Image as Image
import qualified Domain.Action.UI.DriverOnboarding.PullDocument as PullDocument
import qualified Domain.Action.UI.DriverOnboarding.SyncVerificationStatus as SyncV
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as VRC
import qualified Domain.Action.UI.Registration as DReg
import qualified Domain.Types.AadhaarCard
import Domain.Types.BackgroundVerification
import qualified Domain.Types.Booking as Fields
import Domain.Types.Common
import qualified Domain.Types.CommonDocumentData as DCommonDocData
import qualified Domain.Types.CommonDriverOnboardingDocuments
import qualified Domain.Types.DigilockerVerification as DDV
import qualified Domain.Types.DocStatus as DocStatus
import qualified Domain.Types.DocumentOnboardingFlowConfig as DOFC
import qualified Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.DocumentVerificationConfig as DTO
import qualified Domain.Types.DocumentVerificationConfig as Domain
import qualified Domain.Types.DocumentVerificationStagesConfig
import qualified Domain.Types.DriverGstin as DGST
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverLicense as Fields
import qualified Domain.Types.DriverLocation as Fields
import qualified Domain.Types.DriverPanCard as DPC
import qualified Domain.Types.DriverPreferencePolicy as DDPP
import qualified Domain.Types.DriverRCAssociation as Fields
import Domain.Types.DriverSSN
import Domain.Types.Extra.IdfyVerification (docTypeToText)
import Domain.Types.FarePolicy
import qualified Domain.Types.FleetConfig as Fields
import qualified Domain.Types.FleetDriverAssociation as DFDA
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.FleetRCAssociation as Fields
import qualified Domain.Types.HyperVergeSdkLogs as DomainHVSdkLogs
import qualified Domain.Types.HyperVergeVerification as Fields
import qualified Domain.Types.IdfyVerification as DIV
import qualified Domain.Types.Image as Image
import qualified Domain.Types.InitiatedBy as DIB
import Domain.Types.Lockable (ownValue)
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Person
import Domain.Types.TranslationKey (TranslatedText, optionalTranslatedText, textAsReceived, translatedTextWithFallback)
import Domain.Types.TranslationKeys (AcUsageMessage (..), TranslationKey (..))
import Domain.Types.TransporterConfig
import qualified Domain.Types.Vehicle as DVeh
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleRegistrationCertificate as DVRC
import Domain.Types.VehicleServiceTier
import Environment
import EulerHS.Prelude hiding (id)
import qualified EulerHS.Prelude
import Kernel.Beam.Functions
import qualified Kernel.External.BackgroundVerification.Interface as BackgroundVerification
import Kernel.External.Encryption
import Kernel.External.Maps (LatLong (..))
import Kernel.External.Types (Language (..), ServiceFlow)
import qualified Kernel.External.Verification.Idfy.Types.Response as Fields
import qualified Kernel.External.Verification.Interface as VI
import qualified Kernel.External.Verification.Interface.Types as Verification
import qualified Kernel.External.Verification.Types as VerificationTypes
import qualified Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess
import Kernel.Types.Beckn.DecimalValue as DecimalValue
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as Fields
import qualified Lib.Finance.Domain.Types.Invoice as Fields
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransaction as QIndirectTax
import qualified Lib.Finance.Storage.Queries.Invoice as QFinanceInvoice
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import qualified Lib.Types.SpecialLocation as Fields
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.DriverOnboarding
import qualified SharedLogic.DriverOnboarding as SDO
import qualified SharedLogic.DriverOnboarding.Common as SOnbCommon
import SharedLogic.DriverOnboarding.Digilocker
  ( base64UrlEncodeNoPadding,
    constructDigiLockerAuthUrl,
    generateCodeChallenge,
    getDigiLockerConfig,
    verifyDigiLockerEnabled,
  )
import qualified SharedLogic.DriverOnboarding.Digilocker as DigilockerLockerShared
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import SharedLogic.DriverOnboarding.DocumentProtection (dropImagesProcessingAccess, readDocument)
import qualified SharedLogic.DriverOnboarding.DocumentRead as SDocRead
import qualified SharedLogic.DriverOnboarding.OnboardingComms as SOnboardingComms
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import qualified SharedLogic.DriverOnboarding.UniqueFields as SUniqueFields
import qualified SharedLogic.DriverOnboarding.VerifiedDocument as SVerifiedDoc
import qualified SharedLogic.DriverPreferencePolicy as DPP
import qualified SharedLogic.External.LocationTrackingService.Flow as LTSFlow
import SharedLogic.FareCalculator
import SharedLogic.FarePolicy
import qualified SharedLogic.Finance.Prepaid as SFPrepaid
import qualified SharedLogic.Finance.Wallet as SFWallet
import qualified SharedLogic.FleetDriverSettings as FleetDriverSettings
import qualified SharedLogic.Merchant as SMerchant
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified SharedLogic.PersonBankAccount as SPBA
import qualified SharedLogic.RCTakeoverVerification as RCTakeover
import SharedLogic.VehicleServiceTier
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.DocumentOnboardingFlowConfig as CQDOFC
import qualified Storage.CachedQueries.DocumentVerificationStagesConfig as CQDVSC
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.DocumentVerificationStagesConfig (DocumentVerificationStagesConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Storage.DocumentVault (DocumentVault)
import qualified Storage.Queries.AadhaarCard as QAadhaarCard
import qualified Storage.Queries.BackgroundVerification as QBV
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.CommonDriverOnboardingDocumentsExtra as QCommonDriverOnboardingDocumentsExtra
import qualified Storage.Queries.DigilockerVerification as QDV
import qualified Storage.Queries.DocumentVerificationConfig as QDVC
import qualified Storage.Queries.DocumentVerificationConfigExtra as QDVCExtra
import qualified Storage.Queries.DriverGstin as QDGTIN
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverPanCard as QDPC
import qualified Storage.Queries.DriverRCAssociation as DAQuery
import qualified Storage.Queries.DriverSSN as QDriverSSN
import qualified Storage.Queries.FleetDriverAssociationExtra as FDA
import qualified Storage.Queries.FleetRCAssociationExtra as FRCA
import qualified Storage.Queries.HyperVergeSdkLogs as HVSdkLogsQuery
import qualified Storage.Queries.HyperVergeVerificationExtra as HVQueryExtra
import qualified Storage.Queries.IdfyVerification as IVQuery
import qualified Storage.Queries.IdfyVerificationExtra as IVQueryExtra
import qualified Storage.Queries.Image as ImageQuery
import qualified Storage.Queries.Person as PersonQuery
import qualified Storage.Queries.QueriesExtra.RideLite as QRideLite
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleRegistrationCertificate as RCQuery
import qualified Storage.Queries.VehicleRegistrationCertificateExtra as VRCE
import qualified TempAppCode.Flow as TempAppCode
import TempAppCode.Types (TempAppCodeCfg (..))
import qualified TempAppCode.Types as Fields
import qualified Tools.BackgroundVerification as BackgroundVerificationT
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Verification as Verification
import qualified UrlShortner.Common as UrlShortner

stringToPrice :: Currency -> Text -> Maybe Price
stringToPrice currency value = do
  (DecimalValue.DecimalValue v) <- DecimalValue.valueFromString value
  return $
    Price
      { amountInt = Money $ Kernel.Prelude.roundToIntegral v,
        amount = HighPrecMoney v,
        currency
      }

driverAppFlowGrouping :: Domain.DocumentType -> Domain.DocumentFlowGrouping -> Domain.DocumentFlowGrouping
driverAppFlowGrouping docType grouping
  | docType `Set.member` SDO.typedOnlyDocumentTypes = Domain.STANDARD
  | otherwise = case grouping of
    Domain.IMAGE -> Domain.STANDARD
    _ -> grouping

mkDocumentVerificationConfigAPIEntityWithStage ::
  [API.Types.UI.DriverOnboardingV2.DocumentOnboardingStageAPIEntity] ->
  Language ->
  Maybe [VerificationTypes.VerificationService] ->
  Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig ->
  Environment.Flow API.Types.UI.DriverOnboardingV2.DocumentVerificationConfigAPIEntity
mkDocumentVerificationConfigAPIEntityWithStage onboardingStages language verificationProvidersPriorityList config@Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig {..} = do
  translatedTitle <- translatedTextWithFallback title <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) language (Document_Title documentType)
  translatedDescription <- optionalTranslatedText description <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) language (Document_Description documentType)
  translatedFields <- traverse (translateDocumentFields merchantOperatingCityId language documentType) documentFields
  translatedDisableWarning <- forM disableWarning $ \fallback -> translatedTextWithFallback fallback <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) language (Document_DisableWarning documentType)
  return $
    API.Types.UI.DriverOnboardingV2.DocumentVerificationConfigAPIEntity
      { title = translatedTitle,
        description = translatedDescription,
        disableWarning = translatedDisableWarning,
        isMandatoryForEnabling = fromMaybe isMandatory isMandatoryForEnabling,
        applicableTo = config.applicableTo,
        onboardingType = QDVC.docOnboardingType config,
        documentFields = translatedFields,
        documentFlowGrouping = driverAppFlowGrouping documentType (fromMaybe Domain.STANDARD documentFlowGrouping),
        verificationProvidersPriorityList = verificationProvidersPriorityList,
        doStrictVerification = doStrictVerifcation,
        onboardingStage = find (\stage -> Just stage.stage == documentOnboardingStage && stage.vehicleCategory == vehicleCategory) onboardingStages,
        ..
      }

-- Stage metadata the onboarding hub renders around the documents. Documents carry the same
-- DocumentOnboardingStage, so that value is the join key -- no separate string field is served.
-- Translation keys are "OnboardingStage.Title.<stage>" (legacy name "DocumentOnboardingStage_<stage>_Title")
-- so a stage can never collide with a DocumentType of the same name, which shares the translations table.
mkOnboardingStageAPIEntity ::
  Language ->
  Domain.Types.DocumentVerificationStagesConfig.DocumentVerificationStagesConfig ->
  Environment.Flow API.Types.UI.DriverOnboardingV2.DocumentOnboardingStageAPIEntity
mkOnboardingStageAPIEntity language config = do
  let Domain.Types.DocumentVerificationStagesConfig.DocumentVerificationStagesConfig {..} = config
  (translatedHint, translatedMedia, translatedGuidelines) <- translateStageTexts language config
  translatedTitle <- translatedTextWithFallback title <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) language (OnboardingStage_Title documentOnboardingStage)
  translatedDescription <- optionalTranslatedText description <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) language (OnboardingStage_Description documentOnboardingStage)
  return $
    API.Types.UI.DriverOnboardingV2.DocumentOnboardingStageAPIEntity
      { stage = documentOnboardingStage,
        title = translatedTitle,
        description = translatedDescription,
        hint = translatedHint,
        media = translatedMedia,
        guidelines = translatedGuidelines,
        ..
      }

-- | A document's form fields for an API response: every text leaf in the reader's language where
-- its key has text, else as configured.
translateDocumentFields :: (CacheFlow m r, EsqDBFlow m r) => Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> Language -> Domain.Types.DocumentVerificationConfig.DocumentType -> [Domain.Types.DocumentVerificationConfig.FieldInfo] -> m [API.Types.UI.DriverOnboardingV2.FieldInfo]
translateDocumentFields merchantOpCityId language documentType fields = do
  texts <- CQTranslations.findTextsByKeysInBatch merchantOpCityId language (SDO.documentFieldKeys documentType fields)
  let textOf key fallback = translatedTextWithFallback fallback (texts key)
      optionalTextOf key fallback = optionalTranslatedText fallback (texts key)
  let translate field =
        let fieldId = fromMaybe field.name field.requestKey
            translateImage (mbName, image) =
              API.Types.UI.DriverOnboardingV2.ImageInfo
                { title = maybe (textAsReceived image.title) (\name -> textOf (DocumentField_ImageTitle documentType fieldId name) image.title) mbName,
                  text = maybe (textAsReceived <$> image.text) (\name -> optionalTextOf (DocumentField_ImageText documentType fieldId name) image.text) mbName,
                  imageUrl = image.imageUrl
                }
         in API.Types.UI.DriverOnboardingV2.FieldInfo
              { name = textOf (DocumentField_Label documentType fieldId) field.name,
                hint = optionalTextOf (DocumentField_Hint documentType fieldId) field.hint,
                placeholder = optionalTextOf (DocumentField_Placeholder documentType fieldId) field.placeholder,
                description = optionalTextOf (DocumentField_Description documentType fieldId) field.description,
                images = map translateImage (SDO.keyedByTitle field.images) <$ field.images,
                fields = map translate <$> field.fields,
                _type = field._type,
                isMandatory = field.isMandatory,
                regexValidation = field.regexValidation,
                descriptionUrl = field.descriptionUrl,
                dropdownValues = field.dropdownValues,
                fieldConstraints = field.fieldConstraints,
                requestKey = field.requestKey
              }
  pure (map translate fields)

-- | A stage's hint, media and Do's/Don'ts for an API response, in the reader's language where their
-- keys have text, else as configured; image and video links untouched.
translateStageTexts :: (CacheFlow m r, EsqDBFlow m r) => Language -> Domain.Types.DocumentVerificationStagesConfig.DocumentVerificationStagesConfig -> m (Maybe TranslatedText, Maybe [API.Types.UI.DriverOnboardingV2.MediaInfo], Maybe [API.Types.UI.DriverOnboardingV2.ImageInfo])
translateStageTexts language config = do
  texts <- CQTranslations.findTextsByKeysInBatch config.merchantOperatingCityId language (SDO.stageTextKeys config)
  let textOf key fallback = translatedTextWithFallback fallback (texts key)
      optionalTextOf key fallback = optionalTranslatedText fallback (texts key)
  let translateGuideline (mbName, guideline) =
        API.Types.UI.DriverOnboardingV2.ImageInfo
          { title = maybe (textAsReceived guideline.title) (\name -> textOf (OnboardingStage_GuidelineTitle stage name) guideline.title) mbName,
            text = maybe (textAsReceived <$> guideline.text) (\name -> optionalTextOf (OnboardingStage_GuidelineText stage name) guideline.text) mbName,
            imageUrl = guideline.imageUrl
          }
      translateMedia (mbName, item) =
        API.Types.UI.DriverOnboardingV2.MediaInfo
          { title = maybe (textAsReceived item.title) (\name -> textOf (OnboardingStage_MediaTitle stage name) item.title) mbName,
            description = maybe (textAsReceived <$> item.description) (\name -> optionalTextOf (OnboardingStage_MediaDescription stage name) item.description) mbName,
            url = item.url,
            thumbnailUrl = item.thumbnailUrl
          }
  pure (optionalTextOf (OnboardingStage_Hint stage) config.hint, map translateMedia (SDO.keyedByTitle config.media) <$ config.media, map translateGuideline (SDO.keyedByTitle config.guidelines) <$ config.guidelines)
  where
    stage = config.documentOnboardingStage

mkOnboardingFlowAPIEntity :: Language -> DOFC.DocumentOnboardingFlowConfig -> Environment.Flow API.Types.UI.DriverOnboardingV2.OnboardingFlowAPIEntity
mkOnboardingFlowAPIEntity language flow = do
  texts <- CQTranslations.findTextsByKeysInBatch flow.merchantOperatingCityId language (SDO.onboardingFlowTextKeys flow)
  let textOf key fallback = translatedTextWithFallback fallback (texts key)
  pure
    API.Types.UI.DriverOnboardingV2.OnboardingFlowAPIEntity
      { vehicleCategory = flow.vehicleCategory,
        onboardingType = flow.onboardingType,
        vehicleType = DFO.onboardingVehicleType flow.onboardingType,
        title = textOf (OnboardingFlow_Title flow.vehicleCategory flow.onboardingType) flow.title,
        content = textOf (OnboardingFlow_Content flow.vehicleCategory flow.onboardingType) flow.content,
        iconUrl = flow.iconUrl,
        order = flow.order
      }

getOnboardingConfigs ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Environment.Flow API.Types.UI.DriverOnboardingV2.DocumentVerificationConfigList
  )
getOnboardingConfigs (mbPersonId, _, merchantOpCityId) makeSelfieAadhaarPanMandatory mbOnlyVehicle = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let personLanguage = fromMaybe ENGLISH person.language
  fst <$> getOnboardingConfigs' personLanguage merchantOpCityId (Just person.id) makeSelfieAadhaarPanMandatory mbOnlyVehicle (Just person.role)

getOnboardingFlows ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.Flow [API.Types.UI.DriverOnboardingV2.OnboardingFlowAPIEntity]
getOnboardingFlows (mbPersonId, _, merchantOpCityId) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  getOnboardingFlows' (fromMaybe ENGLISH person.language) merchantOpCityId

getOnboardingFlows' :: Language -> Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> Environment.Flow [API.Types.UI.DriverOnboardingV2.OnboardingFlowAPIEntity]
getOnboardingFlows' language merchantOpCityId = do
  flows <- filter (not . (.isHidden)) <$> CQDOFC.findAllByMerchantOpCityId merchantOpCityId
  mapM (mkOnboardingFlowAPIEntity language) (sortOn (.order) flows)

stagesDocumentCategoryFor ::
  Kernel.Prelude.Maybe Domain.Types.Person.Role ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  DTO.DocumentCategory
stagesDocumentCategoryFor mbRequestorRole mbOnlyVehicle
  | mbRequestorRole `elem` [Just Domain.Types.Person.FLEET_OWNER, Just Domain.Types.Person.FLEET_BUSINESS] = DTO.Fleet
  | mbOnlyVehicle == Just True = DTO.Vehicle
  | otherwise = DTO.Driver

getOnboardingConfigs' ::
  Language ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Domain.Types.Person.Role ->
  Environment.Flow (API.Types.UI.DriverOnboardingV2.DocumentVerificationConfigList, [API.Types.UI.DriverOnboardingV2.DocumentOnboardingStageAPIEntity])
getOnboardingConfigs' personLanguage merchantOpCityId mbRequestorPersonId makeSelfieAadhaarPanMandatory mbOnlyVehicle mbRequestorRole = do
  let stagesDocumentCategory = stagesDocumentCategoryFor mbRequestorRole mbOnlyVehicle
  mbMerchantServiceUsageConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
  let verificationProvidersPriorityList = (.verificationProvidersPriorityList) <$> mbMerchantServiceUsageConfig
  isFleetDriver <- case mbRequestorPersonId of
    Just requestorPersonId
      | not (maybe False SDO.isFleetRole mbRequestorRole) -> DFO.isFleetOnboardingType <$> FDA.findDriverOnboardingType requestorPersonId
    _ -> pure False
  let docsRequired
        | mbOnlyVehicle == Just True = DocConfigs.Vehicle
        | isFleetDriver = DocConfigs.Driver
        | otherwise = DocConfigs.All
  callerConfigs <- case mbRequestorPersonId of
    Nothing -> DocConfigs.findDocConfigsOfType merchantOpCityId docsRequired DFO.individualBaseOnboardingType
    Just requestorPersonId ->
      DocConfigs.findDocConfigs
        DocConfigs.DocConfigContext
          { merchantOperatingCityId = merchantOpCityId,
            requestorId = requestorPersonId,
            docsRequired,
            documentType = Nothing,
            vehicleCategory = Nothing
          }
  let configsFor cat = pure (filter ((== cat) . (.vehicleCategory)) callerConfigs)
  cabConfigsRaw <- configsFor DVC.CAR
  autoConfigsRaw <- configsFor DVC.AUTO_CATEGORY
  bikeConfigsRaw <- configsFor DVC.MOTORCYCLE
  ambulanceConfigsRaw <- configsFor DVC.AMBULANCE
  truckConfigsRaw <- configsFor DVC.TRUCK
  boatConfigsRaw <- configsFor DVC.BOAT
  busConfigsRaw <- configsFor DVC.BUS
  totoConfigsRaw <- configsFor DVC.TOTO
  stagesRaw <- getConfig (DocumentVerificationStagesConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleCategory = Nothing, applicableTo = Nothing, documentCategory = Just stagesDocumentCategory}) (Just (CQDVSC.findByMerchantOpCityIdAndDocumentCategory merchantOpCityId stagesDocumentCategory Nothing))
  onboardingStages <- mapM (mkOnboardingStageAPIEntity personLanguage) (sortOn (.order) $ filter (not . (.isHidden)) stagesRaw)
  let mkDocumentVerificationConfigAPIEntity = mkDocumentVerificationConfigAPIEntityWithStage onboardingStages
  cabConfigs <- SDO.filterInCompatibleFlows makeSelfieAadhaarPanMandatory <$> mapM (mkDocumentVerificationConfigAPIEntity personLanguage verificationProvidersPriorityList) cabConfigsRaw
  autoConfigs <- SDO.filterInCompatibleFlows makeSelfieAadhaarPanMandatory <$> mapM (mkDocumentVerificationConfigAPIEntity personLanguage verificationProvidersPriorityList) autoConfigsRaw
  bikeConfigs <- SDO.filterInCompatibleFlows makeSelfieAadhaarPanMandatory <$> mapM (mkDocumentVerificationConfigAPIEntity personLanguage verificationProvidersPriorityList) bikeConfigsRaw
  ambulanceConfigs <- SDO.filterInCompatibleFlows makeSelfieAadhaarPanMandatory <$> mapM (mkDocumentVerificationConfigAPIEntity personLanguage verificationProvidersPriorityList) ambulanceConfigsRaw
  truckConfigs <- SDO.filterInCompatibleFlows makeSelfieAadhaarPanMandatory <$> mapM (mkDocumentVerificationConfigAPIEntity personLanguage verificationProvidersPriorityList) truckConfigsRaw
  busConfigs <- SDO.filterInCompatibleFlows makeSelfieAadhaarPanMandatory <$> mapM (mkDocumentVerificationConfigAPIEntity personLanguage verificationProvidersPriorityList) busConfigsRaw
  boatConfigs <- SDO.filterInCompatibleFlows makeSelfieAadhaarPanMandatory <$> mapM (mkDocumentVerificationConfigAPIEntity personLanguage verificationProvidersPriorityList) boatConfigsRaw
  totoConfigs <- SDO.filterInCompatibleFlows makeSelfieAadhaarPanMandatory <$> mapM (mkDocumentVerificationConfigAPIEntity personLanguage verificationProvidersPriorityList) totoConfigsRaw
  return
    ( API.Types.UI.DriverOnboardingV2.DocumentVerificationConfigList
        { cabs = SDO.toMaybe cabConfigs,
          autos = SDO.toMaybe autoConfigs,
          bikes = SDO.toMaybe bikeConfigs,
          ambulances = SDO.toMaybe ambulanceConfigs,
          trucks = SDO.toMaybe truckConfigs,
          bus = SDO.toMaybe busConfigs,
          boat = SDO.toMaybe boatConfigs,
          toto = SDO.toMaybe totoConfigs
        },
      onboardingStages
    )

getDriverVehiclePhotos ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Text ->
  Environment.Flow API.Types.UI.DriverOnboardingV2.VehiclePhotosResp
getDriverVehiclePhotos (_, merchantId, _) rcNo = do
  encryptedRC <- encrypt rcNo
  rc <- VRCE.findByRC encryptedRC >>= fromMaybeM (RCNotFound rcNo)
  odometer <- getVehicleImages rc Domain.Odometer
  front <- getVehicleImages rc Domain.VehicleFront
  back <- getVehicleImages rc Domain.VehicleBack
  right <- getVehicleImages rc Domain.VehicleRight
  left <- getVehicleImages rc Domain.VehicleLeft
  frontInterior <- getVehicleImages rc Domain.VehicleFrontInterior
  backInterior <- getVehicleImages rc Domain.VehicleBackInterior
  return API.Types.UI.DriverOnboardingV2.VehiclePhotosResp {..}
  where
    getVehicleImages rc imageType = map (.s3Path) <$> runInReplica (ImageQuery.findImagesByRCAndType merchantId (Just rc.id.getId) imageType Nothing)

getDriverVehiclePhotosB64 ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Text ->
  Environment.Flow API.Types.UI.DriverOnboardingV2.VehiclePhotosResp
getDriverVehiclePhotosB64 (_, merchantId, _) back_ backInterior_ front_ frontInterior_ left_ odometer_ onlyLatest right_ rcNo = do
  encryptedRC <- encrypt rcNo
  rc <- VRCE.findByRC encryptedRC >>= fromMaybeM (RCNotFound rcNo)
  odometer <- getVehicleImagesB64 rc Domain.Odometer odometer_
  front <- getVehicleImagesB64 rc Domain.VehicleFront front_
  back <- getVehicleImagesB64 rc Domain.VehicleBack back_
  right <- getVehicleImagesB64 rc Domain.VehicleRight right_
  left <- getVehicleImagesB64 rc Domain.VehicleLeft left_
  frontInterior <- getVehicleImagesB64 rc Domain.VehicleFrontInterior frontInterior_
  backInterior <- getVehicleImagesB64 rc Domain.VehicleBackInterior backInterior_
  return API.Types.UI.DriverOnboardingV2.VehiclePhotosResp {..}
  where
    getVehicleImagesB64 rc imageType shouldFetch = do
      if fromMaybe False shouldFetch
        then do
          images <- runInReplica $ ImageQuery.findImagesByRCAndType merchantId (Just rc.id.getId) imageType $ if fromMaybe True onlyLatest then Just 1 else Nothing
          mapM (\img -> S3.get $ T.unpack img.s3Path) images
        else pure []

getDriverRateCard ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Meters ->
    Kernel.Prelude.Maybe Minutes ->
    Kernel.Prelude.Maybe Domain.Types.Common.TripCategory ->
    Kernel.Prelude.Maybe Domain.Types.Common.ServiceTierType ->
    Environment.Flow [API.Types.UI.DriverOnboardingV2.RateCardResp]
  )
getDriverRateCard (mbPersonId, _, merchantOperatingCityId) reqDistance reqDuration mbTripCategoryQuery mbServiceTierType = do
  (currency, distanceUnit) <- SMerchant.getCurrencyAndDistanceUnitByMerchantOpCity merchantOperatingCityId
  let mbDistance = reqDistance
      mbDuration = reqDuration
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
  driverInfo <- runInReplica $ QDI.findById personId >>= fromMaybeM DriverInfoNotFound
  (mbTripCategory, mbPickup, mbVehicleServiceType) <-
    if driverInfo.onRide
      then do
        ride <- QRideLite.findInProgressByDriverId personId >>= fromMaybeM (RideNotFound $ "Driver On Ride but ride not found for driverid:" <> personId.getId)
        booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound $ "Booking not found for ride booking id:" <> ride.bookingId.getId)
        pure (ride.tripCategory, Just $ LatLong booking.fromLocation.lat booking.fromLocation.lon, Just booking.vehicleServiceTier)
      else pure (Nothing, Nothing, Nothing)
  serviceTiers <- fetchVehicleTierForDriverWithUsageRestriction AllowedVariants (Just driverInfo) Nothing Nothing Nothing personId merchantOperatingCityId
  let driverVehicleServiceTierTypes = (.serviceTierType) . fst <$> serviceTiers
  let mbServiceTierType' = mbServiceTierType <|> mbVehicleServiceType
  let tripCategory = fromMaybe (OneWay OneWayOnDemandDynamicOffer) (mbTripCategoryQuery <|> mbTripCategory)
  case mbServiceTierType' of
    Just serviceTierType -> do
      when (serviceTierType `notElem` driverVehicleServiceTierTypes) $ throwError $ InvalidRequest ("Service tier " <> show serviceTierType <> " not available for driver")
      mbRateCard <- getRateCardForServiceTier mbDistance mbDuration mbPickup transporterConfig tripCategory distanceUnit currency serviceTierType
      return $ maybeToList mbRateCard
    Nothing -> do
      rateCards <- mapM (getRateCardForServiceTier mbDistance mbDuration mbPickup transporterConfig tripCategory distanceUnit currency) driverVehicleServiceTierTypes
      return $ catMaybes rateCards
  where
    mkBreakupItem :: Currency -> Text -> Text -> Maybe API.Types.UI.DriverOnboardingV2.RateCardItem
    mkBreakupItem currency title valueInText = do
      priceObject <- stringToPrice currency valueInText
      return $
        API.Types.UI.DriverOnboardingV2.RateCardItem
          { title,
            price = priceObject.amountInt,
            priceWithCurrency = mkPriceItemAPIEntity priceObject
          }

    getRateCardForServiceTier :: Maybe Meters -> Maybe Minutes -> Maybe LatLong -> Maybe TransporterConfig -> TripCategory -> DistanceUnit -> Currency -> Domain.Types.Common.ServiceTierType -> Environment.Flow (Maybe API.Types.UI.DriverOnboardingV2.RateCardResp)
    getRateCardForServiceTier mbDistance mbDuration mbPickupLatLon transporterConfig tripCategory distanceUnit currency serviceTierType = do
      now <- getCurrentTime
      eitherFullFarePolicy <-
        withTryCatch "getFarePolicyWithServiceTierType" (getFarePolicy Nothing mbPickupLatLon Nothing Nothing Nothing Nothing Nothing merchantOperatingCityId False tripCategory serviceTierType Nothing Nothing Nothing Nothing [] Nothing)
          >>= \case
            Left _ -> withTryCatch "getOneWayOnDemandFarePolicy" $ getFarePolicy Nothing Nothing Nothing Nothing Nothing Nothing Nothing merchantOperatingCityId False (Delivery OneWayOnDemandDynamicOffer) serviceTierType Nothing Nothing Nothing Nothing [] Nothing
            Right farePolicy -> return $ Right farePolicy
      case eitherFullFarePolicy of
        Left _ -> return Nothing
        Right fullFarePolicy -> do
          let isPeak =
                fromMaybe False $
                  fullFarePolicy.congestionChargeMultiplier <&> \case
                    BaseFareAndExtraDistanceFare congestionChargeMultiplier -> congestionChargeMultiplier > 1
                    ExtraDistanceFare congestionChargeMultiplier -> congestionChargeMultiplier > 1
          let mbIsNight =
                if isRentalTrip tripCategory
                  then Just $ isNightAllowanceApplicable fullFarePolicy.nightShiftBounds now now (maybe 19800 (.timeDiffFromUtc) transporterConfig)
                  else isNightShift <$> fullFarePolicy.nightShiftBounds <*> Just now
          let isNight = fromMaybe False mbIsNight
          fareParams <-
            calculateFareParameters
              CalculateFareParametersParams
                { farePolicy = fullFarePolicy,
                  sharing = Nothing,
                  computationPhase = FCEstimate,
                  mbCapConfig = Nothing,
                  mbEstimateFareParams = Nothing,
                  paymentChargeDetails = Nothing,
                  buyerOfferDiscount = Nothing,
                  actualDistance = mbDistance,
                  rideTime = now,
                  waitingTime = Nothing,
                  stopWaitingTimes = [],
                  returnTime = Nothing,
                  vehicleAge = Nothing,
                  estimatedCongestionCharge = Nothing,
                  isScheduled = False,
                  estimatedRideStaticDuration = Nothing,
                  roundTrip = False,
                  noOfStops = 0,
                  actualRideDuration = Nothing,
                  driverSelectedFare = Nothing,
                  petCharges = Nothing,
                  addOnCharges = Nothing,
                  negotiatedFareDelta = Nothing,
                  rideEditCharge = Nothing,
                  acUpgradeCharge = Nothing,
                  customerExtraFee = Nothing,
                  negativeFareAdjustment = Nothing,
                  nightShiftCharge = Nothing,
                  customerCancellationDues = Nothing,
                  customerCancellationDuesTaxBreakup = Nothing,
                  nightShiftOverlapChecking = isFixedNightCharge tripCategory,
                  estimatedDistance = mbDistance,
                  estimatedRideDuration = minutesToSeconds <$> mbDuration,
                  timeDiffFromUtc = transporterConfig <&> (.timeDiffFromUtc),
                  currency,
                  distanceUnit,
                  shouldApplyBusinessDiscount = False,
                  shouldApplyPersonalDiscount = True,
                  tollCharges = Nothing,
                  isManualTollCharge = False,
                  merchantOperatingCityId = merchantOperatingCityId,
                  mbAdditonalChargeCategories = Nothing,
                  numberOfLuggages = Nothing,
                  excessLuggageHalfUnits = Nothing,
                  pickupGateId = Nothing,
                  fareSettlementType = fullFarePolicy.fareSettlementType,
                  isParkingFeeExempt = False
                }
          let totalFareAmount = perRideKmFareParamsSum fareParams
              perKmAmount :: Rational = totalFareAmount.getHighPrecMoney / fromIntegral (maybe 1 (getKilometers . metersToKilometers) mbDistance)
              perKmRate =
                PriceAPIEntity
                  { amount = HighPrecMoney perKmAmount,
                    currency
                  }
              totalFare =
                PriceAPIEntity
                  { amount = totalFareAmount,
                    currency
                  }
              perMinuteRate = getPerMinuteRate fareParams
          -- True: this is a trip-less policy rate card preview for drivers, so show the
          -- full policy including per-stop charge
          let rateCardItems = catMaybes $ mkFarePolicyBreakups EulerHS.Prelude.id (mkBreakupItem currency) Nothing Nothing Nothing totalFare.amount Nothing transporterConfig True (fullFarePolicyToFarePolicy fullFarePolicy)
          return $
            Just $
              API.Types.UI.DriverOnboardingV2.RateCardResp
                { serviceTierType,
                  perKmRate,
                  totalFare,
                  perMinuteRate,
                  tripCategory,
                  farePolicyHour = if isPeak then APITypes.Peak else if isNight then APITypes.Night else APITypes.NonPeak,
                  rateCardItems,
                  farePolicyId = fullFarePolicy.id,
                  fareParams = fareParams
                }

postDriverUpdateAirCondition ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.DriverOnboardingV2.UpdateAirConditionUpdateRequest ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postDriverUpdateAirCondition (mbPersonId, _, merchantOperatingCityId) API.Types.UI.DriverOnboardingV2.UpdateAirConditionUpdateRequest {..} = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  let acUpdate = DPP.noPreferenceUpdate {DPP.toggles = [(DDPP.AirConditioned, Just isAirConditioned)]}
  person <- PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  locks <- DPP.enforcePreferenceLocks person merchantOperatingCityId acUpdate
  cityVehicleServiceTiers <- CQVST.findAllByMerchantOpCityId merchantOperatingCityId Nothing
  whenJust (DPP.valueToSave locks DDPP.AirConditioned (Just isAirConditioned)) $ \acOn ->
    SDO.checkAndUpdateAirConditioned False acOn personId merchantOperatingCityId cityVehicleServiceTiers Nothing True
  now <- getCurrentTime
  QDI.updateLastACStatusCheckedAt (Just now) personId
  return Success

getDriverVehicleServiceTiers ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Environment.Flow API.Types.UI.DriverOnboardingV2.DriverVehicleServiceTiers
  )
getDriverVehicleServiceTiers (mbPersonId, _, merchantOpCityId) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  storedPerson <- runInReplica $ PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  storedInfo <- runInReplica $ QDI.findById personId >>= fromMaybeM DriverInfoNotFound
  storedVehicle <- runInReplica $ QVehicle.findById personId >>= fromMaybeM (VehicleDoesNotExist personId.getId)
  (fleetPolicy, locked) <- DPP.withPreferenceLocks merchantOpCityId (DPP.DriverRecords storedPerson storedInfo storedVehicle)
  let DPP.DriverRecords person driverInfo vehicle = locked.records
  baseCityVehicleServiceTiers <- CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing
  -- Resolve driver location only when special-zone tier names are configured;
  -- otherwise this endpoint should avoid an extra LTS call on every preferences refresh.
  mbSpecialLocationId <-
    if any (isJust . (.specialZone)) baseCityVehicleServiceTiers
      then getDriverCurrentSpecialLocationId personId
      else pure Nothing
  let personLanguage = fromMaybe ENGLISH person.language

  driverVehicleServiceTierTypes <- fetchVehicleTierForDriverWithUsageRestriction AllowedVariants (Just driverInfo) (Just vehicle) Nothing (Just baseCityVehicleServiceTiers) personId merchantOpCityId
  let serviceTierACThresholds = map (\(VehicleServiceTier {..}, _) -> airConditionedThreshold) driverVehicleServiceTierTypes
  let isACCheckEnabledForCity = any isJust serviceTierACThresholds
  let isACAllowedForDriver = SDO.checkIfACAllowedForDriver driverInfo (catMaybes serviceTierACThresholds)
  let isACWorkingForVehicle = locked.airConditioned /= Just False
  let isACWorking = isACAllowedForDriver && isACWorkingForVehicle
  autoAcceptLockedByFleet <- maybe False (not . (.allowDriverToToggle)) <$> FleetDriverSettings.autoAssignConfigInHours merchantOpCityId storedPerson
  airportNow <- getCurrentTime
  let liveTags = Yudhishthira.filterExpiredTags' airportNow (fromMaybe [] person.driverTag)
      controls = DPP.preferenceControls fleetPolicy liveTags driverVehicleServiceTierTypes locked.selectedServiceTiers
      -- A tier a served-tiers lock keeps off isn't shown on, even as the non-AC default.
      lockedOff =
        [ tier
          | control <- controls,
            control.preference == DDPP.ServiceTier,
            Just DDPP.ServedTiers {} <- [control.lockedValue],
            tier <- fromMaybe [] control.lockedTiers,
            tier `notElem` locked.selectedServiceTiers
        ]
  tierOptions <-
    forM driverVehicleServiceTierTypes $ \(tier@VehicleServiceTier {..}, usageRestricted) -> do
      let isNonACDefault = isACCheckEnabledForCity && not isACWorking && isNothing airConditionedThreshold
          isNonOxygenDefault = oxygen /= Just 1
          inSpecialZone = maybe False (\zone -> Just zone.specialZoneId == mbSpecialLocationId) specialZone
      -- A special zone's own tier name, typed by ops, wins over the keyed name.
      translatedName <-
        if inSpecialZone
          then pure (textAsReceived (CQVST.applySpecialZoneName mbSpecialLocationId tier).name)
          else translatedTextWithFallback name <$> CQTranslations.findTextByKey (Just merchantOpCityId) personLanguage (ServiceTier_Name serviceTierType)
      translatedShortDescription <- optionalTranslatedText shortDescription <$> CQTranslations.findTextByKey (Just merchantOpCityId) personLanguage (ServiceTier_ShortDescription serviceTierType)
      translatedLongDescription <- optionalTranslatedText longDescription <$> CQTranslations.findTextByKey (Just merchantOpCityId) personLanguage (ServiceTier_LongDescription serviceTierType)
      pure
        API.Types.UI.DriverOnboardingV2.DriverVehicleServiceTier
          { name = translatedName,
            shortDescription = translatedShortDescription,
            longDescription = translatedLongDescription,
            isSelected = (serviceTierType `elem` locked.selectedServiceTiers) || (isNonACDefault && isNonOxygenDefault && serviceTierType `notElem` lockedOff),
            isDefault = (vehicleCategory /= Just DVC.AMBULANCE) && ((vehicle.variant `elem` defaultForVehicleVariant) || isNonACDefault), -- No default in Ambulance
            isUsageRestricted = Just usageRestricted,
            priority = Just priority,
            airConditioned = airConditionedThreshold,
            -- Tier's configured minimum wallet balance, shown upfront regardless of current balance.
            autoAcceptance =
              autoAcceptanceConfig <&> \cfg ->
                API.Types.UI.DriverOnboardingV2.AutoAcceptanceInfo
                  { minWalletBalanceRequired = cfg.minWalletBalance,
                    mode = Just cfg.mode,
                    isSelected = Just $ serviceTierType `elem` locked.selectedAutoAcceptTiers
                  },
            ..
          }

  mbAirConditioned <-
    if isACCheckEnabledForCity
      then do
        restrictionMessageItem <-
          if not isACAllowedForDriver
            then optionalTranslatedText Nothing <$> CQTranslations.findTextByKey (Just merchantOpCityId) personLanguage (AcUsage_Message Restricted)
            else
              if isACWorkingForVehicle
                then optionalTranslatedText Nothing <$> CQTranslations.findTextByKey (Just merchantOpCityId) personLanguage (AcUsage_Message Working)
                else return Nothing
        return $
          Just $
            API.Types.UI.DriverOnboardingV2.AirConditionedTier
              { isWorking = isACWorking,
                restrictionMessage = restrictionMessageItem,
                usageRestrictionType = driverInfo.acUsageRestrictionType
              }
      else return Nothing

  {- Atleast one intercity/rental non usage restricted service tier should be selected for displaying intercity/rental rides toggle option to driver -}
  let canSwitchToInterCity' =
        foldl
          ( \canSwitchToInterCityForAnyServiceTierSoFar (selectedServiceTier, isUsageRestricted) ->
              if isUsageRestricted
                then canSwitchToInterCityForAnyServiceTierSoFar
                else canSwitchToInterCityForAnyServiceTierSoFar || fromMaybe True selectedServiceTier.isIntercityEnabled
          )
          False
          driverVehicleServiceTierTypes
      canSwitchToRental' =
        foldl
          ( \canSwitchToRentalsForAnyServiceTierSoFar (selectedServiceTier, isUsageRestricted) ->
              if isUsageRestricted
                then canSwitchToRentalsForAnyServiceTierSoFar
                else canSwitchToRentalsForAnyServiceTierSoFar || fromMaybe True selectedServiceTier.isRentalsEnabled
          )
          False
          driverVehicleServiceTierTypes
      canSwitchToIntraCity' = any (\(st, _) -> st.vehicleCategory == Just DVC.CAR) driverVehicleServiceTierTypes && (canSwitchToInterCity' || canSwitchToRental')

  effectiveAirport <- QDI.resolveAirportRestriction airportNow driverInfo
  return $
    API.Types.UI.DriverOnboardingV2.DriverVehicleServiceTiers
      { tiers = tierOptions,
        canSwitchToRental = if canSwitchToRental' then Just locked.canSwitchToRental else Nothing,
        canSwitchToInterCity = if canSwitchToInterCity' then Just locked.canSwitchToInterCity else Nothing,
        canSwitchToIntraCity = if canSwitchToIntraCity' then Just locked.canSwitchToIntraCity else Nothing,
        enableForAirport = effectiveAirport,
        airConditioned = mbAirConditioned,
        autoAcceptLockedByFleet = Just autoAcceptLockedByFleet,
        preferenceControls = Just controls
      }
  where
    getDriverCurrentSpecialLocationId personId' =
      ( (listToMaybe <$> LTSFlow.driversLocation [personId'])
          >>= maybe
            (pure Nothing)
            ( \loc ->
                fmap (.id.getId)
                  -- Queue polygon: drivers queued from the outer ring get the zone's tier names.
                  <$> QSpecialLocation.findQueueSpecialLocationByLatLong LatLong {lat = loc.lat, lon = loc.lon}
            )
      )
        `C.catchAll` \err -> do
          logWarning $ "Unable to resolve special location for driver " <> personId'.getId <> ": " <> show err
          pure Nothing

data AutoAcceptSignal = AutoAcceptSignal
  { -- | Whether the driver wants instant-accept on for this tier.
    wantsAutoAccept :: Bool,
    -- | Whether that should force the base tier selected too.
    shouldForceBaseTier :: Bool
  }

computeAutoAcceptSignal ::
  (ServiceTierType -> Bool) ->
  DVeh.Vehicle ->
  VehicleServiceTier ->
  Maybe API.Types.UI.DriverOnboardingV2.UpdateServiceTierReq ->
  AutoAcceptSignal
computeAutoAcceptSignal hasAutoAssignTag vehicle driverServiceTier mbTierRequest =
  case driverServiceTier.autoAcceptanceConfig of
    Just cfg
      | cfg.enabled && hasAutoAssignTag driverServiceTier.serviceTierType ->
        -- What the client explicitly asked for via the autoAcceptance.isSelected toggle (absent on old clients).
        let mbRequestedAutoAccept = mbTierRequest >>= (.autoAcceptance) >>= (.isSelected)
            -- An active base-tier turn-off always wins over a stale autoAcceptance.isSelected:true.
            wasBaseSelectedBefore = driverServiceTier.serviceTierType `elem` ownValue vehicle.selectedServiceTiers
            driverIsActivelyDeselectingBaseTier = wasBaseSelectedBefore && maybe False (not . (.isSelected)) mbTierRequest
            wantsAutoAccept = case cfg.mode of
              DC.AutoAcceptOnly -> maybe True (.isSelected) mbTierRequest
              DC.AutoAcceptOptional -> case mbRequestedAutoAccept of
                Just requested -> requested && not driverIsActivelyDeselectingBaseTier
                -- Old client, omitted the field: preserve prior state, don't derive it from base-tier selection.
                Nothing -> driverServiceTier.serviceTierType `elem` fromMaybe [] (ownValue vehicle.selectedAutoAcceptTiers)
            -- AutoAcceptOnly's base tier mirrors wantsAutoAccept -- the VST can't exist without silent-assignment.
            shouldForceBaseTier = case cfg.mode of
              DC.AutoAcceptOnly -> wantsAutoAccept
              DC.AutoAcceptOptional -> case mbRequestedAutoAccept of
                Just True -> not driverIsActivelyDeselectingBaseTier
                _ -> False
         in AutoAcceptSignal {wantsAutoAccept, shouldForceBaseTier}
    _ -> AutoAcceptSignal {wantsAutoAccept = False, shouldForceBaseTier = False}

postDriverUpdateServiceTiers ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.DriverOnboardingV2.UpdateServiceTiersReq ->
    Environment.Flow APISuccess
  )
postDriverUpdateServiceTiers (mbPersonId, _, merchantOperatingCityId) API.Types.UI.DriverOnboardingV2.UpdateServiceTiersReq {..} = do
  -- Todo: Handle oxygen,ventilator here also. For now, frontend can handle
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  cityVehicleServiceTiers <- CQVST.findAllByMerchantOpCityId merchantOperatingCityId Nothing
  driver <- PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  locks <-
    DPP.enforcePreferenceLocks driver merchantOperatingCityId $
      DPP.noPreferenceUpdate
        { DPP.toggles =
            [ (DDPP.AirConditioned, (.isWorking) <$> airConditioned),
              (DDPP.Rental, canSwitchToRental),
              (DDPP.InterCity, canSwitchToInterCity),
              (DDPP.IntraCity, canSwitchToIntraCity)
            ],
          DPP.resolvesTripTypes = True,
          DPP.tierUpdates =
            [DPP.TierUpdate t.serviceTierType t.isSelected (t.autoAcceptance >>= (.isSelected)) | t <- tiers]
        }

  -- The app sends the whole screen back, locked values included: save only what the driver owns.
  let sentRental = DPP.valueToSave locks DDPP.Rental canSwitchToRental
      sentInterCity = DPP.valueToSave locks DDPP.InterCity canSwitchToInterCity
      sentIntraCity = DPP.valueToSave locks DDPP.IntraCity canSwitchToIntraCity
  whenJust (DPP.valueToSave locks DDPP.AirConditioned ((.isWorking) <$> airConditioned)) $ \acOn ->
    SDO.checkAndUpdateAirConditioned False acOn personId merchantOperatingCityId cityVehicleServiceTiers Nothing False
  driverInfo <- QDI.findById personId >>= fromMaybeM DriverInfoNotFound
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)

  -- Same lock checkAndAutoDisableWalletGatedTiers takes: a concurrent wallet-debit revoke must not
  -- interleave its strip between this read and these writes.
  Redis.withWaitAndLockRedisWithTimeout (selectedServiceTiersLockKey personId) 5 10 50000 $ do
    vehicle <- QVehicle.findById personId >>= fromMaybeM (VehicleNotFound personId.getId)

    -- Needs the driver's own tags for auto-accept opt-in; duplicates a fetch fetchVehicleTierForDriverWithUsageRestriction does internally, accepted for one cheap KV lookup.
    person <- PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
    -- Tiers (and auto-accept) a lock adds or removes were sent back as shown; they keep the driver's own choice.
    -- The locks the check judged against, so a lock window closing in between can't change what's kept.
    locked <- DPP.applyPreferenceLocks locks (DPP.DriverRecords person driverInfo vehicle)
    let ownSelected = ownValue vehicle.selectedServiceTiers
        ownAutoAccept = fromMaybe [] (ownValue vehicle.selectedAutoAcceptTiers)
        lockChangedTiers =
          filter (`notElem` ownSelected) locked.selectedServiceTiers
            <> filter (`notElem` locked.selectedServiceTiers) ownSelected
            <> filter (`notElem` ownAutoAccept) locked.selectedAutoAcceptTiers
        ownTiers = filter (\tier -> tier.serviceTierType `notElem` lockChangedTiers) tiers
    now <- getCurrentTime
    let hasAutoAssignTag tier =
          Yudhishthira.elemTagValue (LYT.TagName "AutoAssign") (show tier) (Yudhishthira.filterExpiredTags' now (fromMaybe [] person.driverTag))

    -- A fleet that doesn't let its drivers toggle auto-assign keeps its auto-accept tiers as they are.
    fleetLocksAutoAssign <- maybe False (not . (.allowDriverToToggle)) <$> FleetDriverSettings.autoAssignConfigInHours merchantOperatingCityId person
    -- Single pass over the driver's own filtered tier list, not cityVehicleServiceTiers -- force-select must never bypass isUsageRestricted.
    driverVehicleServiceTierTypes <- fetchVehicleTierForDriverWithUsageRestriction AllowedVariants (Just driverInfo) (Just vehicle) Nothing (Just cityVehicleServiceTiers) personId merchantOperatingCityId
    tierResults <-
      driverVehicleServiceTierTypes `forM` \(driverServiceTier, isUsageRestricted) -> do
        let isAlreadySelected = driverServiceTier.serviceTierType `elem` ownValue vehicle.selectedServiceTiers
            isDefault = vehicle.variant `elem` driverServiceTier.defaultForVehicleVariant
            mbServiceTierDriverRequest = find (\tier -> tier.serviceTierType == driverServiceTier.serviceTierType) ownTiers
            isSelectedByDriver = maybe isAlreadySelected (.isSelected) mbServiceTierDriverRequest
            -- A tier a lock changed keeps the driver's own auto-accept: an omitted request would read as an opt-in.
            AutoAcceptSignal {wantsAutoAccept, shouldForceBaseTier}
              | driverServiceTier.serviceTierType `elem` lockChangedTiers =
                AutoAcceptSignal {wantsAutoAccept = driverServiceTier.serviceTierType `elem` ownAutoAccept, shouldForceBaseTier = False}
              | otherwise = computeAutoAcceptSignal hasAutoAssignTag vehicle driverServiceTier mbServiceTierDriverRequest
            -- shouldForceBaseTier is gated below by isUsageRestricted+wallet like every other path -- never a bypass.
            isSelected = isSelectedByDriver || (isDefault && vehicle.category /= Just DVC.AMBULANCE) || shouldForceBaseTier -- Suppressing isDefault check for Ambulance
            -- A DISABLED config must not gate anything: mode-only match would still strip the
            -- base tier on wallet shortfall for a tier ops believes is off.
            isAutoAcceptOnlyTier = maybe False (\cfg -> cfg.enabled && cfg.mode == DC.AutoAcceptOnly) driverServiceTier.autoAcceptanceConfig
            -- With enableWalletGatedTierCheck off, no wallet check runs in this write path, and none
            -- runs in the debit-driven auto-revoke either (PostActions.runPostActionsForAccount
            -- gates the call on the same flag). Dispatch time never wallet-checks (see attemptPriorityDirectAssign).
            walletGateEnabled = fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck
        if not isUsageRestricted && isSelected
          then do
            -- Only call checkMinWalletBalance (a real DB query) when its result actually matters:
            -- an AutoAcceptOptional tier the driver isn't requesting auto-accept for never consults it.
            let walletCheckNeeded = walletGateEnabled && (isAutoAcceptOnlyTier || wantsAutoAccept)
            hasSufficientWalletBalance <- if walletCheckNeeded then checkMinWalletBalance driverServiceTier personId else pure True
            -- AutoAcceptOnly has no non-priority existence, so insufficient wallet drops the base tier too.
            -- AutoAcceptOptional base-tier eligibility stays wallet-independent, matching checkAndAutoDisableWalletGatedTiers.
            let baseTierSurvivesWalletCheck = hasSufficientWalletBalance || not isAutoAcceptOnlyTier
            pure
              ( if baseTierSurvivesWalletCheck then Just driverServiceTier.serviceTierType else Nothing,
                if hasSufficientWalletBalance && wantsAutoAccept then Just driverServiceTier.serviceTierType else Nothing
              )
          else pure (Nothing, Nothing)
    -- Rating-gated tiers (vehicleRating threshold set) are eligibility-driven, not
    -- opt-in: the driver's toggle cannot remove one the vehicle qualifies for — an
    -- automated recompute would re-add it on the next rating/AC event anyway.
    let ratingGatedTiers = [t.serviceTierType | (t, isUsageRestricted) <- driverVehicleServiceTierTypes, not isUsageRestricted, isJust t.vehicleRating]
        selectedServiceTierTypes = DL.nub $ mapMaybe fst tierResults <> ratingGatedTiers
        -- Auto-assign the fleet gave stays on while the driver keeps the tier; the base tier follows their choice.
        fleetKeptAutoAcceptTiers = [tier | fleetLocksAutoAssign, tier <- fromMaybe [] (ownValue vehicle.selectedAutoAcceptTiers), hasAutoAssignTag tier, tier `elem` selectedServiceTierTypes]
        selectedAutoAcceptTierTypes = DL.nub $ mapMaybe snd tierResults <> fleetKeptAutoAcceptTiers
    QVehicle.updateSelectedServiceTiers selectedServiceTierTypes personId
    QVehicle.updateSelectedAutoAcceptTiers selectedAutoAcceptTierTypes personId

    {- Atleast one intercity/rental/airport non usage restricted service tier should be selected for getting respective rides -}
    let canSwitchToInterCity' =
          foldl
            ( \canSwitchToInterCityForAnyServiceTierSoFar (selectedServiceTier, isUsageRestricted) ->
                if isUsageRestricted
                  then canSwitchToInterCityForAnyServiceTierSoFar
                  else canSwitchToInterCityForAnyServiceTierSoFar || (fromMaybe (ownValue driverInfo.canSwitchToInterCity) sentInterCity && fromMaybe True selectedServiceTier.isIntercityEnabled)
            )
            False
            driverVehicleServiceTierTypes
        canSwitchToRental' =
          foldl
            ( \canSwitchToRentalsForAnyServiceTierSoFar (selectedServiceTier, isUsageRestricted) ->
                if isUsageRestricted
                  then canSwitchToRentalsForAnyServiceTierSoFar
                  else canSwitchToRentalsForAnyServiceTierSoFar || (fromMaybe (ownValue driverInfo.canSwitchToRental) sentRental && fromMaybe True selectedServiceTier.isRentalsEnabled)
            )
            False
            driverVehicleServiceTierTypes

        canSwitchToIntraCity' =
          if any (\(st, _) -> st.vehicleCategory == Just DVC.CAR) driverVehicleServiceTierTypes && (canSwitchToInterCity' || canSwitchToRental')
            then fromMaybe (ownValue driverInfo.canSwitchToIntraCity) sentIntraCity
            else True

    QDI.updateRentalInterCityAndIntraCitySwitch canSwitchToRental' canSwitchToInterCity' canSwitchToIntraCity' personId
    unless (enableForAirport == DI.BLOCKED || enableForAirport == driverInfo.enableForAirport) $
      QDI.updateAirportSwitch enableForAirport Nothing Nothing personId

  return Success
  where
    -- Tiers with no minWalletBalance set are unaffected.
    checkMinWalletBalance :: VehicleServiceTier -> Kernel.Types.Id.Id Domain.Types.Person.Person -> Environment.Flow Bool
    checkMinWalletBalance serviceTier driverId =
      case serviceTier.autoAcceptanceConfig >>= (.minWalletBalance) of
        Nothing -> pure True
        Just minBalance -> do
          mbBalance <- SFWallet.getWalletBalanceByOwner SFPrepaid.counterpartyDriver driverId.getId
          pure $ maybe False (>= minBalance) mbBalance

postDriverRegisterSsn ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.DriverOnboardingV2.SSNReq ->
    Environment.Flow APISuccess
  )
postDriverRegisterSsn (mbPersonId, _, _) API.Types.UI.DriverOnboardingV2.SSNReq {..} = do
  driverId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  ssnEnc <- encrypt ssn
  mbSsnEntry <- QDriverSSN.findBySSN (ssnEnc & hash)
  whenJust mbSsnEntry $ \ssnEntry -> do
    unless (ssnEntry.driverId == driverId) $ throwError (InvalidRequest "SSN Already linked to another Driver.")
  ssnEntry <- buildDriverSSN ssnEnc driverId
  QDriverSSN.upsert ssnEntry
  return Success
  where
    buildDriverSSN ssnEnc driverId = do
      id <- generateGUID
      return $
        Domain.Types.DriverSSN.DriverSSN
          { id,
            driverId,
            ssn = ssnEnc,
            verificationStatus = Documents.MANUAL_VERIFICATION_REQUIRED,
            rejectReason = Nothing
          }

postDriverBackgroundVerification ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postDriverBackgroundVerification (mbPersonId, merchantId, merchantOpCityId) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  driverInfo <- runInReplica $ QDI.findById personId >>= fromMaybeM DriverInfoNotFound
  merchantOpCity <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
  mbBackgroundVerification <- QBV.findByDriverId personId
  candidateId <-
    case mbBackgroundVerification of
      Just backgroundVerification -> return backgroundVerification.candidateId
      Nothing -> do
        candidate <- BackgroundVerificationT.createCandidate merchantId merchantOpCityId =<< buildCreateCandidateReq person driverInfo merchantOpCity
        return candidate.id
  invitation <- BackgroundVerificationT.createInvitation merchantId merchantOpCityId $ buildCreateInvitationReq merchantOpCity candidateId
  QBV.upsert =<< buildBackgroundVerification personId candidateId invitation
  return Success
  where
    buildBackgroundVerification personId candidateId invitation = do
      now <- getCurrentTime
      return $
        BackgroundVerification
          { candidateId = candidateId,
            driverId = personId,
            invitationId = invitation.id,
            invitationUrl = invitation.invitationUrl,
            reportId = Nothing,
            invitationStatus = Documents.PENDING,
            reportStatus = Documents.PENDING,
            expiresAt = invitation.expiresAt,
            merchantId = merchantId,
            merchantOperatingCityId = merchantOpCityId,
            createdAt = now,
            updatedAt = now
          }

    buildCreateCandidateReq person driverInfo merchantOpCity = do
      email <- person.email & fromMaybeM (DriverEmailNotFound person.id.getId)
      mobileNumber <- mapM decrypt person.mobileNumber
      return $
        BackgroundVerification.CreateCandidateReq
          { email = email,
            ssn = Nothing,
            firstName = person.firstName,
            middleName = Nothing,
            lastName = person.lastName,
            phone = mobileNumber,
            dob = driverInfo.driverDob,
            workLocationCountry = merchantOpCity.country,
            workLocationState = merchantOpCity.state,
            workLocationCity = merchantOpCity.city,
            driverLicenseNumber = Nothing,
            driverLicenseState = Nothing,
            zipCode = Nothing
          }

    buildCreateInvitationReq merchantOpCity candidateId =
      BackgroundVerification.CreateInvitationReqI
        { candidateId = candidateId,
          workLocationCountry = merchantOpCity.country,
          workLocationState = merchantOpCity.state,
          workLocationCity = merchantOpCity.city
        }

postDriverRegisterPancard ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.DriverOnboardingV2.DriverPanReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postDriverRegisterPancard (mbPersonId, merchantId, merchantOpCityId) req = postDriverRegisterPancardHelper (mbPersonId, merchantId, merchantOpCityId) False False req

postDriverRegisterPancardHelper ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Bool -> -- isDashboard
    Bool -> -- isDigiLockerFlow (server-controlled flag to skip verification for DigiLocker-verified documents)
    API.Types.UI.DriverOnboardingV2.DriverPanReq ->
    Flow APISuccess
  )
postDriverRegisterPancardHelper (mbPersonId, merchantId, merchantOpCityId) isDashboard isDigiLockerFlow req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  merchantServiceUsageConfig <-
    getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  let mbPanVerificationService =
        (if isDashboard then merchantServiceUsageConfig.dashboardPanVerificationService else merchantServiceUsageConfig.panVerificationService)

  storage <- SVerifiedDoc.documentStorageFor merchantOpCityId personId DTO.PanCard Nothing
  mbPanInfo <- if storage == SDO.TypedDocumentStorage then QDPC.findUnInvalidByPanNumber req.panNumber else pure Nothing
  whenJust mbPanInfo $ \panInfo -> do
    when (panInfo.driverId /= personId) $ do
      ImageQuery.deleteById req.imageId1
      throwError $ DocumentAlreadyLinkedToAnotherDriver "PAN"
    when (panInfo.verificationStatus == Documents.MANUAL_VERIFICATION_REQUIRED) $ do
      ImageQuery.deleteById req.imageId1
      throwError $ DocumentUnderManualReview "PAN"
    when (panInfo.verificationStatus == Documents.VALID) $ do
      ImageQuery.deleteById req.imageId1
      throwError $ DocumentAlreadyValidated "PAN"
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  SDO.validateIndividualPANCheck transporterConfig person req.panNumber
  panDocConfig <-
    listToMaybe
      <$> DocConfigs.findDocConfigs
        DocConfigs.DocConfigContext
          { merchantOperatingCityId = person.merchantOperatingCityId,
            requestorId = person.id,
            docsRequired = DocConfigs.Driver,
            documentType = Just DTO.PanCard,
            vehicleCategory = Just DVC.CAR
          }
      >>= fromMaybeM (DocumentVerificationConfigNotFound merchantOpCityId.getId (show DTO.PanCard))
  let isHyperVergeFlow = mbPanVerificationService == Just VI.HyperVerge
      skipProviderValidation =
        not isDigiLockerFlow
          && not isHyperVergeFlow
          && fromMaybe False panDocConfig.doNotValidateDuringOnboarding
  if
      | storage == SDO.ImageOnlyStorage ->
        logInfo $ "PAN of " <> personId.getId <> " is image only in its config, keeping only the uploaded image"
      | storage == SDO.CommonDocumentStorage -> do
        (verificationStatus, mbNameFromGovtDB) <-
          if
              | skipProviderValidation -> pure (Documents.PENDING, Nothing)
              | isDigiLockerFlow -> pure (Documents.VALID, Nothing)
              | otherwise -> case mbPanVerificationService of
                Just VI.HyperVerge -> callHyperVerge
                Just VI.Idfy -> callIdfy transporterConfig person.id.getId
                _ -> pure (Documents.VALID, Nothing)
        let updatedReq = req {API.Types.UI.DriverOnboardingV2.nameOnGovtDB = mbNameFromGovtDB <|> req.nameOnGovtDB}
        panCardDetails <- buildPanCard merchantId person updatedReq verificationStatus (Just merchantOpCityId)
        SVerifiedDoc.saveVerifiedCommonDocumentWithBack person merchantOpCityId panCardDetails.documentImageId1 panCardDetails.documentImageId2 DTO.PanCard (SVerifiedDoc.panCardDocumentData panCardDetails) verificationStatus
        unless skipProviderValidation $
          void $ withTryCatch "postDriverRegisterPancardHelper:dropImagesProcessingAccess" $ dropImagesProcessingAccess (panCardDetails.documentImageId1 : maybeToList panCardDetails.documentImageId2)
      | otherwise ->
        if skipProviderValidation
          then do
            mbDriverPanCard <- QDPC.findByDriverId personId
            panCardDetails <- buildPanCard merchantId person req Documents.PENDING (Just merchantOpCityId)
            QDPC.upsertPanRecord panCardDetails mbDriverPanCard
          else do
            (verificationStatus, mbNameFromGovtDB) <-
              if isDigiLockerFlow
                then pure (Documents.VALID, Nothing)
                else case mbPanVerificationService of
                  Just VI.HyperVerge -> callHyperVerge
                  Just VI.Idfy -> callIdfy transporterConfig person.id.getId
                  _ -> pure (Documents.VALID, Nothing)

            let updatedReq = req {API.Types.UI.DriverOnboardingV2.nameOnGovtDB = mbNameFromGovtDB <|> req.nameOnGovtDB}
            mbDriverPanCard <- QDPC.findByDriverId personId
            panCardDetails <- buildPanCard merchantId person updatedReq verificationStatus (Just merchantOpCityId)
            QDPC.upsertPanRecord panCardDetails mbDriverPanCard
            void $ withTryCatch "postDriverRegisterPancardHelper:dropImagesProcessingAccess" $ dropImagesProcessingAccess (panCardDetails.documentImageId1 : maybeToList panCardDetails.documentImageId2)
            let allowPanAadhaarLink = fromMaybe True transporterConfig.allowPanAadhaarLinkage
            unless allowPanAadhaarLink $
              logInfo $
                "PanAadhaarLink postDriverRegisterPancard: skipped (allowPanAadhaarLinkage=false) driverId="
                  <> personId.getId
            when allowPanAadhaarLink $ do
              mdriverPanCard <- QDPC.findByDriverId personId
              when (isNothing mdriverPanCard) $
                logInfo $
                  "PanAadhaarLink postDriverRegisterPancard: skipped (no DriverPanCard row yet after upsert — unexpected) driverId="
                    <> personId.getId
              whenJust mdriverPanCard $ \driverPanCard -> do
                panNumber <- decrypt driverPanCard.panCardNumber
                mbAadhaarCard <- SDocRead.findDriverAadhaarCard person.id
                mbAadhaarNumber <- traverse decrypt (mbAadhaarCard >>= (.aadhaarNumber))
                when (isNothing mbAadhaarNumber) $
                  logInfo $
                    "PanAadhaarLink postDriverRegisterPancard: skipped (no aadhaarNumber; Aadhaar not on file or field empty) driverId="
                      <> personId.getId
                      <> " hasAadhaarRow="
                      <> show (isJust mbAadhaarCard)
                case req.nameOnCard of
                  Just name_ -> void $ PersonQuery.updateName name_ person.id
                  Nothing -> pure ()
                whenJust mbAadhaarNumber $ \aadhaarNumber -> do
                  let panAadhaarLinkReq = VI.VerifyPanAadhaarLinkAsyncReq {panNumber, aadhaarNumber, driverId = person.id.getId}
                  logInfo $
                    "PanAadhaarLink postDriverRegisterPancard: calling verifyPanAadhaarLinkAsync driverId="
                      <> personId.getId
                      <> " req="
                      <> show panAadhaarLinkReq
                  verifyRes <-
                    Verification.verifyPanAadhaarLinkAsync person.merchantId merchantOpCityId panAadhaarLinkReq
                  logInfo $
                    "PanAadhaarLink postDriverRegisterPancard: verifyPanAadhaarLinkAsync returned requestor="
                      <> show verifyRes.requestor
                      <> " requestId="
                      <> verifyRes.requestId
                      <> " driverId="
                      <> personId.getId
                  case verifyRes.requestor of
                    VerificationTypes.Idfy -> do
                      encPan <- encrypt panNumber
                      now <- getCurrentTime
                      ivEntity <- mkIdfyVerificationEntityPanAadhaarLink person driverPanCard.documentImageId1 verifyRes.requestId now encPan
                      IVQuery.create ivEntity
                      logInfo $
                        "PanAadhaarLink postDriverRegisterPancard: IdfyVerification row created requestId="
                          <> verifyRes.requestId
                          <> " driverId="
                          <> personId.getId
                    _ -> do
                      logError $
                        "PanAadhaarLink postDriverRegisterPancard: no IdfyVerification row — requestor is not Idfy requestor="
                          <> show verifyRes.requestor
                          <> " requestId="
                          <> verifyRes.requestId
                          <> " driverId="
                          <> personId.getId
                      throwError $ InternalError ("Service provider not configured for PAN-Aadhaar linkage. Provider: " <> show verifyRes.requestor)
  return Success
  where
    getImage :: Id Image.Image -> Flow Text
    getImage imageId = do
      imageMetadata <- ImageQuery.findById imageId >>= fromMaybeM (ImageNotFound imageId.getId)
      unless (imageMetadata.verificationStatus == Just Documents.VALID) $ throwError (ImageNotValid imageId.getId)
      unless (imageMetadata.imageType == DTO.PanCard) $
        throwError (ImageInvalidType (show DTO.PanCard) "")
      Redis.withWaitAndLockRedis (SDO.imageS3Lock (imageMetadata.s3Path)) 5 50000 $
        readDocument imageMetadata
    checkIfGenuineReq :: (ServiceFlow m r) => API.Types.UI.DriverOnboardingV2.DriverPanReq -> m (Maybe Text)
    checkIfGenuineReq API.Types.UI.DriverOnboardingV2.DriverPanReq {..} = do
      (txnId, valStatus) <- CME.fromMaybeM (Image.throwValidationError (Just imageId1) Nothing (Just "Cannot find necessary data for SDK response!!!!")) (return $ (,) <$> transactionId <*> validationStatus)
      hvResp <- Verification.verifySdkResp merchantId merchantOpCityId (VI.VerifySdkDataReq txnId)
      (respTxnId, respStatus, respUserDetails) <- CME.fromMaybeM (Image.throwValidationError (Just imageId1) Nothing (Just "Invalid data recieved while validating data.")) (return $ (,,) <$> hvResp.transactionId <*> hvResp.status <*> hvResp.userDetails)
      when (respTxnId /= txnId) $ void $ Image.throwValidationError (Just imageId1) Nothing Nothing
      when (Image.convertHVStatusToValidationStatus respStatus /= valStatus) $ void $ Image.throwValidationError (Just imageId1) Nothing Nothing
      case respUserDetails of
        VI.HVPanFlow (VI.PanFlow {..}) -> do
          panNum <- CME.fromMaybeM (Image.throwValidationError (Just imageId1) Nothing (Just "PAN number not found in SDK validation response even though it's compulsory for Pan")) (return pan)
          when (panNumber /= panNum) $ void $ Image.throwValidationError (Just imageId1) Nothing Nothing
          when (nameOnCard /= name) $ void $ Image.throwValidationError (Just imageId1) Nothing Nothing
          when (isJust dateOfBirth && (formatUTCToDateString <$> dateOfBirth) /= (T.unpack <$> dob)) $ do
            logDebug $ "date of Birth and dob is : " <> show (formatUTCToDateString <$> dateOfBirth) <> " " <> show dob
            void $ Image.throwValidationError (Just imageId1) Nothing Nothing
          pure name
        _ -> Image.throwValidationError (Just imageId1) Nothing Nothing >> pure Nothing
      where
        formatUTCToDateString :: UTCTime -> String
        formatUTCToDateString utcTime = formatTime defaultTimeLocale "%d-%m-%Y" utcTime
    callHyperVerge :: Flow (Documents.VerificationStatus, Maybe Text)
    callHyperVerge = do
      mbNameFromGovtDB <- checkIfGenuineReq req
      pure (Documents.VALID, mbNameFromGovtDB)
    callIdfy :: TransporterConfig -> Text -> Flow (Documents.VerificationStatus, Maybe Text)
    callIdfy transporterConfig personId = do
      image1 <- getImage req.imageId1
      resp <-
        Verification.extractPanImage merchantId merchantOpCityId $
          Verification.ExtractImageReq
            { image1 = image1,
              image2 = Nothing,
              driverId = personId
            }
      logDebug $ show resp
      case resp.extractedPan of
        Just extractedPan -> do
          let extractedPanNo = preProcessDocumentIdentifier transporterConfig <$> extractedPan.id_number
          unless (extractedPanNo == Just req.panNumber) $
            throwError $ InvalidRequest "Invalid Image, PAN number not matching."
          pure (Documents.VALID, extractedPan.name_on_card)
        Nothing -> throwError $ InvalidRequest "Invalid PAN image"

buildPanCard ::
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Domain.Types.Person.Person ->
  API.Types.UI.DriverOnboardingV2.DriverPanReq ->
  Documents.VerificationStatus ->
  Maybe (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity) ->
  Environment.Flow DPC.DriverPanCard
buildPanCard merchantId person API.Types.UI.DriverOnboardingV2.DriverPanReq {..} verificationStatus merchantOperatingCityId = do
  now <- getCurrentTime
  id <- generateGUID
  encryptedPan <- encrypt panNumber
  return
    DPC.DriverPanCard
      { consentTimestamp = fromMaybe now consentTimestamp,
        documentImageId1 = imageId1,
        documentImageId2 = imageId2,
        driverDob = dateOfBirth,
        driverId = person.id,
        driverName = Just $ fromMaybe person.firstName nameOnCard,
        failedRules = [],
        id = id,
        panCardNumber = encryptedPan,
        merchantId = Just merchantId,
        createdAt = now,
        updatedAt = now,
        verificationStatus = verificationStatus,
        driverNameOnGovtDB = nameOnGovtDB,
        panAadhaarLinkage = Nothing,
        rejectReason = Nothing,
        ..
      }

postDriverRegisterGstin ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.DriverOnboardingV2.DriverGstinReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postDriverRegisterGstin (mbPersonId, merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  merchantServiceUsageConfig <-
    getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  let mbGstVerificationService = merchantServiceUsageConfig.gstVerificationService

  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  storage <- SVerifiedDoc.documentStorageFor merchantOpCityId personId DTO.GSTCertificate Nothing
  mbGstInfo <- if storage == SDO.TypedDocumentStorage then QDGTIN.findUnInvalidByGstNumber req.gstNumber else pure Nothing
  whenJust mbGstInfo $ \gstInfo -> do
    when (gstInfo.driverId /= personId) $ do
      ImageQuery.deleteById req.imageId1
      throwError $ DocumentAlreadyLinkedToAnotherDriver "GSTIN"
    when (gstInfo.verificationStatus == Documents.MANUAL_VERIFICATION_REQUIRED) $ do
      ImageQuery.deleteById req.imageId1
      throwError $ DocumentUnderManualReview "GSTIN"
    when (gstInfo.verificationStatus == Documents.VALID && not (fromMaybe False transporterConfig.allowGstReupload)) $ do
      ImageQuery.deleteById req.imageId1
      throwError $ DocumentAlreadyValidated "GSTIN"
  if storage == SDO.ImageOnlyStorage
    then logInfo $ "GST of " <> personId.getId <> " is image only in its config, keeping only the uploaded image"
    else do
      verificationStatus <- case mbGstVerificationService of
        Just VI.Idfy -> do
          callIdfy transporterConfig person.id.getId
        _ -> pure Documents.VALID

      gstCard <- buildGstCard merchantId person req verificationStatus (Just merchantOpCityId)
      if storage == SDO.CommonDocumentStorage
        then SVerifiedDoc.saveVerifiedCommonDocumentWithBack person merchantOpCityId gstCard.documentImageId1 gstCard.documentImageId2 DTO.GSTCertificate (SVerifiedDoc.gstDocumentData gstCard) verificationStatus
        else QDGTIN.upsertGstinRecord gstCard
      void $ withTryCatch "postDriverRegisterGstin:dropImagesProcessingAccess" $ dropImagesProcessingAccess (gstCard.documentImageId1 : maybeToList gstCard.documentImageId2)
  return Success
  where
    getImage :: Id Image.Image -> Flow Text
    getImage imageId = do
      imageMetadata <- ImageQuery.findById imageId >>= fromMaybeM (ImageNotFound imageId.getId)
      unless (imageMetadata.verificationStatus == Just Documents.VALID) $ throwError (ImageNotValid imageId.getId)
      unless (imageMetadata.imageType == DTO.GSTCertificate) $
        throwError (ImageInvalidType (show DTO.GSTCertificate) "")
      Redis.withWaitAndLockRedis (SDO.imageS3Lock (imageMetadata.s3Path)) 5 50000 $
        readDocument imageMetadata
    callIdfy :: TransporterConfig -> Text -> Flow Documents.VerificationStatus
    callIdfy transporterConfig personId = do
      image1 <- getImage req.imageId1
      resp <-
        Verification.extractGSTImage merchantId merchantOpCityId $
          Verification.ExtractImageReq
            { image1 = image1,
              image2 = Nothing,
              driverId = personId
            }
      logDebug $ show resp
      case resp.extractedGST of
        Just extractedGst -> do
          let extractedGstNo = preProcessDocumentIdentifier transporterConfig <$> extractedGst.gstin
          unless (extractedGstNo == Just req.gstNumber) $
            throwError $ InvalidRequest "Inavlid Image, gst number not matching."
          pure Documents.VALID
        Nothing -> throwError $ InvalidRequest "Invalid gst image"

buildGstCard ::
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Domain.Types.Person.Person ->
  API.Types.UI.DriverOnboardingV2.DriverGstinReq ->
  Documents.VerificationStatus ->
  Maybe (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity) ->
  Environment.Flow DGST.DriverGstin
buildGstCard merchantId person API.Types.UI.DriverOnboardingV2.DriverGstinReq {..} verificationStatus merchantOperatingCityId = do
  now <- getCurrentTime
  id <- generateGUID
  encryptedGst <- encrypt gstNumber
  return
    DGST.DriverGstin
      { documentImageId1 = imageId1,
        documentImageId2 = imageId2,
        driverId = person.id,
        driverName = Just person.firstName,
        address = Nothing,
        constitutionOfBusiness = Nothing,
        merchantOperatingCityId = merchantOperatingCityId,
        legalName = Nothing,
        tradeName = Nothing,
        typeOfRegistration = Nothing,
        dateOfLiability = Nothing,
        isProvisional = Nothing,
        validFrom = Nothing,
        validUpto = Nothing,
        panNumber = Nothing,
        pincode = Nothing,
        stateName = Nothing,
        id = id,
        gstin = encryptedGst,
        merchantId = Just merchantId,
        createdAt = now,
        updatedAt = now,
        verificationStatus = verificationStatus,
        rejectReason = Nothing,
        ..
      }

getDriverRegisterGetLiveSelfie ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Image.SelfieFetchStatus ->
    Environment.Flow API.Types.UI.DriverOnboardingV2.GetLiveSelfieResp
  )
getDriverRegisterGetLiveSelfie (mbPersonId, _, _) requiredStatus = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  imageEntity <- ImageQuery.findByPersonIdImageTypeAndValidationStatus personId DTO.ProfilePhoto requiredStatus >>= fromMaybeM (ImageNotFound $ "Selfie image with requiredStatus = " <> show requiredStatus <> " for personId = " <> show personId)
  image <- S3.get $ T.unpack imageEntity.s3Path
  return $ API.Types.UI.DriverOnboardingV2.GetLiveSelfieResp image

postDriverRegisterAadhaarCard ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.DriverOnboardingV2.AadhaarCardReq ->
    Environment.Flow APISuccess
  )
postDriverRegisterAadhaarCard (mbPersonId, merchantId, merchantOperatingCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")

  -- SDK validation (HyperVerge-specific)
  checkIfGenuineReq req

  storage <- SVerifiedDoc.documentStorageFor merchantOperatingCityId personId DTO.AadhaarCard Nothing
  if storage == SDO.ImageOnlyStorage
    then logInfo $ "Aadhaar of " <> personId.getId <> " is image only in its config, keeping only the uploaded images"
    else do
      -- Duplicate/status checks
      validateAadhaarChecks personId

      -- Create and store Aadhaar record
      storeAadhaarRecord storage personId merchantId merchantOperatingCityId req

  -- Trigger PAN-Aadhaar linkage if PAN card already exists
  person <- PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mbAadhaarCard <- SDocRead.findDriverAadhaarCard personId
  mbAadhaarNumber <- traverse decrypt (mbAadhaarCard >>= (.aadhaarNumber))
  when (isNothing mbAadhaarNumber) $
    logInfo $
      "PanAadhaarLink postDriverRegisterAadhaarCard: skipped (no aadhaarNumber after upsert) driverId="
        <> personId.getId
  whenJust mbAadhaarNumber $ \aadhaarNumber -> do
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
    let allowPanAadhaarLink = fromMaybe True transporterConfig.allowPanAadhaarLinkage
    unless allowPanAadhaarLink $
      logInfo $
        "PanAadhaarLink postDriverRegisterAadhaarCard: skipped (allowPanAadhaarLinkage=false) driverId="
          <> personId.getId
    case req.nameOnCard of
      Just name_ -> void $ PersonQuery.updateName name_ person.id
      Nothing -> pure ()
    when allowPanAadhaarLink $ do
      mdriverPanCard <- QDPC.findByDriverId personId
      when (isNothing mdriverPanCard) $
        logInfo $
          "PanAadhaarLink postDriverRegisterAadhaarCard: skipped (no DriverPanCard) driverId="
            <> personId.getId
      whenJust mdriverPanCard $ \driverPanCard -> do
        panNumber <- decrypt driverPanCard.panCardNumber
        let panAadhaarLinkReq = VI.VerifyPanAadhaarLinkAsyncReq {panNumber, aadhaarNumber, driverId = person.id.getId}
        logInfo $
          "PanAadhaarLink postDriverRegisterAadhaarCard: calling verifyPanAadhaarLinkAsync driverId="
            <> personId.getId
            <> " req="
            <> show panAadhaarLinkReq
        verifyRes <-
          Verification.verifyPanAadhaarLinkAsync person.merchantId merchantOperatingCityId panAadhaarLinkReq
        logInfo $
          "PanAadhaarLink postDriverRegisterAadhaarCard: verifyPanAadhaarLinkAsync returned requestor="
            <> show verifyRes.requestor
            <> " requestId="
            <> verifyRes.requestId
            <> " driverId="
            <> personId.getId
        case verifyRes.requestor of
          VerificationTypes.Idfy -> do
            encPan <- encrypt panNumber
            now <- getCurrentTime
            ivEntity <- mkIdfyVerificationEntityPanAadhaarLink person driverPanCard.documentImageId1 verifyRes.requestId now encPan
            IVQuery.create ivEntity
            logInfo $
              "PanAadhaarLink postDriverRegisterAadhaarCard: IdfyVerification row created requestId="
                <> verifyRes.requestId
                <> " driverId="
                <> personId.getId
          _ -> do
            logError $
              "PanAadhaarLink postDriverRegisterAadhaarCard: no IdfyVerification row — requestor is not Idfy requestor="
                <> show verifyRes.requestor
                <> " requestId="
                <> verifyRes.requestId
                <> " driverId="
                <> personId.getId
            throwError $ InternalError ("Service provider not configured for PAN-Aadhaar linkage. Provider: " <> show verifyRes.requestor)

  return Success
  where
    checkIfGenuineReq :: (ServiceFlow m r) => API.Types.UI.DriverOnboardingV2.AadhaarCardReq -> m ()
    checkIfGenuineReq aadhaarReq = do
      hvResp <- Verification.verifySdkResp merchantId merchantOperatingCityId (VI.VerifySdkDataReq aadhaarReq.transactionId)
      (respTxnId, respStatus, respUserDetails) <- CME.fromMaybeM (Image.throwValidationError aadhaarReq.aadhaarBackImageId aadhaarReq.aadhaarFrontImageId (Just "Invalid data recieved while validating data.")) (return $ (,,) <$> hvResp.transactionId <*> hvResp.status <*> hvResp.userDetails)
      when (respTxnId /= aadhaarReq.transactionId) $ void $ Image.throwValidationError aadhaarReq.aadhaarBackImageId aadhaarReq.aadhaarFrontImageId Nothing
      when (Image.convertHVStatusToValidationStatus respStatus /= aadhaarReq.validationStatus) $ void $ Image.throwValidationError aadhaarReq.aadhaarBackImageId aadhaarReq.aadhaarFrontImageId Nothing
      case respUserDetails of
        VI.HVAadhaarFlow hvRespDetails -> do
          when (aadhaarReq.maskedAadhaarNumber /= hvRespDetails.idNumber) $ void $ Image.throwValidationError aadhaarReq.aadhaarBackImageId aadhaarReq.aadhaarFrontImageId Nothing
          when (aadhaarReq.nameOnCard /= hvRespDetails.fullName) $ void $ Image.throwValidationError aadhaarReq.aadhaarBackImageId aadhaarReq.aadhaarFrontImageId Nothing
          when (aadhaarReq.dateOfBirth /= hvRespDetails.dob) $ void $ Image.throwValidationError aadhaarReq.aadhaarBackImageId aadhaarReq.aadhaarFrontImageId Nothing
          when (aadhaarReq.address /= hvRespDetails.address) $ void $ Image.throwValidationError aadhaarReq.aadhaarBackImageId aadhaarReq.aadhaarFrontImageId Nothing
        _ -> void $ Image.throwValidationError aadhaarReq.aadhaarBackImageId aadhaarReq.aadhaarFrontImageId Nothing

-- | Validate Aadhaar checks (duplicate and status checks)
-- Separated from SDK validation for DigiLocker flow
validateAadhaarChecks ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id Domain.Types.Person.Person ->
  m ()
validateAadhaarChecks personId = do
  prevTry <- SDocRead.findDriverAadhaarCard personId
  whenJust prevTry $ \aadhaarEntity -> do
    when (aadhaarEntity.verificationStatus == Documents.MANUAL_VERIFICATION_REQUIRED) $
      throwError $ DocumentUnderManualReview "Aadhaar"
    when (aadhaarEntity.verificationStatus == Documents.VALID) $
      throwError $ DocumentAlreadyValidated "Aadhaar"

-- | Create and store Aadhaar record
-- Can be called independently from DigiLocker (without SDK validation)
createAadhaarRecord ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r, HasField "documentVault" r (Maybe DocumentVault)) =>
  Id Domain.Types.Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  API.Types.UI.DriverOnboardingV2.AadhaarCardReq -> -- Request with all fields
  m ()
createAadhaarRecord personId merchantId merchantOperatingCityId req = do
  aadhaarCard <- buildAadhaarRecord personId merchantId merchantOperatingCityId req
  QAadhaarCard.upsertAadhaarRecord aadhaarCard
  void $ withTryCatch "createAadhaarRecord:dropImagesProcessingAccess" $ dropImagesProcessingAccess (catMaybes [req.aadhaarFrontImageId, req.aadhaarBackImageId])

storeAadhaarRecord ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r, HasField "documentVault" r (Maybe DocumentVault)) =>
  SDO.DocumentStorage ->
  Id Domain.Types.Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  API.Types.UI.DriverOnboardingV2.AadhaarCardReq ->
  m ()
storeAadhaarRecord storage personId merchantId merchantOperatingCityId req = case (storage, req.aadhaarFrontImageId) of
  (SDO.CommonDocumentStorage, Just frontImageId) -> do
    aadhaarCard <- buildAadhaarRecord personId merchantId merchantOperatingCityId req
    person <- PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
    SVerifiedDoc.saveVerifiedCommonDocumentWithBack person merchantOperatingCityId frontImageId req.aadhaarBackImageId DTO.AadhaarCard (SVerifiedDoc.aadhaarCardDocumentData aadhaarCard) aadhaarCard.verificationStatus
    void $ withTryCatch "storeAadhaarRecord:dropImagesProcessingAccess" $ dropImagesProcessingAccess (catMaybes [req.aadhaarFrontImageId, req.aadhaarBackImageId])
  (SDO.CommonDocumentStorage, Nothing) -> throwError $ InvalidRequest "AadhaarCard needs its front image"
  _ -> createAadhaarRecord personId merchantId merchantOperatingCityId req

buildAadhaarRecord ::
  (MonadFlow m, EncFlow m r) =>
  Id Domain.Types.Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  API.Types.UI.DriverOnboardingV2.AadhaarCardReq ->
  m Domain.Types.AadhaarCard.AadhaarCard
buildAadhaarRecord personId merchantId merchantOperatingCityId API.Types.UI.DriverOnboardingV2.AadhaarCardReq {..} = do
  currTime <- getCurrentTime
  let verificationStatus = Image.convertValidationStatusToVerificationStatus validationStatus
      maskedAadhaarNumber' = maskText <$> maskedAadhaarNumber
  encryptedAadhaarNumber <- traverse encrypt maskedAadhaarNumber
  pure
    Domain.Types.AadhaarCard.AadhaarCard
      { driverId = personId,
        merchantId = merchantId,
        merchantOperatingCityId = merchantOperatingCityId,
        verificationStatus = verificationStatus,
        createdAt = currTime,
        updatedAt = currTime,
        aadhaarNumber = encryptedAadhaarNumber,
        maskedAadhaarNumber = maskedAadhaarNumber',
        driverGender = Nothing,
        driverImage = Nothing,
        driverImagePath = Nothing,
        rejectReason = Nothing,
        ..
      }

getDriverRegisterBankAccountLink ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Maybe DIB.InitiatedBy ->
    Maybe DMPM.PaymentMode ->
    Maybe Text ->
    Environment.Flow API.Types.UI.DriverOnboardingV2.BankAccountLinkResp
  )
-- paymentMode query param is intentionally ignored: the mode comes from the PaymentTest Namma Tag.
getDriverRegisterBankAccountLink (mbPersonId, _, _) mbInitiatedBy _paymentMode mbReturnUrlHost = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ PersonQuery.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let fetchPersonStripeInfo = do
        mbDriverLicense <- runInReplica $ SDocRead.findDriverLicense person.id
        pure
          SPBA.PersonStripeInfo
            { personDob = mbDriverLicense >>= (.driverDob),
              address = Nothing, -- will add later
              idNumber = Nothing, -- will add later
              companyName = Nothing,
              fleetType = Nothing,
              vatNumber = Nothing,
              businessRegistrationNumber = Nothing
            }
  let driverRegisterBankAccountLinkHandle = SPBA.PersonRegisterBankAccountLinkHandle {fetchPersonStripeInfo}
  SPBA.getPersonRegisterBankAccountLink driverRegisterBankAccountLinkHandle (Just $ fromMaybe DIB.DriverApp mbInitiatedBy) mbReturnUrlHost person

getDriverRegisterBankAccountStatus ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Environment.Flow API.Types.UI.DriverOnboardingV2.BankAccountResp
  )
getDriverRegisterBankAccountStatus (mbPersonId, _, merchantOpCityId) mbForceRefresh = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  SPBA.getPersonRegisterBankAccountStatus mbForceRefresh personId merchantOpCityId

-- TDS Certificate validation functions

parseTDSCertificateData :: Text -> Flow API.Types.UI.DriverOnboardingV2.TDSCertificateData
parseTDSCertificateData jsonText =
  case A.eitherDecode (BSL.fromStrict $ encodeUtf8 jsonText) of
    Left err -> throwError $ InvalidRequest $ "Invalid TDS certificate data JSON: " <> show err
    Right data_ -> pure data_

validateTDSCertificate :: API.Types.UI.DriverOnboardingV2.TDSCertificateData -> Flow [API.Types.UI.DriverOnboardingV2.TDSCertificateValidationError]
validateTDSCertificate tdsData = do
  -- Validate each invoice entry
  invoiceErrors <- fmap concat $ mapM validateInvoiceEntry tdsData.tdsCertificates

  -- Check overall amount
  let sumOfTds = sum $ map (.tdsAmountAgainstInvoice) tdsData.tdsCertificates
  let overallError =
        if sumOfTds == tdsData.overallTdsAmount
          then []
          else
            [ API.Types.UI.DriverOnboardingV2.TDSCertificateValidationError
                { field = "overallTdsAmount",
                  invoiceId = "N/A",
                  errorMessage = "Sum of invoice TDS amounts " <> show sumOfTds <> " does not match overall TDS amount " <> show tdsData.overallTdsAmount
                }
            ]

  pure $ overallError <> invoiceErrors

validateInvoiceEntry :: API.Types.UI.DriverOnboardingV2.TDSInvoiceEntry -> Flow [API.Types.UI.DriverOnboardingV2.TDSCertificateValidationError]
validateInvoiceEntry entry = do
  let mkError field errorMessage =
        API.Types.UI.DriverOnboardingV2.TDSCertificateValidationError
          { field,
            invoiceId = entry.invoiceId,
            errorMessage
          }

  let roundTo2 :: HighPrecMoney -> HighPrecMoney
      roundTo2 x = fromIntegral (round (x * 100) :: Integer) / 100

  -- Validate invoice exists in finance_invoice and basic invoice fields
  mbInvoice <- QFinanceInvoice.findById (Id entry.invoiceId)
  let invoiceErrors =
        case mbInvoice of
          Nothing -> [mkError "invoiceId" "Invoice ID not found in records"]
          Just invoice ->
            catMaybes
              [ if utctDay invoice.issuedAt /= utctDay entry.invoiceDate
                  then Just (mkError "invoiceDate" "Invoice date does not match records")
                  else Nothing,
                if invoice.invoiceNumber /= entry.invoiceNumber
                  then Just (mkError "invoiceNumber" "Invoice number does not match records")
                  else Nothing,
                if roundTo2 invoice.totalAmount /= roundTo2 entry.invoiceValue
                  then Just (mkError "invoiceValue" "Invoice value does not match records")
                  else Nothing
              ]

  -- Validate GST/tax details
  taxTxns <- QIndirectTax.findByInvoiceNumber (Just entry.invoiceNumber)
  let totalTaxableValue = sum $ map (.taxableValue) taxTxns
      totalGstAmount = sum $ map (.totalGstAmount) taxTxns

  let taxErrors =
        catMaybes
          [ if roundTo2 totalTaxableValue /= roundTo2 entry.baseValue
              then Just (mkError "baseValue" "Base value does not match records")
              else Nothing,
            if roundTo2 totalGstAmount /= roundTo2 entry.gst
              then Just (mkError "gst" "GST amount does not match records")
              else Nothing
          ]

  pure (invoiceErrors <> taxErrors)

postDriverRegisterLogHvSdkCall ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.DriverOnboardingV2.HVSdkCallLogReq ->
    Environment.Flow APISuccess
  )
postDriverRegisterLogHvSdkCall (mbDriverId, merchantId, merchantOperatingCityId) APITypes.HVSdkCallLogReq {..} = do
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person found")
  HVSdkLogsQuery.create =<< makeHyperVergeSdkLogs driverId
  return Success
  where
    makeHyperVergeSdkLogs driverId = do
      now <- getCurrentTime
      return $
        DomainHVSdkLogs.HyperVergeSdkLogs
          { createdAt = now,
            updatedAt = now,
            ..
          }

postDriverRegisterCommonDocument ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.DriverOnboardingV2.CommonDocumentReq ->
    Environment.Flow APISuccess
  )
postDriverRegisterCommonDocument (mbDriverId, merchantId, merchantOperatingCityId) APITypes.CommonDocumentReq {..} = do
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person found")

  -- Validate that imageId exists if provided
  whenJust imageId $ \imgId -> do
    mbImage <- ImageQuery.findById imgId
    whenNothing_ mbImage $ throwError (InvalidRequest "Image not found")

  -- Validate TDSCertificate document data
  when (documentType == DTO.TDSCertificate) $ do
    tdsData <- parseTDSCertificateData documentData
    validationErrors <- validateTDSCertificate tdsData
    unless (null validationErrors) $ do
      let errorJson = decodeUtf8 $ BSL.toStrict $ A.encode validationErrors
      throwError $ InvalidRequest $ "TDS Certificate validation failed: " <> errorJson

  mbVehicleRcId <- forM registrationNo $ \rcNo -> do
    rc <- RCQuery.findLastVehicleRCWrapper rcNo >>= fromMaybeM (InvalidRequest $ "RC not found for registrationNo: " <> rcNo)
    pure rc.id

  SUniqueFields.claimUniqueFieldValues True merchantId merchantOperatingCityId (Just driverId) mbVehicleRcId documentType documentData
    >>= SUniqueFields.throwIfUniqueFieldConflicts documentType

  -- Create the common document entry
  documentEntry <- buildCommonDocument driverId mbVehicleRcId
  logInfo $ "documentEntry: " <> show documentEntry
  void $ QCommonDriverOnboardingDocumentsExtra.createOrReplaceUnreviewed documentEntry
  return Success
  where
    buildCommonDocument driverId mbVehicleRcId = do
      id <- generateGUID
      now <- getCurrentTime
      let typedDocumentData = DCommonDocData.parseCommonDocumentDataSafe documentType documentData
      return $
        Domain.Types.CommonDriverOnboardingDocuments.CommonDriverOnboardingDocuments
          { id = id,
            documentImageId = imageId,
            documentImageId2 = Nothing,
            driverId = Just driverId,
            rcId = mbVehicleRcId,
            entityId = Nothing,
            documentType = documentType,
            documentData = typedDocumentData,
            rejectReason = Nothing,
            verificationStatus = Documents.MANUAL_VERIFICATION_REQUIRED,
            merchantOperatingCityId = merchantOperatingCityId,
            merchantId = merchantId,
            createdAt = now,
            updatedAt = now
          }

getDriverFleetRcs :: (Maybe (Id Domain.Types.Person.Person), Id Domain.Types.Merchant.Merchant, Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity) -> Maybe Int -> Maybe Int -> Maybe Text -> Flow APITypes.FleetRCListRes
getDriverFleetRcs (mbDriverId, _, merchantOpCityId) limit offset mbSearchString = do
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person found")
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  merchantOperatingCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  mbSearchStringHash <- mapM getDbHash mbSearchString
  driverLinkedRcs <- DAQuery.findAllLinkedByDriverId driverId
  fleetRcs <-
    if transporterConfig.allowDriverToUseFleetRcs == Just True
      then do
        mbFleetDriverAssociation <- FDA.findByDriverId driverId True
        case mbFleetDriverAssociation of
          Nothing -> pure []
          Just fleetDriverAssociation -> do
            let fleetOwnerId = fleetDriverAssociation.fleetOwnerId
            RCQuery.findAllByFleetOwnerIdAndSearchString effectiveLimit offset (Just fleetOwnerId) mbSearchString mbSearchStringHash
      else pure []
  let activeRcId = fmap (.rcId) . DL.find (.isRcActive) $ driverLinkedRcs
  rcs <- mapM (getCombinedRcData driverId merchantOperatingCity transporterConfig activeRcId) fleetRcs
  return $ APITypes.FleetRCListRes rcs
  where
    getCombinedRcData driverId merchantOperatingCity transporterConfig activeRcId rc = do
      rcNo <- decrypt rc.certificateNumber
      let isActive = Just rc.id == activeRcId
      ownership <- SDO.rcDims driverId rc
      isValid <-
        SStatus.fetchAndCheckVehicleDocsValidForEnabling rc merchantOperatingCity transporterConfig ENGLISH rcNo
          `C.catchAll` \_ -> pure False
      return $
        VRC.LinkedRC
          { rcActive = isActive,
            rcDetails = SDO.makeRCAPIEntity ownership rc rcNo,
            isFleetRC = isJust rc.fleetOwnerId,
            isValid = Just isValid
          }
    effectiveLimit = Just $ min 10 (fromMaybe 10 limit)

postDriverLinkToFleet ::
  (Maybe (Id Domain.Types.Person.Person), Id Domain.Types.Merchant.Merchant, Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity) ->
  APITypes.LinkToFleetReq ->
  Flow APISuccess
postDriverLinkToFleet (mbDriverId, merchantId, merchantOperatingCityId) req = do
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person found")
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
  driverFleetAssocs <- FDA.findAllByDriverIdWithStatus driverId
  let fdaForFleetOwner = DL.find (\fda -> fda.fleetOwnerId == req.fleetOwnerId.getId) driverFleetAssocs
  case req.isRevoke of
    Just True -> do
      case fdaForFleetOwner of
        Just fda
          | not fda.isActive -> do
            SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver req.fleetOwnerId driverId) SGuard.UnlinkFromFleet (SGuard.TargetDriver driverId) $
              FDA.revokeFleetDriverAssociation fda.id driverId req.fleetOwnerId
            SOnboardingComms.resetOnboardingAsIfNoFleet transporterConfig driverId
        Just _ -> throwError $ InvalidRequest "Direct revoke is not allowed for active fleet associations"
        Nothing -> throwError $ InvalidRequest "No fleet association found to revoke"
    _ -> do
      case fdaForFleetOwner of
        Just fda | fda.isActive -> throwError $ InvalidRequest "Driver is already linked to this fleet"
        Just _ -> throwError $ InvalidRequest "Driver already has a pending fleet association request with this fleet"
        Nothing -> do
          let requestReason = fromMaybe "Driver requested to join fleet" req.requestReason
          SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver req.fleetOwnerId driverId) SGuard.RequestToFleet (SGuard.TargetDriver driverId) $
            FDA.createFleetDriverAssociationIfNotExists driverId req.fleetOwnerId Nothing (fromMaybe DVC.CAR req.onboardingVehicleCategory) False DFDA.Driver (Just requestReason) (Just merchantId) (Just merchantOperatingCityId) (pure ()) -- created inactive: not part of ACTIVE_DRIVER_COUNT
  return Success

postDriverOnboardingShareLink ::
  (Maybe (Id Domain.Types.Person.Person), Id Domain.Types.Merchant.Merchant, Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity) ->
  Flow APITypes.ShareLinkRes
postDriverOnboardingShareLink (mbDriverId, _, merchantOperatingCityId) = do
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person found")
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
  linkTemplate <- transporterConfig.driverShareLinkTemplate & fromMaybeM (InvalidRequest "Share link is not configured for this city")
  driverInfo <- runInReplica $ QDI.findById driverId >>= fromMaybeM DriverInfoNotFound
  unless (driverInfo.onboardingAs == Just DI.FLEET_DRIVER) $ throwError (InvalidRequest "Only fleet drivers can share their onboarding link")
  let expiryHours = fromMaybe SOnbCommon.defaultDriverShareLinkExpiryHours transporterConfig.driverShareLinkExpiryHours
  codeRes <- TempAppCode.generateTempAppCode (DReg.shareLinkTempAppCodeCfg {ttlSeconds = expiryHours * 3600}) driverId.getId
  let longUrl =
        linkTemplate
          & T.replace (MessageBuilder.templateText "driverId") driverId.getId
          & T.replace (MessageBuilder.templateText "code") codeRes.code
  link <- MessageBuilder.shortenOnboardingLink UrlShortner.DRIVER_CONTROL_CENTER_LINK (expiryHours + 24) longUrl
  pure $ APITypes.ShareLinkRes {link, expiresAt = codeRes.expiresAt}

-- | Vehicle-only RC verify-status (driver app). RC resolved by @registrationNo@/@rcId@; access gated on
--   the calling driver's active DriverRCAssociation. Fleet ownership is not accepted here.
getDriverRegisterVehicleStatus ::
  (Maybe (Id Domain.Types.Person.Person), Id Domain.Types.Merchant.Merchant, Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity) ->
  Maybe Text ->
  Maybe Text ->
  Flow APITypes.RcVerifyStatusResp
getDriverRegisterVehicleStatus (mbPersonId, _, merchantOpCityId) mbRegistrationNo mbRcId = do
  callerId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  (registrationNo, verified, approved, documents) <- rcVerifyStatus (DriverCaller callerId merchantOpCityId) mbRegistrationNo mbRcId False
  pure $ APITypes.RcVerifyStatusResp {registrationNo, verified, approved, documents}

-- | Who is asking for RC verify-status; a sum type so driver-with-no-id / dashboard-with-id are
--   unrepresentable and the driver path can't skip the RC-ownership authz.
data RcVerifyCaller
  = -- | Driver app: authorized against its active DriverRCAssociation. The city is only a config-lookup
    --   key (from the auth token) — NOT matched against the RC's resolved city.
    DriverCaller (Id Domain.Types.Person.Person) (Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity)
  | -- | Dashboard: merchant/city-scoped by ApiAuthV2; the RC's resolved city must match this city.
    DashboardCaller (Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity)

-- | Shared RC verify-status core (UI + dashboard): resolve the RC, authorize the caller, check all
--   mandatory vehicle docs; under @enableBotFlow@ persist RC.verified.
rcVerifyStatus :: RcVerifyCaller -> Maybe Text -> Maybe Text -> Bool -> Flow (Text, Bool, Maybe Bool, [SStatus.DocumentStatusItem])
rcVerifyStatus caller mbRegistrationNo mbRcId enableDocumentMetadata = do
  mbRc <- case (mbRegistrationNo, mbRcId) of
    (Just registrationNo, _) -> VRCE.findLastVehicleRCWrapper registrationNo
    (Nothing, Just rcId) -> RCQuery.findById (Id rcId)
    (Nothing, Nothing) -> throwError (InvalidRequest "Either registrationNo or rcId must be provided")
  case mbRc of
    Just rc -> rcVerifyStatusForRC caller rc enableDocumentMetadata
    -- No RC entity yet (verification still pending, e.g. a missed webhook). Re-pull only the RC asked
    -- about — resolved by registration number from its still-pending row; no number or no row ⇒ nothing
    -- to sync. Reported NO_DOC_AVAILABLE now; it surfaces once onVerifyRC creates the RC.
    Nothing -> do
      -- Flag off ⇒ no lookups, nothing forked; the response is NO_DOC_AVAILABLE either way.
      let merchantOpCityId = case caller of
            DriverCaller _ cityId -> cityId
            DashboardCaller cityId -> cityId
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
      when (transporterConfig.enablePullPendingDocVerification == Just True) $
        whenJust mbRegistrationNo $ \regNo -> do
          merchantServiceUsageConfig <-
            getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
              >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
          let sources = SyncV.pullSourcesFor merchantServiceUsageConfig DTO.VehicleRegistrationCertificate
          rcHash <- getDbHash regNo
          -- Read only the tables 'SyncV.pullSourcesFor' allows.
          mbIdfyRow <- if sources.checkIdfy then IVQueryExtra.findLatestPendingByDocNumberHashAndDocType rcHash DTO.VehicleRegistrationCertificate else pure Nothing
          mbHvRow <- if sources.checkHyperVerge then HVQueryExtra.findLatestPendingByDocNumberHashAndDocType rcHash DTO.VehicleRegistrationCertificate else pure Nothing
          let mbRowKey = (mbIdfyRow <&> (\r -> (r.driverId, r.documentImageId1))) <|> (mbHvRow <&> (\r -> (r.driverId, r.documentImageId1)))
          whenJust mbRowKey $ \(rowDriverId, rowImageId) -> do
            -- A driver caller may only heal its own row; the dashboard is already merchant/city-scoped.
            let callerOwnsRow = case caller of
                  DashboardCaller _ -> True
                  DriverCaller callerId _ -> callerId == rowDriverId
            when callerOwnsRow $ do
              person <- PersonQuery.findById rowDriverId >>= fromMaybeM (PersonNotFound rowDriverId.getId)
              fork "pullRcStatus" $ SyncV.pullRcStatus person rowImageId.getId
      pure (fromMaybe "" (mbRegistrationNo <|> mbRcId), False, Nothing, noDocVehicleStatusItems)

-- | Every vehicle doc as NO_DOC_AVAILABLE — the shape the found-RC path returns for absent docs.
noDocVehicleStatusItems :: [SStatus.DocumentStatusItem]
noDocVehicleStatusItems = map mkNoDoc QDVCExtra.defaultVehicleDocumentTypes
  where
    mkNoDoc dt =
      SStatus.DocumentStatusItem
        { documentType = dt,
          documentId = Nothing,
          verificationStatus = SStatus.NO_DOC_AVAILABLE,
          verificationMessage = Nothing,
          verificationUrl = Nothing,
          s3Path = Nothing,
          imageId = Nothing,
          imageId2 = Nothing,
          documentExpiry = Nothing,
          metadata = Nothing,
          commonDocumentData = Nothing
        }

rcVerifyStatusForRC :: RcVerifyCaller -> DVRC.VehicleRegistrationCertificate -> Bool -> Flow (Text, Bool, Maybe Bool, [SStatus.DocumentStatusItem])
rcVerifyStatusForRC caller rc enableDocumentMetadata = do
  registrationNo <- decrypt rc.certificateNumber
  now <- getCurrentTime
  -- Only the dashboard's city is matched against the RC's resolved city — a driver may legitimately
  -- hold an RC resolved in another city.
  let mbPassedCityId = case caller of
        DashboardCaller cityId -> Just cityId
        DriverCaller _ _ -> Nothing
  -- Authz for driver-app callers; reused below for city so we don't re-query.
  mbCallerAssoc <-
    case caller of
      DashboardCaller _ -> pure Nothing
      DriverCaller callerId _ -> Just <$> (DAQuery.findLinkedByRCIdAndDriverId callerId rc.id now >>= fromMaybeM RCNotLinked)
  -- City from the RC's associated person: caller (driver) → latest driver → fleet owner → RC's own.
  mbAssocPerson <- case mbCallerAssoc of
    Just callerAssoc -> PersonQuery.findById callerAssoc.driverId
    Nothing -> do
      mbDriverId <- fmap (.driverId) <$> DAQuery.findLatestLinkedByRCId rc.id now
      mbPersonId' <- case mbDriverId of
        Just driverId -> pure (Just driverId)
        Nothing -> fmap (.fleetOwnerId) . listToMaybe <$> FRCA.findAllActiveAssociationByRCId rc.id
      maybe (pure Nothing) PersonQuery.findById mbPersonId'
  merchantOpCityId <-
    ((mbAssocPerson <&> (.merchantOperatingCityId)) <|> rc.merchantOperatingCityId)
      & fromMaybeM (InvalidRequest $ "RC has no associated driver/fleet or operating city to derive city from: " <> registrationNo)
  merchantOperatingCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  -- Dashboard: the RC's city must match the caller's path city.
  whenJust mbPassedCityId $ \passedCityId ->
    when (passedCityId /= merchantOpCityId) $
      throwError (InvalidRequest $ "RC belongs to city: " <> show merchantOperatingCity.city)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  (vehicleDocItem, configs) <- SStatus.fetchVehicleDocStatusesForRC rc merchantOperatingCity transporterConfig ENGLISH registrationNo Nothing enableDocumentMetadata False
  -- Re-pull a stuck RC verification when it renders pending — keyed by this RC's image so a fleet
  -- driver's other RCs are untouched; the synced result shows on the next hit.
  let rcPending = any (\d -> d.documentType == DTO.VehicleRegistrationCertificate && SyncV.isPullableStatus d.verificationStatus) vehicleDocItem.documents
      pullEnabled = transporterConfig.enablePullPendingDocVerification == Just True
  when (pullEnabled && rcPending) $
    whenJust ((,) <$> mbAssocPerson <*> vehicleDocItem.imageId) $ \(assocPerson, rcImageIdTxt) ->
      fork "pullRcStatus" $ SyncV.pullRcStatus assocPerson rcImageIdTxt
  let allValid = SStatus.checkAllVehicleDocsValidForFetchedDocs configs vehicleDocItem
  -- Persist verified only under enableBotFlow (matches existing config behaviour).
  when (transporterConfig.enableBotFlow == Just True) $ do
    void $ SStatus.runRefreshOnboardingFlagsVehicle (Just transporterConfig) rc.id
  pure (registrationNo, allValid, rc.approved, vehicleDocItem.documents)

postDriverDigilockerInitiate ::
  ( Maybe (Id Domain.Types.Person.Person),
    Id Domain.Types.Merchant.Merchant,
    Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  APITypes.DigiLockerInitiateReq ->
  Environment.Flow APITypes.DigiLockerInitiateResp
postDriverDigilockerInitiate (mbDriverId, merchantId, merchantOpCityId) req = do
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person found")
  logInfo $ "DigiLocker initiate - Starting authorization flow for DriverId: " <> driverId.getId <> ", VehicleCategory: " <> show req.vehicleCategory

  verifyDigiLockerEnabled merchantOpCityId

  allowedVehicleCategories <- DigilockerLockerShared.getAllowedVehicleCategories merchantOpCityId
  unless (req.vehicleCategory `elem` allowedVehicleCategories) $ do
    let categoriesStr = T.intercalate ", " (map (T.toLower . show) allowedVehicleCategories)
    throwError $ DigiLockerInvalidVehicleCategory $ "Vehicle category must be one of: " <> categoriesStr <> ". Received: " <> show req.vehicleCategory

  latestSession <- QDV.findLatestByDriverId (Just 1) (Just 0) driverId

  case latestSession of
    [] -> do
      logInfo $ "DigiLocker initiate - No existing session found for DriverId: " <> driverId.getId
      createNewDigiLockerSession driverId merchantId merchantOpCityId req.vehicleCategory
    (session : _) -> do
      logInfo $ "DigiLocker initiate - Found existing session for DriverId: " <> driverId.getId <> ", StateId: " <> session.stateId <> ", SessionStatus: " <> show session.sessionStatus
      handleExistingSession driverId merchantId merchantOpCityId session req.vehicleCategory

handleExistingSession ::
  Id Domain.Types.Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  DDV.DigilockerVerification ->
  DVC.VehicleCategory ->
  Flow APITypes.DigiLockerInitiateResp
handleExistingSession driverId merchantId merchantOpCityId session vehicleCategory = do
  now <- getCurrentTime

  case session.sessionStatus of
    DDV.PENDING -> handlePendingSession driverId merchantId merchantOpCityId session now
    DDV.SUCCESS -> handleSuccessSession driverId merchantId merchantOpCityId session now vehicleCategory
    DDV.FAILED -> do
      logInfo $ "DigiLocker initiate - Previous session FAILED, creating new session for DriverId: " <> driverId.getId <> ", StateId: " <> session.stateId
      createNewDigiLockerSession driverId merchantId merchantOpCityId vehicleCategory
    DDV.CONSENT_DENIED -> do
      logInfo $ "DigiLocker initiate - Previous session CONSENT_DENIED, creating new session for DriverId: " <> driverId.getId <> ", StateId: " <> session.stateId
      createNewDigiLockerSession driverId merchantId merchantOpCityId vehicleCategory

handlePendingSession ::
  Id Domain.Types.Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  DDV.DigilockerVerification ->
  UTCTime ->
  Flow APITypes.DigiLockerInitiateResp
handlePendingSession driverId _merchantId _merchantOpCityId session _now = do
  logInfo $ "DigiLocker initiate - DriverId: " <> driverId.getId <> ", StateId: " <> session.stateId <> ", Session PENDING, returning 409"
  throwError DigiLockerVerificationInProgress

handleSuccessSession ::
  Id Domain.Types.Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  DDV.DigilockerVerification ->
  UTCTime ->
  DVC.VehicleCategory ->
  Flow APITypes.DigiLockerInitiateResp
handleSuccessSession driverId merchantId merchantOpCityId session now vehicleCategory = do
  checkDocumentStatuses driverId merchantId merchantOpCityId session now vehicleCategory

checkDocumentStatuses ::
  Id Domain.Types.Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  DDV.DigilockerVerification ->
  UTCTime ->
  DVC.VehicleCategory ->
  Flow APITypes.DigiLockerInitiateResp
checkDocumentStatuses driverId merchantId merchantOpCityId session now vehicleCategory = do
  let docStatusMap = session.docStatus

  when (hasDocWithStatus docStatusMap (DocStatus.docStatusToText DocStatus.DOC_PENDING)) $ do
    logInfo $ "DigiLocker initiate - DriverId: " <> driverId.getId <> ", StateId: " <> session.stateId <> ", Found PENDING documents, returning 409"
    throwError DigiLockerDocumentsBeingVerified

  if hasDocWithStatus docStatusMap (DocStatus.docStatusToText DocStatus.DOC_FAILED)
    || hasDocWithStatus docStatusMap (DocStatus.docStatusToText DocStatus.DOC_CONSENT_DENIED)
    then do
      logInfo $ "DigiLocker initiate - DriverId: " <> driverId.getId <> ", StateId: " <> session.stateId <> ", Found FAILED or CONSENT_DENIED documents, creating new session"
      createNewDigiLockerSession driverId merchantId merchantOpCityId vehicleCategory
    else
      if hasDocWithStatus docStatusMap (DocStatus.docStatusToText DocStatus.DOC_PULL_REQUIRED)
        then handlePullRequiredDocs driverId merchantId merchantOpCityId session docStatusMap now vehicleCategory
        else checkActualDocumentTables driverId merchantId merchantOpCityId vehicleCategory

handlePullRequiredDocs ::
  Id Domain.Types.Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  DDV.DigilockerVerification ->
  DocStatus.DocStatusMap ->
  UTCTime ->
  DVC.VehicleCategory ->
  Flow APITypes.DigiLockerInitiateResp
handlePullRequiredDocs driverId merchantId merchantOpCityId session _docStatusMap now vehicleCategory = do
  let stateId = session.stateId
  case session.accessTokenExpiresAt of
    Nothing -> do
      logInfo $ "DigiLocker initiate - DriverId: " <> driverId.getId <> ", StateId: " <> stateId <> ", PULL_REQUIRED with no expiry, creating new session"
      createNewDigiLockerSession driverId merchantId merchantOpCityId vehicleCategory
    Just expiresAt ->
      if now < expiresAt
        then do
          logInfo $ "DigiLocker initiate - DriverId: " <> driverId.getId <> ", StateId: " <> stateId <> ", PULL_REQUIRED with valid token, returning 409"
          throwError DigiLockerPullRequired
        else do
          logInfo $ "DigiLocker initiate - DriverId: " <> driverId.getId <> ", StateId: " <> stateId <> ", PULL_REQUIRED with expired token, creating new session"
          createNewDigiLockerSession driverId merchantId merchantOpCityId vehicleCategory

checkActualDocumentTables ::
  Id Domain.Types.Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  DVC.VehicleCategory ->
  Flow APITypes.DigiLockerInitiateResp
checkActualDocumentTables driverId merchantId merchantOpCityId vehicleCategory = do
  mbDL <- SDocRead.findDriverLicense driverId
  let dlStatus = mbDL >>= (\dl -> Just dl.verificationStatus)

  mbPan <- SDocRead.findDriverPanCard driverId
  let panStatus = mbPan >>= (\pan -> Just pan.verificationStatus)

  mbAadhaar <- SDocRead.findDriverAadhaarCard driverId
  let aadhaarStatus = mbAadhaar >>= (\aadhaar -> Just aadhaar.verificationStatus)

  let allStatuses = [dlStatus, panStatus, aadhaarStatus]

  when (any (== Just Documents.PENDING) allStatuses) $ do
    logInfo $ "DigiLocker initiate - DriverId: " <> driverId.getId <> ", Found PENDING documents in tables, returning 409"
    throwError DigiLockerDocumentsBeingVerified

  let allDocumentsValid = all (== Just Documents.VALID) allStatuses
  if allDocumentsValid
    then do
      logInfo $ "DigiLocker initiate - DriverId: " <> driverId.getId <> ", All documents already verified"
      throwError DigiLockerAllDocumentsVerified
    else do
      logInfo $ "DigiLocker initiate - DriverId: " <> driverId.getId <> ", Creating new session for document verification"
      createNewDigiLockerSession driverId merchantId merchantOpCityId vehicleCategory

createNewDigiLockerSession ::
  Id Domain.Types.Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  DVC.VehicleCategory ->
  Flow APITypes.DigiLockerInitiateResp
createNewDigiLockerSession driverId merchantId merchantOpCityId vehicleCategory = do
  logInfo $ "DigiLocker initiate - Creating new session for DriverId: " <> driverId.getId <> ", VehicleCategory: " <> show vehicleCategory

  digiLockerConfig <- getDigiLockerConfig merchantOpCityId
  logInfo $ "DigiLocker initiate - Config retrieved for merchantOpCityId: " <> merchantOpCityId.getId

  randomBytes <- liftIO $ getRandomBytes 24
  now <- getCurrentTime
  let timestampMillis = T.pack $ show $ (floor (utcTimeToPOSIXSeconds now * 1000) :: Integer)
  let timestampBytes = TE.encodeUtf8 timestampMillis
  let combinedBytes = randomBytes <> timestampBytes
  let codeVerifier = base64UrlEncodeNoPadding combinedBytes
  let codeChallenge = generateCodeChallenge codeVerifier
  let codeMethod = "S256"

  stateId <- generateGUID

  sessionId <- generateGUID
  let newSession =
        DDV.DigilockerVerification
          { id = sessionId,
            driverId = driverId,
            stateId = stateId,
            codeVerifier = codeVerifier,
            codeChallenge = codeChallenge,
            codeMethod = codeMethod,
            authorizationCode = Nothing,
            accessToken = Nothing,
            accessTokenExpiresAt = Nothing,
            scope = Nothing,
            docStatus = DocStatus.emptyDocStatusMap,
            sessionStatus = DDV.PENDING,
            responseCode = Nothing,
            responseDescription = Nothing,
            vehicleCategory = vehicleCategory,
            merchantId = merchantId,
            merchantOperatingCityId = merchantOpCityId,
            createdAt = now,
            updatedAt = now
          }

  QDV.create newSession

  logInfo $ "DigiLocker initiate - DriverId: " <> driverId.getId <> ", Created session with ID: " <> sessionId.getId <> ", StateId: " <> stateId <> ", VehicleCategory: " <> show vehicleCategory

  let authUrl = constructDigiLockerAuthUrl digiLockerConfig stateId codeChallenge

  return $ APITypes.DigiLockerInitiateResp {authorizationUrl = authUrl}

hasDocWithStatus :: DocStatus.DocStatusMap -> Text -> Bool
hasDocWithStatus docStatusMap targetStatus =
  any (hasStatus targetStatus) (DocStatus.toList docStatusMap)
  where
    hasStatus :: Text -> (Domain.DocumentType, DocStatus.DocumentStatus) -> Bool
    hasStatus target (_, documentStatus) =
      DocStatus.docStatusEnumToText documentStatus.status == target

postDriverDigilockerPullDocuments ::
  ( Maybe (Id Domain.Types.Person.Person),
    Id Domain.Types.Merchant.Merchant,
    Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  APITypes.PullDocumentReq ->
  Environment.Flow APISuccess
postDriverDigilockerPullDocuments (mbDriverId, merchantId, merchantOpCityId) req = do
  logInfo $ "PullDocuments - Starting pull operation for DocType: " <> show req.docType
  PullDocument.pullDocuments (mbDriverId, merchantId, merchantOpCityId) req

postDriverVerifyBankAccount ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.DriverOnboardingV2.VerifyBankAccReq ->
    Environment.Flow Verification.VerifyAsyncResp
  )
postDriverVerifyBankAccount (mbPersonId, merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  bankAccountVerificationResponse <-
    BankAccountVerification.verifyBankAccount (personId, merchantId, merchantOpCityId) $
      BankAccountVerification.DriverBankAccountVerifyReq
        { bankAccountNo = req.bankAccountNo,
          bankIfscCode = req.bankIfscCode,
          nfVerification = False
        }
  return bankAccountVerificationResponse

getInfoBankAccount ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Environment.Flow VerificationTypes.BankAccountVerificationResponse
getInfoBankAccount (mbPersonId, merchantId, merchantOpCityId) requestId _driverId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  bankAccountVerificationResponse <-
    BankAccountVerification.getInfoBankAccount (personId, merchantId, merchantOpCityId) requestId
  when (bankAccountVerificationResponse.accountExists) $
    case (bankAccountVerificationResponse.bankAccountNumber, bankAccountVerificationResponse.ifscCode) of
      (Just accNo, Just ifsc) ->
        QDI.updatePayoutVpaAndStatus (Just (accNo <> "@" <> ifsc <> ".ifsc.npci")) (Just DI.MANUALLY_ADDED) personId
      _ -> pure ()
  return bankAccountVerificationResponse

postDriverDeleteBankAccount ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postDriverDeleteBankAccount (mbPersonId, merchantId, merchantOpCityId) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  _ <- BankAccountVerification.deleteBankAccount (personId, merchantId, merchantOpCityId)
  pure Kernel.Types.APISuccess.Success

mkIdfyVerificationEntityPanAadhaarLink :: (MonadFlow m) => Domain.Types.Person.Person -> Id Image.Image -> Text -> UTCTime -> EncryptedHashedField 'AsEncrypted Text -> m DIV.IdfyVerification
mkIdfyVerificationEntityPanAadhaarLink person imageId1 requestId now encryptedPan = do
  entityId <- generateGUID
  return $
    DIV.IdfyVerification
      { id = Id entityId,
        driverId = person.id,
        documentImageId1 = imageId1,
        documentImageId2 = Nothing,
        requestId,
        imageExtractionValidation = DIV.Skipped,
        documentNumber = encryptedPan,
        issueDateOnDoc = Nothing,
        driverDateOfBirth = Nothing,
        docType = docTypeToText DTO.PanAadhaarLinkage,
        status = "pending",
        idfyResponse = Nothing,
        retryCount = Just 0,
        nameOnCard = Nothing,
        vehicleCategory = Nothing,
        merchantId = Just person.merchantId,
        merchantOperatingCityId = Just person.merchantOperatingCityId,
        airConditioned = Nothing,
        oxygen = Nothing,
        ventilator = Nothing,
        createdAt = now,
        updatedAt = now
      }

postDriverRcTakeoverVerifyPhoto ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.DriverOnboardingV2.RCTakeoverPhotoReq ->
    Environment.Flow API.Types.UI.DriverOnboardingV2.RCTakeoverPhotoResp
  )
postDriverRcTakeoverVerifyPhoto (mbPersonId, merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  outcome <- RCTakeover.verifyTakeoverPhoto (personId, merchantId, merchantOpCityId) req.rcNo req.image
  pure $
    API.Types.UI.DriverOnboardingV2.RCTakeoverPhotoResp
      { result = if outcome.isValid then API.Types.UI.DriverOnboardingV2.VALID else API.Types.UI.DriverOnboardingV2.INVALID,
        takeoverScore = outcome.takeoverScore,
        inputs =
          outcome.inputs <&> \i ->
            API.Types.UI.DriverOnboardingV2.RCTakeoverPhotoScores
              { plateVisible = i.plateVisible,
                plateMatchesRc = i.plateMatchesRc,
                isRealPhoto = i.isRealPhoto,
                photoQuality = i.photoQuality
              },
        vehicleType = outcome.vehicleType,
        reason = outcome.reason
      }

postDriverDlTakeover ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DriverOnboardingV2.DLTakeoverReq -> Environment.Flow Kernel.Types.APISuccess.APISuccess)
postDriverDlTakeover (mbPersonId, merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  DLTakeover.takeoverDL (personId, merchantId, merchantOpCityId) req
