module Storage.Queries.DocumentVerificationConfigExtra where

import Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.FleetOwnership as DFO
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleCategory as DTV
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, getCurrentTime)
import Sequelize as Se
import qualified Storage.Beam.DocumentVerificationConfig as BeamODC
import Storage.Queries.OrphanInstances.DocumentVerificationConfig ()
import Storage.Queries.Transformers.DocumentVerificationConfig

-- Extra code goes here --

-- | Driver onboarding settings only: rows of a permit type belong to that permit.
findAllByMerchantOpCityId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe Int -> Maybe Int -> Id MerchantOperatingCity -> m [DocumentVerificationConfig]
findAllByMerchantOpCityId limit offset merchantOperatingCityId =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is BeamODC.merchantOperatingCityId $ Se.Eq (getId merchantOperatingCityId),
          Se.Is BeamODC.permitType $ Se.Eq (Just NONE)
        ]
    ]
    (Se.Asc BeamODC.order)
    limit
    offset

defaultVehicleDocumentTypes :: [DocumentType]
defaultVehicleDocumentTypes = [VehicleRegistrationCertificate, VehiclePermit, VehicleFitnessCertificate, VehicleInsurance, VehiclePUC, VehicleInspectionForm, SubscriptionPlan, VehicleLeft, VehicleRight, VehicleFrontInterior, VehicleBackInterior, VehicleFront, VehicleBack, Odometer, VehicleNOC, InspectionHub]

isVehicleSideDocType :: Maybe DocumentCategory -> DocumentType -> Bool
isVehicleSideDocType category docType = case category of
  Just Vehicle -> True
  Just _ -> False
  Nothing -> docType `elem` defaultVehicleDocumentTypes

isVehicleSideDocConfig :: DocumentVerificationConfig -> Bool
isVehicleSideDocConfig config = isVehicleSideDocType config.documentCategory config.documentType

docOnboardingType :: DocumentVerificationConfig -> DFO.OnboardingType
docOnboardingType config
  | config.onboardingType == DFO.individualBaseOnboardingType && config.applicableTo == FLEET = DFO.FleetOnboarding DFO.AnyFleet
  | otherwise = config.onboardingType

findByDimensions ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id MerchantOperatingCity ->
  Maybe DocumentType ->
  Maybe DTV.VehicleCategory ->
  Maybe DFO.OnboardingType ->
  Maybe DP.Role ->
  m [DocumentVerificationConfig]
findByDimensions merchantOperatingCityId mbDocumentType mbVehicleCategory mbOnboardingType mbRole =
  findAllWithKV
    [ Se.And $
        [ Se.Is BeamODC.merchantOperatingCityId $ Se.Eq (getId merchantOperatingCityId),
          Se.Is BeamODC.permitType $ Se.Eq (Just NONE)
        ]
          <> [Se.Is BeamODC.documentType $ Se.Eq dt | Just dt <- [mbDocumentType]]
          <> [Se.Is BeamODC.vehicleCategory $ Se.Eq vc | Just vc <- [mbVehicleCategory]]
          <> [Se.Is BeamODC.onboardingType $ Se.Eq ot | Just ot <- [mbOnboardingType]]
          <> [Se.Is BeamODC.role $ Se.Eq r | Just r <- [mbRole]]
    ]

update :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DocumentVerificationConfig -> m ()
update config = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamODC.checkExtraction (config.checkExtraction),
      Se.Set BeamODC.checkExpiry (config.checkExpiry),
      Se.Set BeamODC.supportedVehicleClassesJSON $ getConfigJSON config.supportedVehicleClasses,
      Se.Set BeamODC.vehicleClassCheckType (config.vehicleClassCheckType),
      Se.Set BeamODC.rcNumberPrefixList (config.rcNumberPrefixList),
      Se.Set BeamODC.maxRetryCount (config.maxRetryCount),
      Se.Set BeamODC.updatedAt now
    ]
    [ Se.And
        [ Se.Is BeamODC.merchantOperatingCityId $ Se.Eq $ getId config.merchantOperatingCityId,
          Se.Is BeamODC.documentType $ Se.Eq config.documentType,
          Se.Is BeamODC.onboardingType $ Se.Eq config.onboardingType,
          Se.Is BeamODC.permitType $ Se.Eq config.permitType,
          Se.Is BeamODC.role $ Se.Eq config.role
        ]
    ]

updateSupportedVehicleClassesJSON :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id MerchantOperatingCity -> SupportedVehicleClasses -> DTV.VehicleCategory -> DP.Role -> m ()
updateSupportedVehicleClassesJSON merchantOperatingCityId supportedVehicleClasses vehicleCategory role = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamODC.supportedVehicleClassesJSON $ getConfigJSON supportedVehicleClasses,
      Se.Set BeamODC.updatedAt now
    ]
    [ Se.Is BeamODC.merchantOperatingCityId $ Se.Eq $ getId merchantOperatingCityId,
      Se.Is BeamODC.documentType $ Se.Eq VehicleRegistrationCertificate,
      Se.Is BeamODC.vehicleCategory $ Se.Eq vehicleCategory,
      Se.Is BeamODC.permitType $ Se.Eq (Just NONE),
      Se.Is BeamODC.role $ Se.Eq role
    ]
