module SharedLogic.DriverOnboarding.DocConfigs
  ( DocConfigContext (..),
    DocsRequired (..),
    findDocConfigs,
    findDocConfigsOfType,
    rejectTakeoverPhotoConfig,
  )
where

import qualified Data.List as DL
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleCategory as DVC
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InvalidRequest))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.DocumentVerificationConfig (DocumentVerificationConfigDimensions (..))
import qualified Storage.Queries.DocumentVerificationConfigExtra as QDVCExtra
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Person as QPerson

data DocConfigContext = DocConfigContext
  { merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    requestorId :: Id DP.Person,
    docsRequired :: DocsRequired,
    documentType :: Maybe DVC.DocumentType,
    vehicleCategory :: Maybe DVC.VehicleCategory
  }

data DocsRequired = Driver | Vehicle | All

findDocConfigs :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DocConfigContext -> m [DVC.DocumentVerificationConfig]
findDocConfigs context = do
  isFleetOwner <- maybe False ((`elem` [DP.FLEET_OWNER, DP.FLEET_BUSINESS]) . (.role)) <$> QPerson.findById context.requestorId
  callerOnboardingType <-
    if isFleetOwner
      then QFDA.fleetOnboardingType context.requestorId
      else QFDA.findDriverOnboardingType context.requestorId
  filter (\config -> all (== config.documentType) context.documentType && all (== config.vehicleCategory) context.vehicleCategory)
    <$> findDocConfigsOfType context.merchantOperatingCityId context.docsRequired callerOnboardingType

findDocConfigsOfType :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> DocsRequired -> DFO.OnboardingType -> m [DVC.DocumentVerificationConfig]
findDocConfigsOfType merchantOperatingCityId docsRequired onboardingType = do
  cityConfigs <- getConfig (DocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, documentType = Nothing, vehicleCategory = Nothing, onboardingType = Nothing, role = Just DP.DRIVER}) Nothing
  pure $ filter inScope (resolveDocConfigs onboardingType cityConfigs)
  where
    inScope config = case docsRequired of
      Driver -> not (QDVCExtra.isVehicleSideDocConfig config)
      Vehicle -> QDVCExtra.isVehicleSideDocConfig config
      All -> True

resolveDocConfigs :: DFO.OnboardingType -> [DVC.DocumentVerificationConfig] -> [DVC.DocumentVerificationConfig]
resolveDocConfigs callerOnboardingType cityConfigs = DL.sortOn (.order) (concatMap configsForCategory (DL.nub (map (.vehicleCategory) cityConfigs)))
  where
    isBackfilled = any ((== DFO.FleetOnboarding DFO.AnyFleet) . (.onboardingType)) cityConfigs
    preferenceOrder
      | DFO.isFleetOnboardingType callerOnboardingType = DL.nub [callerOnboardingType, DFO.FleetOnboarding DFO.AnyFleet] <> [DFO.individualBaseOnboardingType | not isBackfilled]
      | otherwise = DL.nub [callerOnboardingType, DFO.individualBaseOnboardingType]
    configsForCategory category =
      fromMaybe [] $ find (not . null) [filter (\config -> config.vehicleCategory == category && config.onboardingType == preferred) cityConfigs | preferred <- preferenceOrder]

-- | An RC takeover photo is taken during the takeover check, never uploaded in onboarding, so a config row for
--   it could never be satisfied: a mandatory one would block onboarding.
rejectTakeoverPhotoConfig :: (MonadThrow m, Log m) => DVC.DocumentType -> m ()
rejectTakeoverPhotoConfig documentType =
  when (documentType == DVC.RCTakeoverPhoto) $
    throwError $ InvalidRequest "RCTakeoverPhoto is not an onboarding document and can't have a config"
