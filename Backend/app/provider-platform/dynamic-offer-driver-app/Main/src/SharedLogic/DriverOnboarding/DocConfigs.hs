module SharedLogic.DriverOnboarding.DocConfigs
  ( DocConfigContext (..),
    DocsRequired (..),
    findDocConfigs,
    findDocConfigsOfType,
    findDocConfigsOfRole,
  )
where

import qualified Data.List as DL
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleCategory as DVC
import Kernel.Prelude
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
  mbFleetRole <- (>>= fleetRoleOf) <$> QPerson.findById context.requestorId
  callerOnboardingType <-
    if isJust mbFleetRole
      then QFDA.fleetOnboardingType context.requestorId
      else QFDA.findDriverOnboardingType context.requestorId
  driverConfigs <- findDocConfigsOfType context.merchantOperatingCityId context.docsRequired callerOnboardingType
  roleConfigs <- maybe (pure []) (\role -> findDocConfigsOfRole context.merchantOperatingCityId role context.docsRequired callerOnboardingType) mbFleetRole
  let roleDocumentTypes = map (.documentType) roleConfigs
      requestedType config = all (== config.documentType) context.documentType
      requestedCategory config = all (== config.vehicleCategory) context.vehicleCategory
  pure $
    filter requestedType roleConfigs
      <> filter (\config -> requestedType config && requestedCategory config && config.documentType `notElem` roleDocumentTypes) driverConfigs
  where
    fleetRoleOf person = if person.role `elem` [DP.FLEET_OWNER, DP.FLEET_BUSINESS] then Just person.role else Nothing

findDocConfigsOfType :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> DocsRequired -> DFO.OnboardingType -> m [DVC.DocumentVerificationConfig]
findDocConfigsOfType merchantOperatingCityId = findDocConfigsOfRole merchantOperatingCityId DP.DRIVER

findDocConfigsOfRole :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> DP.Role -> DocsRequired -> DFO.OnboardingType -> m [DVC.DocumentVerificationConfig]
findDocConfigsOfRole merchantOperatingCityId role docsRequired onboardingType = do
  cityConfigs <- getConfig (DocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, documentType = Nothing, vehicleCategory = Nothing, onboardingType = Nothing, role = Just role}) Nothing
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
