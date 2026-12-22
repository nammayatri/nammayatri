{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.ConfigPilot.Config.FleetOwnerDocumentVerificationConfig
  ( FleetOwnerDocumentVerificationConfigDimensions (..),
    fleetConfigsLiveInDvc,
  )
where

import Data.List (nub, nubBy, sortOn)
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.FleetOwnerDocumentVerificationConfig as DT
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, Log, MonadFlow, logError)
import qualified Lib.ConfigPilot.Interface.Getter as LCP
import Lib.ConfigPilot.Interface.Types
import qualified Lib.Yudhishthira.Types as LYT
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType (..))
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.DocumentVerificationConfig as SQDVC
import qualified Storage.CachedQueries.FleetOwnerDocumentVerificationConfig as SQ
import qualified Storage.Queries.DocumentVerificationConfig as QDVC
import qualified Storage.Queries.FleetOwnerDocumentVerificationConfig as QFODVC

data FleetOwnerDocumentVerificationConfigDimensions = FleetOwnerDocumentVerificationConfigDimensions
  { merchantOperatingCityId :: Text,
    documentType :: Maybe DVC.DocumentType,
    role :: Maybe [DP.Role]
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

instance ConfigTypeInfo 'FleetOwnerDocumentVerificationConfig where
  type DimensionsFor 'FleetOwnerDocumentVerificationConfig = FleetOwnerDocumentVerificationConfigDimensions
  configTypeValue = FleetOwnerDocumentVerificationConfig
  sConfigType = SFleetOwnerDocumentVerificationConfig

instance ConfigDimensions FleetOwnerDocumentVerificationConfigDimensions where
  type ConfigTypeOf FleetOwnerDocumentVerificationConfigDimensions = 'FleetOwnerDocumentVerificationConfig
  type ConfigValueTypeOf FleetOwnerDocumentVerificationConfigDimensions = [DT.FleetOwnerDocumentVerificationConfig]
  getConfigType _ = FleetOwnerDocumentVerificationConfig
  configDBFetch a =
    Just $ do
      let cityId = Id a.merchantOperatingCityId
      dvcRows <- QDVC.findAllByMerchantOpCityId Nothing Nothing cityId
      fodvcRows <- QFODVC.findAllByMerchantOpCityId Nothing Nothing cityId
      resolveFleetConfigs dvcRows fodvcRows
  getConfigList a =
    LCP.resolveConfigList
      a
      (LYT.DRIVER_CONFIG FleetOwnerDocumentVerificationConfig)
      (Id a.merchantOperatingCityId)
      fetch
      [ LCP.DimMatcher (.documentType) (Just . (.documentType)) (==),
        LCP.DimMatcher (.role) (Just . (.role)) rolesOverlap
      ]
      Nothing
    where
      fetch = do
        let cityId = Id a.merchantOperatingCityId
        dvcRows <- SQDVC.findAllByMerchantOpCityId cityId (Just [])
        fodvcRows <- SQ.findAllByMerchantOpCityId cityId (Just [])
        resolveFleetConfigs dvcRows fodvcRows
  configFallback a =
    Just $ do
      let cityId = Id a.merchantOperatingCityId
      dvcRows <- QDVC.findByDimensions cityId Nothing Nothing Nothing Nothing
      fodvcRows <- SQ.findByDimensions cityId Nothing
      filter matchesDims <$> resolveFleetConfigs dvcRows fodvcRows
    where
      matchesDims cfg =
        maybe True (== cfg.documentType) a.documentType
          && maybe True (`rolesOverlap` cfg.role) a.role

resolveFleetConfigs :: (Monad m, Log m) => [DVC.DocumentVerificationConfig] -> [DT.FleetOwnerDocumentVerificationConfig] -> m [DT.FleetOwnerDocumentVerificationConfig]
resolveFleetConfigs dvcRows fodvcRows = do
  dvcFleetRows <- catMaybes <$> mapM toFleetConfig (nubBy sameFleetKey . sortOn (\c -> (c.order, show c.vehicleCategory :: Text)) $ filter isFleetRow dvcRows)
  pure $
    if
        | not (null dvcFleetRows) -> dvcFleetRows
        | not (null fodvcRows) -> fodvcRows
        | otherwise -> projectDriverConfigs dvcRows
  where
    sameFleetKey x y = x.documentType == y.documentType && x.role == y.role && x.onboardingType == y.onboardingType
    toFleetConfig cfg = case dvcRowToFleetConfig cfg of
      Nothing -> do
        logError $ "Skipping DVC fleet row with non-fleet onboardingType: " <> show (cfg.merchantOperatingCityId, cfg.documentType, cfg.role, cfg.onboardingType, cfg.vehicleCategory)
        pure Nothing
      fleetConfig -> pure fleetConfig

isFleetRow :: DVC.DocumentVerificationConfig -> Bool
isFleetRow config = DFO.isFleetRole config.role

dvcRowToFleetConfig :: DVC.DocumentVerificationConfig -> Maybe DT.FleetOwnerDocumentVerificationConfig
dvcRowToFleetConfig DVC.DocumentVerificationConfig {..} = case onboardingType of
  DFO.FleetOnboarding fleetOnboardingType -> Just DT.FleetOwnerDocumentVerificationConfig {role = [role], fleetType = fleetOnboardingType, ..}
  _ -> Nothing

fleetConfigsLiveInDvc :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m Bool
fleetConfigsLiveInDvc cityId = any isFleetRow <$> QDVC.findAllByMerchantOpCityId Nothing Nothing cityId

rolesOverlap :: [DP.Role] -> [DP.Role] -> Bool
rolesOverlap asked have = any (`elem` have) asked

projectDriverConfigs :: [DVC.DocumentVerificationConfig] -> [DT.FleetOwnerDocumentVerificationConfig]
projectDriverConfigs = map mkFleetConfig . collapse . filter (\c -> c.role == DP.DRIVER && c.documentCategory == Just DVC.Fleet && c.onboardingType `elem` [DFO.individualBaseOnboardingType, DFO.FleetOnboarding DFO.AnyFleet])
  where
    -- DVC is keyed by vehicleCategory and FVC is not, so several rows can share a documentType.
    -- Keep one per documentType, lowest `order` first -- getOneConfig throws if two survive.
    collapse = nubBy (\x y -> x.documentType == y.documentType) . sortOn (\c -> (c.order, show c.vehicleCategory :: Text))
    mkFleetConfig DVC.DocumentVerificationConfig {..} =
      -- Projected rows carry no fleet type: they apply to any fleet type that has no rows of its own
      -- (see VehicleDocs.fleetConfigsForFleetType).
      DT.FleetOwnerDocumentVerificationConfig {role = nub (fromMaybe [] rolesAllowedToUploadDocument), fleetType = DFO.AnyFleet, ..}
