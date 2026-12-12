{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.ConfigPilot.Config.RideEditChargeConfig
  ( RideEditChargeConfigDimensions (..),
    findAllCurrent,
    forTier,
  )
where

import Domain.Types.Common (ServiceTierType)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RideEditChargeConfig as DT
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Lib.ConfigPilot.Interface.Getter as LCP
import Lib.ConfigPilot.Interface.Types
import qualified Lib.Yudhishthira.Types as LYT
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType (..))
import Storage.Beam.Yudhishthira ()
import qualified Storage.Queries.RideEditChargeConfig as Q

-- | The ride edit charge rows of a city. With a vehicle tier: the tier's row, or else the city's row without a
-- tier. Without one (the dashboard): every row.
data RideEditChargeConfigDimensions = RideEditChargeConfigDimensions
  { merchantOperatingCityId :: Text,
    vehicleServiceTier :: Maybe ServiceTierType
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

instance ConfigTypeInfo 'RideEditChargeConfig where
  type DimensionsFor 'RideEditChargeConfig = RideEditChargeConfigDimensions
  configTypeValue = RideEditChargeConfig
  sConfigType = SRideEditChargeConfig

instance ConfigDimensions RideEditChargeConfigDimensions where
  type ConfigTypeOf RideEditChargeConfigDimensions = 'RideEditChargeConfig
  type ConfigValueTypeOf RideEditChargeConfigDimensions = [DT.RideEditChargeConfig]
  getConfigType _ = RideEditChargeConfig
  configDBFetch a = Just (findAllCurrent (Id a.merchantOperatingCityId))
  getConfigList a =
    LCP.resolveConfigList
      LCP.WholeCity
      a
      (LYT.DRIVER_CONFIG RideEditChargeConfig)
      (Id a.merchantOperatingCityId)
      (findAllCurrent (Id a.merchantOperatingCityId))
      [LCP.DimMatcher (.vehicleServiceTier) (.vehicleServiceTier) (==)]
      -- No row for the tier: the city's row without a tier.
      (Just [LCP.DimMatcher (void . (.vehicleServiceTier)) (\config -> maybe (Just ()) (const Nothing) config.vehicleServiceTier) (==)])

  -- The charge is worked out on every mid-ride edit: if Config Pilot fails, serve the stored rows.
  configFallback a = Just $ forTier a.vehicleServiceTier <$> findAllCurrent (Id a.merchantOperatingCityId)

-- | A city's stored rows as they are now. Config Pilot writes a concluded version's changes into the rows
-- through KV, and they reach the DB only once drained, but listing a city's rows reads the DB:
-- merchantOperatingCityId can't be a KV key. A row listed before its change is drained would bring the change
-- back undone, since the version that carried it is no longer applied. So the DB only says which rows exist,
-- and each is read by id, a KV key.
findAllCurrent :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m [DT.RideEditChargeConfig]
findAllCurrent mocId = do
  rows <- Q.findAllByMerchantOperatingCityId mocId
  forM rows $ \row -> fromMaybe row <$> Q.findByPrimaryKey row.id

-- | The rows that apply to a vehicle tier: the tier's rows, or else those without a tier. No tier: every row.
forTier :: Maybe ServiceTierType -> [DT.RideEditChargeConfig] -> [DT.RideEditChargeConfig]
forTier Nothing rows = rows
forTier (Just tier) rows = case filter ((== Just tier) . (.vehicleServiceTier)) rows of
  [] -> filter (isNothing . (.vehicleServiceTier)) rows
  tierRows -> tierRows
