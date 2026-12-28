{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.ConfigPilot.Config.FinanceAccountConfig
  ( FinanceAccountConfigDimensions (..),
    findAllForCity,
    updateAndClearCache,
    clearFinanceAccountConfigCache,
  )
where

import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import qualified Lib.ConfigPilot.Interface.Getter as LCP
import Lib.ConfigPilot.Interface.Types
import Lib.Finance.AccountConfig (clearAccountConfigCache)
import qualified Lib.Finance.Domain.Types.Account as DAccount
import qualified Lib.Finance.Domain.Types.FinanceAccountConfig as DT
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.FinanceAccountConfig as Q
import qualified Lib.Yudhishthira.Types as LYT
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType (..))
import Storage.Beam.Finance ()
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC

-- | The account-class rows (wallet rules) that apply to a city: its own rows and the merchant-wide ones
-- (merchantOperatingCityId '*'). With a counterparty type (the dashboard filter): only the rows of that
-- counterparty. The runtime reads these rows through 'Lib.Finance.AccountConfig' (its own cache), not through
-- Config Pilot, so a concluded change must clear that cache ('clearFinanceAccountConfigCache').
data FinanceAccountConfigDimensions = FinanceAccountConfigDimensions
  { merchantOperatingCityId :: Text,
    counterpartyType :: Maybe DAccount.CounterpartyType
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

instance ConfigTypeInfo 'FinanceAccountConfig where
  type DimensionsFor 'FinanceAccountConfig = FinanceAccountConfigDimensions
  configTypeValue = FinanceAccountConfig
  sConfigType = SFinanceAccountConfig

instance ConfigDimensions FinanceAccountConfigDimensions where
  type ConfigTypeOf FinanceAccountConfigDimensions = 'FinanceAccountConfig
  type ConfigValueTypeOf FinanceAccountConfigDimensions = [DT.FinanceAccountConfig]
  getConfigType _ = FinanceAccountConfig
  configDBFetch a = Just (findAllForCity (Id a.merchantOperatingCityId))
  getConfigList a =
    LCP.resolveConfigList
      a
      (LYT.DRIVER_CONFIG FinanceAccountConfig)
      (Id a.merchantOperatingCityId)
      (findAllForCity (Id a.merchantOperatingCityId))
      [LCP.DimMatcher (.counterpartyType) (.counterpartyType) (==)]
      Nothing
  configFallback a = Just $ filterByCounterparty a.counterpartyType <$> findAllForCity (Id a.merchantOperatingCityId)

-- | The rows of a city and the merchant-wide rows of its merchant, as stored now. Finance tables are plain
-- DB tables (no KV), so one read of the merchant's rows is current.
findAllForCity :: (BeamFlow m r) => Id DMOC.MerchantOperatingCity -> m [DT.FinanceAccountConfig]
findAllForCity mocId = do
  mbCity <- CQMOC.findById mocId
  case mbCity of
    Nothing -> pure []
    Just city -> filter (\row -> row.merchantOperatingCityId `elem` [mocId.getId, "*"]) <$> Q.findAllByMerchantId city.merchantId.getId

filterByCounterparty :: Maybe DAccount.CounterpartyType -> [DT.FinanceAccountConfig] -> [DT.FinanceAccountConfig]
filterByCounterparty Nothing rows = rows
filterByCounterparty mbCounterparty rows = filter ((== mbCounterparty) . (.counterpartyType)) rows

-- | Save a changed row and clear the runtime's cache of its merchant's rows, so the change is read at once.
updateAndClearCache :: (BeamFlow m r) => DT.FinanceAccountConfig -> m ()
updateAndClearCache row = do
  Q.updateByPrimaryKey row
  clearFinanceAccountConfigCache row.merchantId

-- | The runtime's own cache of a merchant's rows (read by 'Lib.Finance.AccountConfig.getAccountConfig').
clearFinanceAccountConfigCache :: (Redis.HedisFlow m r) => Text -> m ()
clearFinanceAccountConfigCache = clearAccountConfigCache
