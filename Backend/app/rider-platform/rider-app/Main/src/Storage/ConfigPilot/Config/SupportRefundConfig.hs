{-# OPTIONS_GHC -Wno-orphans #-}

-- | Config Pilot binding of a city's support refund rules (see SharedLogic.SupportRefund.Policy).
module Storage.ConfigPilot.Config.SupportRefundConfig
  ( SupportRefundConfigDimensions (..),
    findAllCurrent,
  )
where

import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.SupportRefundConfig as DT
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Lib.ConfigPilot.Interface.Getter as LCP
import Lib.ConfigPilot.Interface.Types
import qualified Lib.Yudhishthira.Types as LYT
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType (..))
import Storage.Beam.Yudhishthira ()
import qualified Storage.Queries.SupportRefundConfig as Q

newtype SupportRefundConfigDimensions = SupportRefundConfigDimensions
  { merchantOperatingCityId :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance ConfigTypeInfo 'SupportRefundConfig where
  type DimensionsFor 'SupportRefundConfig = SupportRefundConfigDimensions
  configTypeValue = SupportRefundConfig
  sConfigType = SSupportRefundConfig

instance ConfigDimensions SupportRefundConfigDimensions where
  type ConfigTypeOf SupportRefundConfigDimensions = 'SupportRefundConfig
  type ConfigValueTypeOf SupportRefundConfigDimensions = [DT.SupportRefundConfig]
  getConfigType _ = SupportRefundConfig
  configDBFetch a = Just (findAllCurrent (Id a.merchantOperatingCityId))
  getConfigList a =
    LCP.resolveConfigList
      a
      (LYT.RIDER_CONFIG SupportRefundConfig)
      (Id a.merchantOperatingCityId)
      (findAllCurrent (Id a.merchantOperatingCityId))
      ([] :: [LCP.DimMatcher SupportRefundConfigDimensions DT.SupportRefundConfig])
      Nothing

-- | A city's rows as they stand now. The listing reads the DB (merchantOperatingCityId is not a KV
--   key) and a concluded Config Pilot change lands through KV, so each row is re-read by its primary
--   key: a DB-only listing would bring back the change it replaced.
findAllCurrent :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m [DT.SupportRefundConfig]
findAllCurrent mocId = do
  rows <- Q.findAllByMerchantOperatingCityId mocId
  forM rows $ \row -> fromMaybe row <$> Q.findByPrimaryKey row.id
