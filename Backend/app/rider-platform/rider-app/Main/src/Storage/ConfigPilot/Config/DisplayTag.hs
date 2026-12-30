{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.ConfigPilot.Config.DisplayTag (DisplayTagDimensions (..)) where

import qualified Domain.Types.DisplayTag as DT
import Kernel.Prelude
import Kernel.Types.Id
import qualified Lib.ConfigPilot.Interface.Getter as LCP
import Lib.ConfigPilot.Interface.Types
import qualified Lib.Yudhishthira.Types as LYT
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType (..))
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.DisplayTag as SQ
import qualified Storage.Queries.DisplayTag as QDisplayTag

data DisplayTagDimensions = DisplayTagDimensions
  { merchantOperatingCityId :: Text,
    entityType :: Maybe DT.DisplayTagEntityType,
    configId :: Maybe Text
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

instance ConfigTypeInfo 'DisplayTag where
  type DimensionsFor 'DisplayTag = DisplayTagDimensions
  configTypeValue = DisplayTag
  sConfigType = SDisplayTag

instance ConfigDimensions DisplayTagDimensions where
  type ConfigTypeOf DisplayTagDimensions = 'DisplayTag
  type ConfigValueTypeOf DisplayTagDimensions = [DT.DisplayTag]
  getConfigType _ = DisplayTag
  configDBFetch a =
    Just $ case (a.configId, a.entityType) of
      (Just cId, _) -> maybeToList <$> QDisplayTag.findByPrimaryKey (Id cId)
      (Nothing, Just entityType) -> QDisplayTag.findAllByMerchantOperatingCityIdAndEntityType (Id a.merchantOperatingCityId) entityType
      (Nothing, Nothing) -> QDisplayTag.findAllByMerchantOperatingCityId (Id a.merchantOperatingCityId)
  configFallback a =
    Just $
      filter (\c -> maybe True (== c.id.getId) a.configId)
        <$> maybe (QDisplayTag.findAllByMerchantOperatingCityId (Id a.merchantOperatingCityId)) (QDisplayTag.findAllByMerchantOperatingCityIdAndEntityType (Id a.merchantOperatingCityId)) a.entityType
  getConfigList a =
    LCP.resolveConfigList
      a
      (LYT.RIDER_CONFIG DisplayTag)
      (Id a.merchantOperatingCityId)
      (maybe (QDisplayTag.findAllByMerchantOperatingCityId (Id a.merchantOperatingCityId)) (SQ.findAllByMerchantOperatingCityIdAndEntityType (Id a.merchantOperatingCityId)) a.entityType)
      [ LCP.DimMatcher (.configId) (\c -> Just c.id.getId) (==),
        LCP.DimMatcher (.entityType) (\c -> Just c.entityType) (==)
      ]
      Nothing
