{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.ConfigPilot.Config.RideRelatedNotificationConfig (RideRelatedNotificationConfigDimensions (..), forTripCategory) where

import qualified Domain.Types.RideRelatedNotificationConfig
import qualified Domain.Types.RideRelatedNotificationConfig as DT
import Domain.Types.Trip (TripCategory)
import Kernel.Prelude
import Kernel.Types.Id
import qualified Lib.ConfigPilot.Interface.Getter as LCP
import Lib.ConfigPilot.Interface.Types
import qualified Lib.Yudhishthira.Types as LYT
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType (..))
import Storage.Beam.Yudhishthira ()
import qualified Storage.Queries.RideRelatedNotificationConfig as QRideRelatedNotificationConfig

data RideRelatedNotificationConfigDimensions = RideRelatedNotificationConfigDimensions
  { merchantOperatingCityId :: Text,
    timeDiffEvent :: Maybe Domain.Types.RideRelatedNotificationConfig.TimeDiffEvent,
    tripCategory :: Maybe TripCategory
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

instance ConfigTypeInfo 'RideRelatedNotificationConfigRider where
  type DimensionsFor 'RideRelatedNotificationConfigRider = RideRelatedNotificationConfigDimensions
  configTypeValue = RideRelatedNotificationConfigRider
  sConfigType = SRideRelatedNotificationConfigRider

instance ConfigDimensions RideRelatedNotificationConfigDimensions where
  type ConfigTypeOf RideRelatedNotificationConfigDimensions = 'RideRelatedNotificationConfigRider
  type ConfigValueTypeOf RideRelatedNotificationConfigDimensions = [DT.RideRelatedNotificationConfig]
  getConfigType _ = RideRelatedNotificationConfigRider
  configDBFetch a = Just (QRideRelatedNotificationConfig.findAllByMerchantOperatingCityId (Id a.merchantOperatingCityId))
  getConfigList a =
    LCP.resolveConfigList
      a
      (LYT.RIDER_CONFIG RideRelatedNotificationConfigRider)
      (Id a.merchantOperatingCityId)
      (QRideRelatedNotificationConfig.findAllByMerchantOperatingCityId (Id a.merchantOperatingCityId))
      [ LCP.DimMatcher (.timeDiffEvent) (Just . (.timeDiffEvent)) (==),
        LCP.DimMatcher (.tripCategory) (.tripCategory) (==)
      ]
      ( Just
          [ LCP.DimMatcher (.timeDiffEvent) (Just . (.timeDiffEvent)) (==),
            LCP.DimMatcher (const (Just Nothing)) (Just . (.tripCategory)) (==)
          ]
      )
  configFallback a =
    Just $
      forTripCategory a.tripCategory <$> case a.timeDiffEvent of
        Just e -> QRideRelatedNotificationConfig.findAllByMerchantOperatingCityIdAndTimeDiffEvent (Id a.merchantOperatingCityId) e
        Nothing -> QRideRelatedNotificationConfig.findAllByMerchantOperatingCityId (Id a.merchantOperatingCityId)

forTripCategory :: HasField "tripCategory" a (Maybe TripCategory) => Maybe TripCategory -> [a] -> [a]
forTripCategory Nothing rows = rows
forTripCategory tripCategory rows =
  case filter ((== tripCategory) . (.tripCategory)) rows of
    [] -> filter (isNothing . (.tripCategory)) rows
    own -> own
