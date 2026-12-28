{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.FareCalculation where

import qualified Dashboard.Common
import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import Servant

data FareCalculationEstimate = FareCalculationEstimate
  { vehicleServiceTier :: Dashboard.Common.ServiceTierType,
    vehicleServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripCategory :: Dashboard.Common.TripCategory,
    minFare :: Kernel.Types.Common.HighPrecMoney,
    maxFare :: Kernel.Types.Common.HighPrecMoney,
    estimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    tollNames :: Kernel.Prelude.Maybe [Kernel.Prelude.Text]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FareCalculationReq = FareCalculationReq
  { pickupLatLong :: Kernel.External.Maps.Types.LatLong,
    dropLatLong :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    distance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    duration :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    tripCategory :: Kernel.Prelude.Maybe Dashboard.Common.TripCategory
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets FareCalculationReq where
  hideSecrets = Kernel.Prelude.identity

data FareCalculationRes = FareCalculationRes {fares :: [FareCalculationEstimate]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type PostFareCalculationCalculateFare = "calculateFare" :> ReqBody ('[JSON]) FareCalculationReq :> Post ('[JSON]) FareCalculationRes

data FareCalculationUserActionType
  = POST_FARE_CALCULATION_CALCULATE_FARE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToSchema)

instance ToJSON FareCalculationUserActionType where
  toJSON (POST_FARE_CALCULATION_CALCULATE_FARE) = Data.Aeson.String "POST_FARE_CALCULATION_CALCULATE_FARE"

instance FromJSON FareCalculationUserActionType where
  parseJSON (Data.Aeson.String "POST_FARE_CALCULATION_CALCULATE_FARE") = pure POST_FARE_CALCULATION_CALCULATE_FARE
  parseJSON _ = fail "POST_FARE_CALCULATION_CALCULATE_FARE expected"

$(Data.Singletons.TH.genSingletons [(''FareCalculationUserActionType)])
