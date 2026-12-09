{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.PublicTransport where

import Data.OpenApi (ToSchema)
import qualified Data.Text
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data BlockedVehiclesResp = BlockedVehiclesResp {blockedVehicleNumbers :: [Data.Text.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PublicTransportDataResp = PublicTransportDataResp {publicTransportVersion :: Kernel.Prelude.Maybe Data.Text.Text, routes :: [PublicTransportRoute], stops :: [PublicTransportStop]}
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PublicTransportRoute = PublicTransportRoute
  { code :: Data.Text.Text,
    direction :: Data.Text.Text,
    fromStop :: Data.Text.Text,
    name :: Data.Text.Text,
    shapePolyline :: Kernel.Prelude.Maybe Data.Text.Text,
    stops :: [PublicTransportRouteStop],
    toStop :: Data.Text.Text
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PublicTransportRouteStop = PublicTransportRouteStop {code :: Data.Text.Text, lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double, name :: Data.Text.Text}
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PublicTransportStop = PublicTransportStop {address :: Kernel.Prelude.Maybe Data.Text.Text, code :: Data.Text.Text, lat :: Kernel.Prelude.Double, lon :: Kernel.Prelude.Double, name :: Data.Text.Text}
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
