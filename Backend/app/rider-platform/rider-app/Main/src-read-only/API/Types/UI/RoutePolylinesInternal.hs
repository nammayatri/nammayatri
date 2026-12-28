{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.RoutePolylinesInternal where

import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data RoutePolyline = RoutePolyline {polyline :: Kernel.Prelude.Text, routeCode :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
