{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.SharedCab where

import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import Servant
import Tools.Auth

data SharedCabSuggestedRoute = SharedCabSuggestedRoute {routeCode :: Kernel.Prelude.Text, tripCount :: Kernel.Prelude.Int}
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SharedCabSuggestedRoutesResp = SharedCabSuggestedRoutesResp {routes :: [SharedCabSuggestedRoute]}
  deriving stock (Generic, Show, Eq)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
