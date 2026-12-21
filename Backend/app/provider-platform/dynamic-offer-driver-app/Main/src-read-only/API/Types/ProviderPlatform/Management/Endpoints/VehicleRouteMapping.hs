{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.VehicleRouteMapping where

import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import Servant

data VehicleRouteMappingAssignReq = VehicleRouteMappingAssignReq {routeCode :: Kernel.Prelude.Text, driverMobileNumber :: Kernel.Prelude.Text, driverMobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VehicleRouteMappingAssignTReq = VehicleRouteMappingAssignTReq {routeCode :: Kernel.Prelude.Text, driverMobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets VehicleRouteMappingAssignReq where
  type ReqWithoutSecrets VehicleRouteMappingAssignReq = VehicleRouteMappingAssignTReq
  hideSecrets (VehicleRouteMappingAssignReq {..}) = (VehicleRouteMappingAssignTReq {..})

type PostVehicleRouteMappingAssign = "assign" :> ReqBody '[JSON] VehicleRouteMappingAssignReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

data VehicleRouteMappingUserActionType
  = POST_VEHICLE_ROUTE_MAPPING_ASSIGN
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToSchema)

instance ToJSON VehicleRouteMappingUserActionType where
  toJSON POST_VEHICLE_ROUTE_MAPPING_ASSIGN = Data.Aeson.String "POST_VEHICLE_ROUTE_MAPPING_ASSIGN"

instance FromJSON VehicleRouteMappingUserActionType where
  parseJSON (Data.Aeson.String "POST_VEHICLE_ROUTE_MAPPING_ASSIGN") = pure POST_VEHICLE_ROUTE_MAPPING_ASSIGN
  parseJSON _ = fail "POST_VEHICLE_ROUTE_MAPPING_ASSIGN expected"

$(Data.Singletons.TH.genSingletons [''VehicleRouteMappingUserActionType])
