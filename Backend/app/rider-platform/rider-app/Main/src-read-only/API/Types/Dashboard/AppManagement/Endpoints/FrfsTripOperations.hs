{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.FrfsTripOperations where

import qualified "this" API.Types.UI.FRFSTicketService
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import Kernel.Types.Common
import Servant

type PostFrfsFleetOperatorCurrentOperation =
  "currentOperation" :> ReqBody '[JSON] API.Types.UI.FRFSTicketService.FleetOperatorCurrentOperationReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FleetOperatorCurrentOperationResp

type PostFrfsFleetOperatorTripAction =
  "tripAction" :> ReqBody '[JSON] API.Types.UI.FRFSTicketService.FleetOperatorTripActionReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FleetOperatorTripActionResp

data FrfsTripOperationsUserActionType
  = POST_FRFS_FLEET_OPERATOR_CURRENT_OPERATION
  | POST_FRFS_FLEET_OPERATOR_TRIP_ACTION
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''FrfsTripOperationsUserActionType])
