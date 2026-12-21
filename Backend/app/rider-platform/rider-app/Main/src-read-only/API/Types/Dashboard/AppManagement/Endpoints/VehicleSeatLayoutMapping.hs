{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.VehicleSeatLayoutMapping where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Text
import qualified "this" Domain.Types.SeatLayout
import qualified "this" Domain.Types.VehicleSeatLayoutMapping
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant

data VehicleSeatLayoutMappingItem = VehicleSeatLayoutMappingItem
  { gtfsId :: Data.Text.Text,
    id :: Kernel.Types.Id.Id Domain.Types.VehicleSeatLayoutMapping.VehicleSeatLayoutMapping,
    seatLayoutId :: Kernel.Types.Id.Id Domain.Types.SeatLayout.SeatLayout,
    seatSelectionType :: Kernel.Prelude.Maybe Domain.Types.VehicleSeatLayoutMapping.SeatSelectionType,
    vehicleNo :: Data.Text.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VehicleSeatLayoutMappingUpsertEntry = VehicleSeatLayoutMappingUpsertEntry
  { gtfsId :: Data.Text.Text,
    seatLayoutId :: Kernel.Types.Id.Id Domain.Types.SeatLayout.SeatLayout,
    seatSelectionType :: Kernel.Prelude.Maybe Domain.Types.VehicleSeatLayoutMapping.SeatSelectionType,
    vehicleNo :: Data.Text.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets VehicleSeatLayoutMappingUpsertEntry where
  hideSecrets = Kernel.Prelude.identity

data VehicleSeatLayoutMappingUpsertReq = VehicleSeatLayoutMappingUpsertReq {entries :: [VehicleSeatLayoutMappingUpsertEntry]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VehicleSeatLayoutMappingUpsertTReq = VehicleSeatLayoutMappingUpsertTReq {entries :: [VehicleSeatLayoutMappingUpsertEntry]}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets VehicleSeatLayoutMappingUpsertReq where
  type ReqWithoutSecrets VehicleSeatLayoutMappingUpsertReq = VehicleSeatLayoutMappingUpsertTReq
  hideSecrets (VehicleSeatLayoutMappingUpsertReq {..}) = VehicleSeatLayoutMappingUpsertTReq {entries = map hideSecrets entries}

type ListVehicleSeatLayoutMapping =
  "list" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int :> MandatoryQueryParam "gtfsId" Data.Text.Text
    :> Get
         '[JSON]
         [VehicleSeatLayoutMappingItem]

type UpsertVehicleSeatLayoutMapping = "upsert" :> ReqBody '[JSON] VehicleSeatLayoutMappingUpsertReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type DeleteVehicleSeatLayoutMapping = Capture "vehicleNo" Data.Text.Text :> Capture "gtfsId" Data.Text.Text :> "delete" :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

data VehicleSeatLayoutMappingUserActionType
  = LIST_VEHICLE_SEAT_LAYOUT_MAPPING
  | UPSERT_VEHICLE_SEAT_LAYOUT_MAPPING
  | DELETE_VEHICLE_SEAT_LAYOUT_MAPPING
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''VehicleSeatLayoutMappingUserActionType])
