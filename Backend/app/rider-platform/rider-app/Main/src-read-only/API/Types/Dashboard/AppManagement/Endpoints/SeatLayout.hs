{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.SeatLayout where

import qualified Data.Maybe
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Text
import qualified "this" Domain.Types.Seat
import qualified "this" Domain.Types.SeatLayout
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant

data SeatDef = SeatDef
  { col :: Data.Maybe.Maybe Kernel.Prelude.Int,
    directionDegrees :: Data.Maybe.Maybe Kernel.Prelude.Int,
    id :: Data.Maybe.Maybe (Kernel.Types.Id.Id Domain.Types.Seat.Seat),
    isBookable :: Data.Maybe.Maybe Kernel.Prelude.Bool,
    isLadiesOnly :: Data.Maybe.Maybe Kernel.Prelude.Bool,
    label :: Data.Maybe.Maybe Data.Text.Text,
    minStopsRequired :: Data.Maybe.Maybe Kernel.Prelude.Int,
    row :: Data.Maybe.Maybe Kernel.Prelude.Int,
    seatType :: Data.Maybe.Maybe Domain.Types.Seat.SeatType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets SeatDef where
  hideSecrets = Kernel.Prelude.identity

data SeatLayoutDetailResp = SeatLayoutDetailResp
  { columns :: Kernel.Prelude.Int,
    id :: Kernel.Types.Id.Id Domain.Types.SeatLayout.SeatLayout,
    name :: Data.Text.Text,
    rows :: Kernel.Prelude.Int,
    seats :: [Domain.Types.Seat.Seat]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SeatLayoutUpsertReq = SeatLayoutUpsertReq
  { columns :: Data.Maybe.Maybe Kernel.Prelude.Int,
    name :: Data.Maybe.Maybe Data.Text.Text,
    rows :: Data.Maybe.Maybe Kernel.Prelude.Int,
    seatLayoutId :: Kernel.Types.Id.Id Domain.Types.SeatLayout.SeatLayout,
    seatsToCreate :: [SeatDef],
    seatsToDelete :: [Kernel.Types.Id.Id Domain.Types.Seat.Seat],
    seatsToUpdate :: [SeatDef]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SeatLayoutUpsertTReq = SeatLayoutUpsertTReq
  { columns :: Data.Maybe.Maybe Kernel.Prelude.Int,
    name :: Data.Maybe.Maybe Data.Text.Text,
    rows :: Data.Maybe.Maybe Kernel.Prelude.Int,
    seatLayoutId :: Kernel.Types.Id.Id Domain.Types.SeatLayout.SeatLayout,
    seatsToCreate :: [SeatDef],
    seatsToDelete :: [Kernel.Types.Id.Id Domain.Types.Seat.Seat],
    seatsToUpdate :: [SeatDef]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets SeatLayoutUpsertReq where
  type ReqWithoutSecrets SeatLayoutUpsertReq = SeatLayoutUpsertTReq
  hideSecrets (SeatLayoutUpsertReq {..}) = (SeatLayoutUpsertTReq {seatsToCreate = map hideSecrets seatsToCreate, seatsToUpdate = map hideSecrets seatsToUpdate, ..})

type UpsertSeatLayout = "upsert" :> ReqBody '[JSON] SeatLayoutUpsertReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type ListSeatLayout = "list" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int :> Get '[JSON] [Domain.Types.SeatLayout.SeatLayout]

type GetSeatLayout = Capture "seatLayoutId" (Kernel.Types.Id.Id Domain.Types.SeatLayout.SeatLayout) :> Get '[JSON] SeatLayoutDetailResp

type DeleteSeatLayout = Capture "seatLayoutId" (Kernel.Types.Id.Id Domain.Types.SeatLayout.SeatLayout) :> "delete" :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

data SeatLayoutUserActionType
  = UPSERT_SEAT_LAYOUT
  | LIST_SEAT_LAYOUT
  | GET_SEAT_LAYOUT
  | DELETE_SEAT_LAYOUT
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''SeatLayoutUserActionType])
