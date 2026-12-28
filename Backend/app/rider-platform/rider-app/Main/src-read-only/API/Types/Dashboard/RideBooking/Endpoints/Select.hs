{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.RideBooking.Endpoints.Select where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Action.UI.Select
import qualified "this" Domain.Types.Estimate
import qualified "this" Domain.Types.Person
import EulerHS.Prelude hiding (id, state)
import Kernel.Types.Common
import qualified Kernel.Types.Id
import Servant
import qualified "this" SharedLogic.Cancel

type PostSelectEstimate =
  "estimate" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
    :> Capture
         "estimateId"
         (Kernel.Types.Id.Id Domain.Types.Estimate.Estimate)
    :> "select"
    :> ReqBody '[JSON] Domain.Action.UI.Select.DSelectReq
    :> Post
         '[JSON]
         Domain.Action.UI.Select.MultimodalSelectRes

type GetSelectQuotes =
  Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> Capture "estimateId" (Kernel.Types.Id.Id Domain.Types.Estimate.Estimate) :> "quotes"
    :> Get
         '[JSON]
         Domain.Action.UI.Select.SelectListRes

type GetSelectResult =
  Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> Capture "estimateId" (Kernel.Types.Id.Id Domain.Types.Estimate.Estimate) :> "result"
    :> Get
         '[JSON]
         Domain.Action.UI.Select.QuotesResultResponse

type PostSelectCancelSearch =
  Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
    :> Capture
         "estimateId"
         (Kernel.Types.Id.Id Domain.Types.Estimate.Estimate)
    :> "cancel"
    :> Post '[JSON] SharedLogic.Cancel.CancelAPIResponse

data SelectUserActionType
  = POST_SELECT_ESTIMATE
  | GET_SELECT_QUOTES
  | GET_SELECT_RESULT
  | POST_SELECT_CANCEL_SEARCH
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''SelectUserActionType])
