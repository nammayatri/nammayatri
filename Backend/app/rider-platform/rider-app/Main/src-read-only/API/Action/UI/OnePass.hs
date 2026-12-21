{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.OnePass
  ( API,
    handler,
  )
where

import qualified API.Types.UI.OnePass
import qualified Control.Lens
import qualified Data.Maybe
import qualified Data.Text
import qualified Domain.Action.UI.OnePass
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Domain.Types.PurchasedPass
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( TokenAuth :> "onePass" :> "purses" :> QueryParam "deviceId" Data.Text.Text :> QueryParam "imeiNumber" Data.Text.Text
      :> Get
           '[JSON]
           [API.Types.UI.OnePass.OnePassPurseAPIEntity]
  )
    :<|> TokenAuth
    :> "onePass"
    :> Capture
         "purchasedPassId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass)
    :> Get
         '[JSON]
         (Data.Maybe.Maybe API.Types.UI.OnePass.OnePassAPIEntity)
    :<|> TokenAuth
    :> "onePass"
    :> Capture
         "purchasedPassId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass)
    :> "savedJourneys"
    :> Get
         '[JSON]
         [API.Types.UI.OnePass.SavedJourneyAPIEntity]
    :<|> TokenAuth
    :> "onePass"
    :> Capture
         "purchasedPassId"
         (Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass)
    :> "savedJourneys"
    :> ReqBody
         '[JSON]
         API.Types.UI.OnePass.SetSavedJourneysReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "onePass"
    :> "book"
    :> ReqBody
         '[JSON]
         API.Types.UI.OnePass.OnePassMultiLegBookReq
    :> Post
         '[JSON]
         API.Types.UI.OnePass.OnePassMultiLegBookResp

handler :: Environment.FlowServer API
handler = getOnePassPurses :<|> getOnePass :<|> getOnePassSavedJourneys :<|> postOnePassSavedJourneys :<|> postOnePassBook

getOnePassPurses ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Environment.FlowHandler [API.Types.UI.OnePass.OnePassPurseAPIEntity]
getOnePassPurses auth deviceId imeiNumber = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OnePass.getOnePassPurses (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) deviceId imeiNumber

getOnePass ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass ->
  Environment.FlowHandler (Data.Maybe.Maybe API.Types.UI.OnePass.OnePassAPIEntity)
getOnePass auth purchasedPassId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OnePass.getOnePass (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) purchasedPassId

getOnePassSavedJourneys ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass ->
  Environment.FlowHandler [API.Types.UI.OnePass.SavedJourneyAPIEntity]
getOnePassSavedJourneys auth purchasedPassId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OnePass.getOnePassSavedJourneys (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) purchasedPassId

postOnePassSavedJourneys ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass ->
  API.Types.UI.OnePass.SetSavedJourneysReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postOnePassSavedJourneys auth purchasedPassId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OnePass.postOnePassSavedJourneys (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) purchasedPassId req

postOnePassBook ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.OnePass.OnePassMultiLegBookReq ->
  Environment.FlowHandler API.Types.UI.OnePass.OnePassMultiLegBookResp
postOnePassBook auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OnePass.postOnePassBook (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req
