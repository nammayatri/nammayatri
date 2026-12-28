{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.FavouriteBus
  ( API,
    handler,
  )
where

import qualified API.Types.UI.FavouriteBus
import qualified Control.Lens
import qualified Data.Text
import qualified Domain.Action.UI.FavouriteBus
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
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
  ( TokenAuth :> "favouriteBus" :> ReqBody ('[JSON]) API.Types.UI.FavouriteBus.CreateFavouriteBusReq
      :> Post
           ('[JSON])
           Kernel.Types.APISuccess.APISuccess
  )
    :<|> TokenAuth
    :> "favouriteBus"
    :> "list"
    :> Get
         ('[JSON])
         API.Types.UI.FavouriteBus.FavouriteBusListRes
    :<|> TokenAuth
    :> "favouriteBus"
    :> "delete"
    :> Capture
         "routeCode"
         Data.Text.Text
    :> Delete
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "favouriteBus"
    :> Capture
         "routeCode"
         Data.Text.Text
    :> "activityToken"
    :> ReqBody
         ('[JSON])
         API.Types.UI.FavouriteBus.RegisterActivityTokenReq
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess

handler :: Environment.FlowServer API
handler = postFavouriteBus :<|> getFavouriteBusList :<|> deleteFavouriteBusDelete :<|> postFavouriteBusActivityToken

postFavouriteBus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.FavouriteBus.CreateFavouriteBusReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFavouriteBus auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FavouriteBus.postFavouriteBus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

getFavouriteBusList :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.FavouriteBus.FavouriteBusListRes
getFavouriteBusList auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FavouriteBus.getFavouriteBusList (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)

deleteFavouriteBusDelete ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
deleteFavouriteBusDelete auth routeCode = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FavouriteBus.deleteFavouriteBusDelete (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) routeCode

postFavouriteBusActivityToken ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  API.Types.UI.FavouriteBus.RegisterActivityTokenReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFavouriteBusActivityToken auth routeCode req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FavouriteBus.postFavouriteBusActivityToken (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) routeCode req
