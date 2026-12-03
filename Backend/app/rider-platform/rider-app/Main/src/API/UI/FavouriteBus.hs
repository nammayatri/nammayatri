{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.FavouriteBus
  ( API,
    handler,
    DFavouriteBus.CreateFavouriteBusReq (..),
    DFavouriteBus.RegisterActivityTokenReq (..),
    DFavouriteBus.RegisterPushToStartTokenReq (..),
    DFavouriteBus.FavouriteBusListRes (..),
  )
where

import qualified Domain.Action.UI.FavouriteBus as DFavouriteBus
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.Person as Person
import Environment
import EulerHS.Prelude hiding (state)
import Kernel.Types.APISuccess (APISuccess)
import Kernel.Types.Id (Id)
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import Tools.Auth
import Tools.FlowHandling (withFlowHandlerAPIPersonId)

type API =
  "favouriteBus"
    :> ( TokenAuth
           :> ReqBody '[JSON] DFavouriteBus.CreateFavouriteBusReq
           :> Post '[JSON] APISuccess
           :<|> TokenAuth
             :> "list"
             :> Get '[JSON] DFavouriteBus.FavouriteBusListRes
           :<|> TokenAuth
             :> "delete"
             :> Capture "routeCode" Text
             :> Delete '[JSON] APISuccess
           :<|> TokenAuth
             :> "pushToStartToken"
             :> ReqBody '[JSON] DFavouriteBus.RegisterPushToStartTokenReq
             :> Post '[JSON] APISuccess
           :<|> TokenAuth
             :> Capture "routeCode" Text
             :> "activityToken"
             :> ReqBody '[JSON] DFavouriteBus.RegisterActivityTokenReq
             :> Post '[JSON] APISuccess
       )

handler :: FlowServer API
handler =
  createFavouriteBus
    :<|> getFavouriteBuses
    :<|> deleteFavouriteBus
    :<|> registerPushToStartToken
    :<|> registerActivityToken

createFavouriteBus :: (Id Person.Person, Id Merchant.Merchant) -> DFavouriteBus.CreateFavouriteBusReq -> FlowHandler APISuccess
createFavouriteBus (riderId, _) = withFlowHandlerAPIPersonId riderId . withPersonIdLogTag riderId . DFavouriteBus.createFavouriteBus riderId

getFavouriteBuses :: (Id Person.Person, Id Merchant.Merchant) -> FlowHandler DFavouriteBus.FavouriteBusListRes
getFavouriteBuses (riderId, _) = withFlowHandlerAPIPersonId riderId . withPersonIdLogTag riderId $ DFavouriteBus.getFavouriteBuses riderId

deleteFavouriteBus :: (Id Person.Person, Id Merchant.Merchant) -> Text -> FlowHandler APISuccess
deleteFavouriteBus (riderId, _) routeCode = withFlowHandlerAPIPersonId riderId . withPersonIdLogTag riderId $ DFavouriteBus.deleteFavouriteBus riderId routeCode

registerPushToStartToken :: (Id Person.Person, Id Merchant.Merchant) -> DFavouriteBus.RegisterPushToStartTokenReq -> FlowHandler APISuccess
registerPushToStartToken (riderId, _) = withFlowHandlerAPIPersonId riderId . withPersonIdLogTag riderId . DFavouriteBus.registerPushToStartToken riderId

registerActivityToken :: (Id Person.Person, Id Merchant.Merchant) -> Text -> DFavouriteBus.RegisterActivityTokenReq -> FlowHandler APISuccess
registerActivityToken (riderId, _) routeCode = withFlowHandlerAPIPersonId riderId . withPersonIdLogTag riderId . DFavouriteBus.registerActivityToken riderId routeCode
