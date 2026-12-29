{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.SavedReqLocation
  ( API,
    handler,
    DSavedReqLocation.CreateSavedReqLocationReq (..),
    DSavedReqLocation.SavedReqLocationsListRes (..),
  )
where

import qualified Domain.Action.UI.SavedReqLocation as DSavedReqLocation
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.Person as Person
import Domain.Types.SavedReqLocation (SavedReqLocationKind)
import Environment
import EulerHS.Prelude hiding (state)
import Kernel.Types.APISuccess (APISuccess)
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Id (Id)
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import Tools.Auth
import Tools.FlowHandling (withFlowHandlerAPIPersonId)

type API =
  "savedLocation"
    :> ( TokenAuth
           :> ReqBody '[JSON] DSavedReqLocation.CreateSavedReqLocationReq
           :> Post '[JSON] APISuccess
           :<|> TokenAuth
             :> "list"
             :> QueryParam "kind" SavedReqLocationKind
             :> Get '[JSON] DSavedReqLocation.SavedReqLocationsListRes
           :<|> TokenAuth
             :> Capture "tag" Text
             :> QueryParam "kind" SavedReqLocationKind
             :> Delete '[JSON] APISuccess
       )

handler :: FlowServer API
handler =
  createSavedReqLocation
    :<|> getSavedReqLocations
    :<|> deleteSavedReqLocation

createSavedReqLocation :: (Id Person.Person, Id Merchant.Merchant) -> DSavedReqLocation.CreateSavedReqLocationReq -> FlowHandler APISuccess.APISuccess
createSavedReqLocation (riderId, _) = withFlowHandlerAPIPersonId riderId . withPersonIdLogTag riderId . DSavedReqLocation.createSavedReqLocation riderId

getSavedReqLocations :: (Id Person.Person, Id Merchant.Merchant) -> Maybe SavedReqLocationKind -> FlowHandler DSavedReqLocation.SavedReqLocationsListRes
getSavedReqLocations (riderId, _) = withFlowHandlerAPIPersonId riderId . withPersonIdLogTag riderId . DSavedReqLocation.getSavedReqLocations riderId

deleteSavedReqLocation :: (Id Person.Person, Id Merchant.Merchant) -> Text -> Maybe SavedReqLocationKind -> FlowHandler APISuccess.APISuccess
deleteSavedReqLocation (riderId, _) tag = withFlowHandlerAPIPersonId riderId . withPersonIdLogTag riderId . DSavedReqLocation.deleteSavedReqLocation riderId tag
