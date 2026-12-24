{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.Frontend
  ( DFrontend.GetPersonFlowStatusRes,
    DFrontend.FrontendEvent (..),
    DFrontend.NotifyEventReq (..),
    DFrontend.NotifyEventResp,
    API,
    handler,
  )
where

import qualified Domain.Action.UI.Frontend as DFrontend
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.Person as Person
import Environment
import EulerHS.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import Tools.Auth
import Tools.FlowHandling (withFlowHandlerAPIPersonId)
import Tools.NoOwnershipCheck (NoOwnershipCheck)

type API =
  "frontend"
    :> ( "flowStatus"
           -- a shared-route seat's booking lists its fellow riders, whose bookings belong to other riders
           :> NoOwnershipCheck
           :> TokenAuth
           :> QueryParam "isPolling" Bool
           :> QueryParam "checkForActiveBooking" Bool
           :> QueryParam "supportsCancellationInfo" Bool
           :> Get '[JSON] DFrontend.GetPersonFlowStatusRes
           :<|> "notifyEvent"
             :> TokenAuth
             :> ReqBody '[JSON] DFrontend.NotifyEventReq
             :> Post '[JSON] DFrontend.NotifyEventResp
       )

handler :: FlowServer API
handler =
  getPersonFlowStatus
    :<|> notifyEvent

getPersonFlowStatus :: (Id Person.Person, Id Merchant.Merchant) -> Maybe Bool -> Maybe Bool -> Maybe Bool -> FlowHandler DFrontend.GetPersonFlowStatusRes
getPersonFlowStatus (personId, merchantId) isPolling checkForActiveBooking supportsCancellationInfo = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DFrontend.getPersonFlowStatus personId merchantId isPolling checkForActiveBooking supportsCancellationInfo

notifyEvent :: (Id Person.Person, Id Merchant.Merchant) -> DFrontend.NotifyEventReq -> FlowHandler DFrontend.NotifyEventResp
notifyEvent (personId, merchantId) req = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DFrontend.notifyEvent personId merchantId req
