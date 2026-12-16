{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.Internal.SendPasswordResetEmail
  ( API,
    handler,
  )
where

import qualified Domain.Action.Internal.SendPasswordResetEmail as Domain
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.APISuccess (APISuccess)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Utils.Common
import Servant hiding (throwError)
import Storage.Beam.SystemConfigs ()

-- | Internal (api-key authed) endpoint the dashboard calls after a super admin
-- force-resets a user's password, to tell that user by email.
type API =
  "sendPasswordResetEmail"
    :> Capture "merchantShortId" Text
    :> Capture "city" Context.City
    :> Header "api-key" Text
    :> ReqBody '[JSON] Domain.SendPasswordResetEmailReq
    :> Post '[JSON] APISuccess

handler :: FlowServer API
handler = sendPasswordResetEmail

sendPasswordResetEmail :: Text -> Context.City -> Maybe Text -> Domain.SendPasswordResetEmailReq -> FlowHandler APISuccess
sendPasswordResetEmail merchantShortId city apiKey = withFlowHandlerAPI . Domain.sendPasswordResetEmail apiKey merchantShortId city
