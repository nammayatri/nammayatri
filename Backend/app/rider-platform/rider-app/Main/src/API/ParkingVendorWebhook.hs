{-
  Copyright 2022-23, Juspay India Pvt Ltd
  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is
  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero
  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.ParkingVendorWebhook (API, handler) where

import qualified Domain.Action.UI.ParkingVendorWebhook as Domain
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Environment
import EulerHS.Prelude
import Kernel.External.Meta.Webhook (RawByteString, RawJson)
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant

type API =
  "parking"
    :> "vendor"
    :> Capture "merchantOperatingCityId" (Id DMOC.MerchantOperatingCity)
    :> Capture "vendorId" Text
    :> "webhook"
    :> Header "x-forwarded-for" Text
    :> ReqBody '[RawJson, OctetStream] RawByteString
    :> Post '[JSON] Domain.WebhookResp

handler :: FlowServer API
handler cityId vendorId mbForwardedFor rawBody =
  withFlowHandlerAPI $ Domain.postWebhook cityId vendorId mbForwardedFor rawBody
