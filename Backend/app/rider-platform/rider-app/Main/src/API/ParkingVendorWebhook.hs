{-
  Copyright 2022-23, Juspay India Pvt Ltd
  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is
  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero
  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | @POST /parking/vendor/{vendorId}/webhook@: an external parking vendor's booking events. No rider login: the vendor's
-- server signs each request, and the body is kept as raw bytes so the signature is checked over exactly what was sent.
--
-- @GET /v2/parking/vendor/{vendorId}/booking/{vendorBookingId}@ (rider login): the rider app, back from the vendor's site,
-- asks whether that booking has reached us yet.
module API.ParkingVendorWebhook (API, handler, RiderAPI, riderHandler) where

import qualified Domain.Action.UI.ParkingVendorWebhook as Domain
import Environment
import EulerHS.Prelude
import Kernel.External.Meta.Webhook (RawByteString, RawJson)
import Kernel.Utils.Common
import Servant
import Tools.Auth (TokenAuth)
import Tools.FlowHandling (withFlowHandlerAPIPersonId)

type API =
  "parking"
    :> "vendor"
    :> Capture "vendorId" Text
    :> "webhook"
    :> Header "X-Webhook-Timestamp" Text
    :> Header "X-Webhook-Signature" Text
    :> ReqBody '[RawJson, OctetStream] RawByteString
    :> Post '[JSON] Domain.WebhookResp

handler :: FlowServer API
handler vendorId mbTimestamp mbSignature rawBody =
  withFlowHandlerAPI $ Domain.postWebhook vendorId mbTimestamp mbSignature rawBody

type RiderAPI =
  "v2"
    :> "parking"
    :> "vendor"
    :> Capture "vendorId" Text
    :> "booking"
    :> Capture "vendorBookingId" Text
    :> TokenAuth
    :> Get '[JSON] Domain.VendorBookingStatusResp

riderHandler :: FlowServer RiderAPI
riderHandler vendorId vendorBookingId auth@(personId, _) =
  withFlowHandlerAPIPersonId personId $ Domain.getVendorBookingStatus vendorId vendorBookingId auth
