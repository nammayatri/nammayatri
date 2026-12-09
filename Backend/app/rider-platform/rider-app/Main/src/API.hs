{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API
  ( API,
    handler,
    riderAPI,
  )
where

import qualified API.Action.UI.LegalPublishInternal as LegalPublishInternal
import qualified API.Action.UI.RoutePolylinesInternal as RoutePolylinesInternal
import qualified API.Action.UI.TripActualsInternal as TripActualsInternal
import qualified API.Beckn as Beckn
import qualified API.Beckn.FRFSSeller as BecknFRFSSeller
import qualified API.Beckn.FRFSSeller.Onboarding as BecknFRFSSellerOnboarding
import qualified API.Beckn.FRFSSellerRSF as BecknFRFSSellerRSF
import qualified API.DashboardExotel as DashboardExotel
import qualified API.DirectDashboard as DirectDashboard
import qualified API.FRFS as FRFS
import qualified API.FRFSMetrics as FRFSMetrics
import qualified API.IGM as IGM
import qualified API.Internal as Internal
import qualified API.MetaWhatsappWebhook as MetaWhatsappWebhook
import qualified API.MetaXyneDeskWebhook as MetaXyneDeskWebhook
import qualified API.OnixBapWebhook as OnixBapWebhook
import qualified API.ParkingVendorWebhook as ParkingVendorWebhook
import qualified API.UI as UI
import qualified Data.ByteString as BS
import Data.OpenApi hiding (Header)
import qualified Domain.Action.Internal.Payout as Payout
import qualified Domain.Action.UI.Payment as Payment
import qualified Domain.Types.Merchant as DM
import Environment
import EulerHS.Prelude
import qualified Kernel.External.Payment.Juspay.Webhook as Juspay
import qualified Kernel.External.Payment.Stripe.Webhook as Stripe
import qualified Kernel.External.Payout.Juspay.Webhook as JuspayPayout
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Types.Servant (RawByteString (..))
import Kernel.Utils.Common
import Kernel.Utils.Servant.BasicAuth ()
import Kernel.Utils.Servant.HTML
import Servant hiding (serveDirectoryWebApp, throwError)
import Servant.OpenApi
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo as ActorInfo
import qualified Tools.Payment as TPayment
import qualified "utils" Utils.Common.CrossCloudProxy as CCP

type API =
  MainAPI
    :<|> IGM.IGMAPI
    :<|> FRFS.APIM
    :<|> BecknFRFSSeller.API
    :<|> BecknFRFSSellerOnboarding.API
    :<|> BecknFRFSSellerRSF.API
    :<|> Beckn.API -- TODO : Revert after 2.x release
    :<|> Beckn.APIV2 -- TODO : Revert after 2.x release
    :<|> OnixBapWebhook.API
    :<|> SwaggerAPI
    :<|> OpenAPI
    :<|> Raw

type MainAPI =
  UI.API
    -- :<|> Beckn.API -- TODO :: Needs to be deprecated  -- TODO : Revert after 2.x release
    -- :<|> Beckn.APIV2 -- TODO : Revert after 2.x release
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> QueryParam "city" Context.City
             :> QueryParam "serviceType" TPayment.PaymentServiceType
             :> QueryParam "placeId" Text
             :> CCP.CloudIdentifier ('CCP.IdInBody '["content", "order", "order_id"]) 'CCP.ResolveTagged
             :> Juspay.JuspayWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> QueryParam "city" Context.City
             :> QueryParam "serviceType" TPayment.PaymentServiceType
             :> QueryParam "placeId" Text
             :> Stripe.StripeWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> QueryParam "city" Context.City
             :> QueryParam "serviceType" TPayment.PaymentServiceType
             :> QueryParam "placeId" Text
             :> "test"
             :> Stripe.StripeWebhookAPI
         )
    :<|> DirectDashboard.API
    :<|> DashboardExotel.API
    :<|> Internal.API
    :<|> LegalPublishInternal.API
    :<|> RoutePolylinesInternal.API
    :<|> TripActualsInternal.API
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> QueryParam "city" Context.City
             :> "v2"
             :> JuspayPayout.JuspayPayoutWebhookAPI
         )
    :<|> FRFSMetrics.API
    :<|> MetaWhatsappWebhook.API
    :<|> MetaXyneDeskWebhook.API
    :<|> ParkingVendorWebhook.API

riderAPI :: Proxy API
riderAPI = Proxy

handler :: FlowServer API
handler =
  mainServer
    :<|> IGM.handler
    :<|> FRFS.handlerM
    :<|> BecknFRFSSeller.handler
    :<|> BecknFRFSSellerOnboarding.handler
    :<|> BecknFRFSSellerRSF.handler
    :<|> Beckn.handler -- TODO : Revert after 2.x release
    :<|> const Beckn.handler -- TODO : Revert after 2.x release
    :<|> OnixBapWebhook.handler
    :<|> writeSwaggerHTMLFlow
    :<|> writeOpenAPIFlow
    :<|> serveDirectoryWebApp "swagger"

mainServer :: FlowServer MainAPI
mainServer =
  UI.handler
    -- :<|> Beckn.handler  -- TODO : Revert after 2.x release
    -- :<|> const Beckn.handler  -- TODO : Revert after 2.x release
    :<|> juspayWebhookHandler
    :<|> stripeWebhookHandler
    :<|> stripeTestWebhookHandler
    :<|> DirectDashboard.handler
    :<|> DashboardExotel.handler
    :<|> Internal.handler
    :<|> LegalPublishInternal.handler
    :<|> RoutePolylinesInternal.handler
    :<|> TripActualsInternal.handler
    :<|> juspayPayoutWebhookHandlerV2
    :<|> FRFSMetrics.handler
    :<|> MetaWhatsappWebhook.handler
    :<|> MetaXyneDeskWebhook.handler
    :<|> ParkingVendorWebhook.handler

type SwaggerAPI = "swagger" :> Get '[HTML] BS.ByteString

type OpenAPI = "openapi" :> Get '[JSON] OpenApi

openAPI :: OpenApi
openAPI = do
  let openApi = toOpenApi (Proxy :: Proxy MainAPI)
  openApi
    { _openApiInfo =
        (_openApiInfo openApi)
          { _infoTitle = "Yatri",
            _infoVersion = "1.0"
          }
    }

writeSwaggerHTMLFlow :: FlowServer SwaggerAPI
writeSwaggerHTMLFlow = lift $ BS.readFile "swagger/index.html"

writeOpenAPIFlow :: FlowServer OpenAPI
writeOpenAPIFlow = pure openAPI

juspayWebhookHandler ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe TPayment.PaymentServiceType ->
  Maybe Text ->
  BasicAuthData ->
  Value ->
  FlowHandler AckResponse
juspayWebhookHandler merchantShortId mbCity mbServiceType mbPlaceId secret =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo . Payment.juspayWebhookHandler merchantShortId mbCity mbServiceType mbPlaceId secret

stripeWebhookHandler ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe TPayment.PaymentServiceType ->
  Maybe Text ->
  Maybe Text ->
  RawByteString ->
  FlowHandler AckResponse
stripeWebhookHandler merchantShortId mbCity mbServiceType mbPlaceId mbSigHeader =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo . Payment.stripeWebhookHandler merchantShortId mbCity mbServiceType mbPlaceId mbSigHeader

stripeTestWebhookHandler ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe TPayment.PaymentServiceType ->
  Maybe Text ->
  Maybe Text ->
  RawByteString ->
  FlowHandler AckResponse
stripeTestWebhookHandler merchantShortId mbCity mbServiceType mbPlaceId mbSigHeader =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo . Payment.stripeTestWebhookHandler merchantShortId mbCity mbServiceType mbPlaceId mbSigHeader

juspayPayoutWebhookHandlerV2 ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  BasicAuthData ->
  Value ->
  FlowHandler AckResponse
juspayPayoutWebhookHandlerV2 merchantShortId mbOpCity secret value' =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo $ Payout.juspayPayoutWebhookHandler merchantShortId mbOpCity secret value'
