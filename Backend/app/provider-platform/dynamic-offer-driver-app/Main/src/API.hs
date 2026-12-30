{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API where

import qualified API.Action.UI.FRFSBookingRatingInternal as FRFSBookingRatingInternal
import qualified API.Action.UI.LegalPublishInternal as LegalPublishInternal
import qualified API.Beckn as Beckn
import qualified API.DashboardCacAuth as DashboardCacAuth
import qualified API.DashboardDriverInfoByPhoneNumber as DashboardDriverInfo
import qualified API.DashboardExotel as DashboardExotel
import qualified API.DashboardFleetRegistration as DashboardFleetRegistration
import qualified API.DashboardInternalAuth as DashboardInternalAuth
import qualified API.DashboardLogin as DashboardLogin
import qualified API.DirectDashboard as DirectDashboard
import qualified API.EShramBrowser as EShramBrowser
import qualified API.IGM as IGM
import qualified API.Internal as Internal
import qualified API.Internal.SyncSearch as InternalSyncSearch
import qualified API.OnixBppWebhook as OnixBppWebhook
import qualified API.RSF as RSF
import qualified API.UI as UI
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.OpenApi
import qualified Domain.Action.UI.DriverOnboarding.DigiLockerCallback as DigiLockerCallback
import qualified Domain.Action.UI.DriverOnboarding.HyperVergeWebhook as HyperVergeWebhook
import qualified Domain.Action.UI.DriverOnboarding.IdfyWebhook as DriverOnboarding
import qualified Domain.Action.UI.Payment as Payment
import qualified Domain.Action.UI.Payout as Payout
import qualified Domain.Action.UI.SafetyWebhook as SafetyWebhook
import qualified Domain.Action.UI.StripeAccountWebhook as StripeAccountWH
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Plan as Plan
import Environment
import EulerHS.Prelude
import qualified Kernel.External.Payment.Juspay.Webhook as Juspay
import qualified Kernel.External.Payment.Stripe.AccountWebhook as StripeAccount
import qualified Kernel.External.Payout.Juspay.Webhook as JuspayPayout
import qualified Kernel.External.Payout.Stripe.Webhook as Stripe
import qualified Kernel.External.Verification.Interface.Idfy as Idfy
import Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Types.Servant (RawByteString (..))
import Kernel.Utils.Common
import Kernel.Utils.Servant.BasicAuth ()
import Kernel.Utils.Servant.HTML
import Servant hiding (serveDirectoryWebApp)
import Servant.OpenApi
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo as ActorInfo
import qualified "utils" Utils.Common.CrossCloudProxy as CCP

type DriverOfferAPI =
  MainAPI
    :<|> IGM.API
    :<|> Beckn.API -- TODO : Revert after 2.x release
    -- Mounted at the DriverOfferAPI level (not in MainAPI) to skip OpenAPI
    -- schema derivation: the BECKN-shaped SearchReqV2 has no ToSchema instance.
    :<|> RSF.API
    :<|> ("internal" :> InternalSyncSearch.API)
    :<|> OnixBppWebhook.API
    :<|> EShramBrowser.API
    :<|> SwaggerAPI
    :<|> OpenAPI
    :<|> Raw

type MainAPI =
  UI.API
    -- :<|> Beckn.API -- TODO : Revert after 2.x release
    :<|> Idfy.IdfyWebhookAPI
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> Idfy.IdfyWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> Capture "city" Context.City
             :> Idfy.IdfyWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> CCP.CloudIdentifier ('CCP.IdInBody '["content", "order", "order_id"]) 'CCP.ResolveTagged
             :> Juspay.JuspayWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> QueryParam "city" Context.City
             :> QueryParam "serviceName" Plan.ServiceNames
             :> "v2"
             :> CCP.CloudIdentifier ('CCP.IdInBody '["content", "order", "order_id"]) 'CCP.ResolveTagged
             :> Juspay.JuspayWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> Capture "city" Context.City
             :> SafetyWebhook.SafetyWebhookAPI
         )
    :<|> HyperVergeWebhook.HyperVergeResultWebhookAPI
    :<|> HyperVergeWebhook.HyperVergeVerificationWebhookAPI
    :<|> DigiLockerCallback.DigiLockerCallbackAPI
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> CCP.CloudIdentifier ('CCP.IdInBody '["info", "merchantOrderId"]) 'CCP.ResolveTagged
             :> JuspayPayout.JuspayPayoutWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> CCP.CloudIdentifier ('CCP.IdInBody '["info", "merchantOrderId"]) 'CCP.ResolveTagged
             :> QueryParam "city" Context.City
             :> QueryParam "serviceName" Plan.ServiceNames
             :> "v2"
             :> JuspayPayout.JuspayPayoutWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> QueryParam "city" Context.City
             :> QueryParam "serviceName" Plan.ServiceNames
             :> Stripe.PayoutStripeWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> QueryParam "city" Context.City
             :> QueryParam "serviceName" Plan.ServiceNames
             :> "test"
             :> Stripe.PayoutStripeWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> QueryParam "city" Context.City
             :> StripeAccount.AccountStripeWebhookAPI
         )
    :<|> ( Capture "merchantId" (ShortId DM.Merchant)
             :> QueryParam "city" Context.City
             :> "test"
             :> StripeAccount.AccountStripeWebhookAPI
         )
    :<|> DirectDashboard.API
    :<|> DashboardLogin.API
    -- Dashboard routes that are not part of the login tree and are not
    -- capability-authorized: an api-key probe, the CAC shim, and fleet-owner
    -- onboarding. Same /direct-dashboard prefix so ingress stays a prefix swap.
    :<|> ( "direct-dashboard"
             :> ( DashboardInternalAuth.API
                    :<|> DashboardCacAuth.API
                    :<|> DashboardFleetRegistration.API
                    :<|> DashboardExotel.API
                    :<|> DashboardDriverInfo.API
                )
         )
    :<|> Internal.API
    :<|> LegalPublishInternal.API
    :<|> FRFSBookingRatingInternal.API

driverOfferAPI :: Proxy DriverOfferAPI
driverOfferAPI = Proxy

mainServer :: FlowServer MainAPI
mainServer =
  UI.handler
    -- :<|> Beckn.handler -- TODO : Revert after 2.x release
    :<|> oldIdfyWebhookHandler
    :<|> idfyWebhookHandler
    :<|> idfyWebhookV2Handler
    :<|> juspayWebhookHandler
    :<|> juspayWebhookHandlerV2
    :<|> safetyWebhookHandler
    :<|> hyperVergeResultWebhookHandler
    :<|> hyperVergeVerificaitonWebhookHandler
    :<|> digiLockerCallbackHandler
    :<|> juspayPayoutWebhookHandler
    :<|> juspayPayoutWebhookHandlerV2
    :<|> stripePayoutWebhookHandler
    :<|> stripeTestPayoutWebhookHandler
    :<|> stripeAccountWebhookHandler
    :<|> stripeTestAccountWebhookHandler
    :<|> DirectDashboard.handler
    :<|> DashboardLogin.handler
    :<|> ( DashboardInternalAuth.handler
             :<|> DashboardCacAuth.handler
             :<|> DashboardFleetRegistration.handler
             :<|> DashboardExotel.handler
             :<|> DashboardDriverInfo.handler
         )
    :<|> Internal.handler
    :<|> LegalPublishInternal.handler
    :<|> FRFSBookingRatingInternal.handler

driverOfferServer :: FlowServer DriverOfferAPI
driverOfferServer =
  mainServer
    :<|> IGM.handler
    :<|> Beckn.handler -- TODO : Revert after 2.x release
    :<|> RSF.handler
    :<|> InternalSyncSearch.handler
    :<|> OnixBppWebhook.handler
    :<|> EShramBrowser.handler
    :<|> writeSwaggerHTMLFlow
    :<|> writeOpenAPIFlow
    :<|> serveDirectoryWebApp "swagger"

type SwaggerAPI = "swagger" :> Get '[HTML] BS.ByteString

type OpenAPI = "openapi" :> Get '[JSON] OpenApi

openAPI :: OpenApi
openAPI = do
  let openApi = toOpenApi (Proxy :: Proxy MainAPI)
  openApi
    { _openApiInfo =
        (_openApiInfo openApi)
          { _infoTitle = "Namma Yatri Partner",
            _infoVersion = "1.0"
          }
    }

writeSwaggerHTMLFlow :: FlowServer SwaggerAPI
writeSwaggerHTMLFlow = lift $ BS.readFile "swagger/index.html"

writeOpenAPIFlow :: FlowServer OpenAPI
writeOpenAPIFlow = pure openAPI

idfyWebhookV2Handler ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Value ->
  FlowHandler AckResponse
idfyWebhookV2Handler merchantShortId opCity secret =
  withFlowHandlerAPI . DriverOnboarding.idfyWebhookV2Handler merchantShortId opCity secret

idfyWebhookHandler ::
  ShortId DM.Merchant ->
  Maybe Text ->
  Value ->
  FlowHandler AckResponse
idfyWebhookHandler merchantShortId secret =
  withFlowHandlerAPI . DriverOnboarding.idfyWebhookHandler merchantShortId secret

oldIdfyWebhookHandler ::
  Maybe Text ->
  Value ->
  FlowHandler AckResponse
oldIdfyWebhookHandler secret =
  withFlowHandlerAPI . DriverOnboarding.oldIdfyWebhookHandler secret

juspayWebhookHandler ::
  ShortId DM.Merchant ->
  BasicAuthData ->
  Value ->
  FlowHandler AckResponse
juspayWebhookHandler merchantShortId secret value' =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo $ Payment.juspayWebhookHandler merchantShortId Nothing Nothing secret value'

juspayWebhookHandlerV2 ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe Plan.ServiceNames ->
  BasicAuthData ->
  Aeson.Value ->
  FlowHandler AckResponse
juspayWebhookHandlerV2 merchantShortId mbOpCity mbServiceName secret webhookPayload =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo $ Payment.juspayWebhookHandler merchantShortId mbOpCity mbServiceName secret webhookPayload

safetyWebhookHandler ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Value ->
  FlowHandler AckResponse
safetyWebhookHandler merchantShortId mbOpCity secret =
  withFlowHandlerAPI . SafetyWebhook.safetyWebhookHandler merchantShortId mbOpCity secret

hyperVergeResultWebhookHandler ::
  Value ->
  FlowHandler AckResponse
hyperVergeResultWebhookHandler =
  withFlowHandlerAPI . HyperVergeWebhook.hyperVergeResultWebhookHandler

hyperVergeVerificaitonWebhookHandler ::
  BasicAuthData ->
  Value ->
  FlowHandler AckResponse
hyperVergeVerificaitonWebhookHandler authData =
  withFlowHandlerAPI . HyperVergeWebhook.hyperVergeVerificaitonWebhookHandler authData

digiLockerCallbackHandler ::
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Text ->
  FlowHandler AckResponse
digiLockerCallbackHandler mbError mbErrorDescription mbCode stateParam =
  withFlowHandlerAPI $ DigiLockerCallback.digiLockerCallbackHandler mbError mbErrorDescription mbCode stateParam

juspayPayoutWebhookHandler ::
  ShortId DM.Merchant ->
  BasicAuthData ->
  Value ->
  FlowHandler AckResponse
juspayPayoutWebhookHandler merchantShortId secret value' =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo $ Payout.juspayPayoutWebhookHandler merchantShortId Nothing Nothing secret value'

juspayPayoutWebhookHandlerV2 ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe Plan.ServiceNames ->
  BasicAuthData ->
  Value ->
  FlowHandler AckResponse
juspayPayoutWebhookHandlerV2 merchantShortId mbOpCity mbServiceName secret value' =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo $ Payout.juspayPayoutWebhookHandler merchantShortId mbOpCity mbServiceName secret value'

stripePayoutWebhookHandler ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe Plan.ServiceNames ->
  Maybe Text ->
  RawByteString ->
  FlowHandler AckResponse
stripePayoutWebhookHandler merchantShortId mbOpCity mbServiceName mbSigHeader =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo . Payout.stripePayoutWebhookHandler merchantShortId mbOpCity mbServiceName mbSigHeader

stripeTestPayoutWebhookHandler ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe Plan.ServiceNames ->
  Maybe Text ->
  RawByteString ->
  FlowHandler AckResponse
stripeTestPayoutWebhookHandler merchantShortId mbOpCity mbServiceName mbSigHeader =
  withFlowHandlerAPI . ActorInfo.withRequestIdActorInfo . Payout.stripeTestPayoutWebhookHandler merchantShortId mbOpCity mbServiceName mbSigHeader

stripeAccountWebhookHandler ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe Text ->
  RawByteString ->
  FlowHandler AckResponse
stripeAccountWebhookHandler merchantShortId mbOpCity mbSigHeader =
  withFlowHandlerAPI . StripeAccountWH.stripeAccountWebhookHandler merchantShortId mbOpCity mbSigHeader

stripeTestAccountWebhookHandler ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe Text ->
  RawByteString ->
  FlowHandler AckResponse
stripeTestAccountWebhookHandler merchantShortId mbOpCity mbSigHeader =
  withFlowHandlerAPI . StripeAccountWH.stripeTestAccountWebhookHandler merchantShortId mbOpCity mbSigHeader
