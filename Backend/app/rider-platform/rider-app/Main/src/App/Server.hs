{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module App.Server where

import API
import API.UI.Issue (castMOCityByMerchantShortIdAndCity)
import App.CrossCloudProxy (crossCloudProxy)
-- import Beckn.Core (logBecknRequest)
import Environment
import EulerHS.Prelude
import qualified IssueManagement.Common as IssueCommon
import IssueManagement.Tools.LookupWhitelist (issueLookupGuard)
import Kernel.Tools.Metrics.Init
import qualified Kernel.Types.App as Fields
import Kernel.Types.Flow
import Kernel.Utils.App
import qualified Kernel.Utils.Servant.Server as BU
import qualified Network.HTTP.Client as Http
import Servant
import Storage.Beam.IssueManagement ()
import Tools.Auth
import Tools.Auth.DashboardUserAuth (verifyDashboardUserAction, verifyDashboardUserS2SAction)
import "lib-dashboard" Tools.Servant.HeaderAuth (guardVerification, guardVerificationS2S)
import qualified "utils" Utils.Common.CrossCloudProxy as CCP

run :: Http.Manager -> CCP.ForwardSigning -> Env -> Application
run proxyManager forwardSigning = withModifiedEnv' riderAPI $ \modifiedEnv ->
  -- withLocalModifications modifiedEnv' riderAPI (\modifiedEnv ->
  BU.run riderAPI API.handler context modifiedEnv
    & crossCloudProxy proxyManager forwardSigning modifiedEnv
    & logRequestAndResponse' modifiedEnv
    -- & logBecknRequest modifiedEnv
    & addServantInfo modifiedEnv.appEnv.version riderAPI
    & hashBodyForSignature
    & supportProxyAuthorization
  where
    -- EXAMPLE for quickly modifying some config at top level without shared-kernel changes
    -- withLocalModifications ::
    --   SanitizedUrl a =>
    --   Env ->
    --   Proxy a ->
    --   (Env -> Application) ->
    --   Application
    -- withLocalModifications modifiedEnv proxy f req res = do
    --   let sanitizedURL = getSanitizedUrl proxy (Just req)
    --   void $ runFlowR modifiedEnv.flowRuntime modifiedEnv.appEnv $ L.setOptionLocal ApiTag (fromMaybe "" sanitizedURL)
    --   let appEnv = modifiedEnv.appEnv
    --       modifiedAppEnv = appEnv { url = sanitizedURL <|> appEnv.url }
    --       modifiedEnv' = modifiedEnv { appEnv = modifiedAppEnv }
    --   let app = f modifiedEnv'
    --   app req res

    context =
      verifyPersonAction @(FlowR AppEnv)
        :. verifyDashboardAction @(FlowR AppEnv)
        :. guardVerification issueLookupCheck (verifyDashboardUserAction @(FlowR AppEnv))
        :. guardVerificationS2S issueLookupCheckS2S (verifyDashboardUserS2SAction @(FlowR AppEnv))
        :. verifyPartnerOrganizationAction @(FlowR AppEnv)
        :. EmptyContext
    -- Chat lookups (requests carrying the issue lookup token) may only reach
    -- endpoints whitelisted in this app's issue_config for the city.
    issueLookupCheck (_, endpointId) = issueLookupGuard castMOCityByMerchantShortIdAndCity IssueCommon.CUSTOMER endpointId
    -- Same whitelist for the S2S path: it only applies to the token credential
    -- (an x-api-key is not a lookup token), so guard only when a token is present.
    issueLookupCheckS2S payload pathSegments mbApiKey mbToken _mbXff =
      case (mbApiKey, mbToken) of
        (Nothing, Just token) -> issueLookupCheck payload pathSegments token
        _ -> pure ()
