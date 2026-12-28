-- | Admin management surface for S2S API keys (DashboardAuth 'DASHBOARD_ADMIN — humans only;
-- the S2S combinator is never applied here, so a key cannot manage keys).
module API.Dashboard.S2SKey where

import qualified Domain.Action.Dashboard.S2SKey as DS2S
import qualified Domain.Types.S2sApiKey as DS2SK
import qualified Domain.Types.S2sClient as DS2SC
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common (FlowHandlerR, FlowServerR)
import Servant
import Tools.Auth.Dashboard
import Tools.Auth.DashboardLoginFlow (DashboardLoginFlow, withDashboardDbFlowHandlerAPI)

type API =
  "admin"
    :> "s2s"
    :> ( "client"
           :> DashboardAuth 'DASHBOARD_ADMIN
           :> ReqBody '[JSON] DS2S.CreateS2sClientReq
           :> Post '[JSON] DS2S.CreateS2sClientRes
           :<|> "client"
             :> DashboardAuth 'DASHBOARD_ADMIN
             :> Capture "clientId" (Id DS2SC.S2sClient)
             :> "key"
             :> ReqBody '[JSON] DS2S.GenerateKeyReq
             :> Post '[JSON] DS2S.GenerateKeyRes
           :<|> "client"
             :> DashboardAuth 'DASHBOARD_ADMIN
             :> Capture "clientId" (Id DS2SC.S2sClient)
             :> "key"
             :> "rotate"
             :> ReqBody '[JSON] DS2S.RotateKeyReq
             :> Post '[JSON] DS2S.GenerateKeyRes
           :<|> "key"
             :> DashboardAuth 'DASHBOARD_ADMIN
             :> Capture "keyId" (Id DS2SK.S2sApiKey)
             :> "revoke"
             :> Post '[JSON] APISuccess
           :<|> "client"
             :> DashboardAuth 'DASHBOARD_ADMIN
             :> Capture "clientId" (Id DS2SC.S2sClient)
             :> "allowedIps"
             :> ReqBody '[JSON] DS2S.SetAllowedIpsReq
             :> Put '[JSON] APISuccess
           :<|> "client"
             :> DashboardAuth 'DASHBOARD_ADMIN
             :> Capture "clientId" (Id DS2SC.S2sClient)
             :> "enabled"
             :> ReqBody '[JSON] DS2S.SetEnabledReq
             :> Post '[JSON] APISuccess
           :<|> "clients"
             :> DashboardAuth 'DASHBOARD_ADMIN
             :> Get '[JSON] DS2S.ListClientsRes
           :<|> "client"
             :> DashboardAuth 'DASHBOARD_ADMIN
             :> Capture "clientId" (Id DS2SC.S2sClient)
             :> "keys"
             :> Get '[JSON] DS2S.ListKeysRes
       )

handler :: DashboardLoginFlow r => FlowServerR r API
handler =
  createS2sClient
    :<|> generateKey
    :<|> rotateKey
    :<|> revokeKey
    :<|> setAllowedIps
    :<|> setClientEnabled
    :<|> listClients
    :<|> listKeys

createS2sClient :: DashboardLoginFlow r => TokenInfo -> DS2S.CreateS2sClientReq -> FlowHandlerR r DS2S.CreateS2sClientRes
createS2sClient tokenInfo = withDashboardDbFlowHandlerAPI . DS2S.createS2sClient tokenInfo

generateKey :: DashboardLoginFlow r => TokenInfo -> Id DS2SC.S2sClient -> DS2S.GenerateKeyReq -> FlowHandlerR r DS2S.GenerateKeyRes
generateKey tokenInfo clientId = withDashboardDbFlowHandlerAPI . DS2S.generateKey tokenInfo clientId

rotateKey :: DashboardLoginFlow r => TokenInfo -> Id DS2SC.S2sClient -> DS2S.RotateKeyReq -> FlowHandlerR r DS2S.GenerateKeyRes
rotateKey tokenInfo clientId = withDashboardDbFlowHandlerAPI . DS2S.rotateKey tokenInfo clientId

revokeKey :: DashboardLoginFlow r => TokenInfo -> Id DS2SK.S2sApiKey -> FlowHandlerR r APISuccess
revokeKey tokenInfo = withDashboardDbFlowHandlerAPI . DS2S.revokeKey tokenInfo

setAllowedIps :: DashboardLoginFlow r => TokenInfo -> Id DS2SC.S2sClient -> DS2S.SetAllowedIpsReq -> FlowHandlerR r APISuccess
setAllowedIps tokenInfo clientId = withDashboardDbFlowHandlerAPI . DS2S.setAllowedIps tokenInfo clientId

setClientEnabled :: DashboardLoginFlow r => TokenInfo -> Id DS2SC.S2sClient -> DS2S.SetEnabledReq -> FlowHandlerR r APISuccess
setClientEnabled tokenInfo clientId = withDashboardDbFlowHandlerAPI . DS2S.setClientEnabled tokenInfo clientId

listClients :: DashboardLoginFlow r => TokenInfo -> FlowHandlerR r DS2S.ListClientsRes
listClients = withDashboardDbFlowHandlerAPI . DS2S.listClients

listKeys :: DashboardLoginFlow r => TokenInfo -> Id DS2SC.S2sClient -> FlowHandlerR r DS2S.ListKeysRes
listKeys tokenInfo = withDashboardDbFlowHandlerAPI . DS2S.listKeys tokenInfo
