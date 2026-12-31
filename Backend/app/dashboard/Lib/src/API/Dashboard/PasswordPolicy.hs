module API.Dashboard.PasswordPolicy where

import qualified Domain.Action.Dashboard.PasswordPolicy as DPolicy
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.PasswordPolicy as DPP
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common (FlowHandlerR, FlowServerR)
import Servant
import Tools.Auth.Dashboard
import Tools.Auth.DashboardLoginFlow (DashboardLoginFlow, withDashboardDbFlowHandlerAPI)

type API =
  "admin"
    :> "merchant"
    :> ( DashboardAuth 'DASHBOARD_ADMIN
           :> Capture "merchantId" (Id DMerchant.Merchant)
           :> "passwordPolicy"
           :> Get '[JSON] (Maybe DPP.PasswordPolicy)
           :<|> DashboardAuth 'DASHBOARD_ADMIN
             :> Capture "merchantId" (Id DMerchant.Merchant)
             :> "passwordPolicy"
             :> ReqBody '[JSON] DPP.PasswordPolicy
             :> Put '[JSON] APISuccess
       )

handler :: DashboardLoginFlow r => FlowServerR r API
handler = getPasswordPolicy :<|> upsertPasswordPolicy

getPasswordPolicy :: DashboardLoginFlow r => TokenInfo -> Id DMerchant.Merchant -> FlowHandlerR r (Maybe DPP.PasswordPolicy)
getPasswordPolicy tokenInfo = withDashboardDbFlowHandlerAPI . DPolicy.getMerchantPasswordPolicy tokenInfo

upsertPasswordPolicy :: DashboardLoginFlow r => TokenInfo -> Id DMerchant.Merchant -> DPP.PasswordPolicy -> FlowHandlerR r APISuccess
upsertPasswordPolicy tokenInfo merchantId = withDashboardDbFlowHandlerAPI . DPolicy.upsertMerchantPasswordPolicy tokenInfo merchantId
