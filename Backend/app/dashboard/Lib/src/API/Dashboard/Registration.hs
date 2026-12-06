{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.Dashboard.Registration where

import qualified Domain.Action.Dashboard.ForgotPassword as DForgot
import qualified Domain.Action.Dashboard.Registration as DReg
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess)
import Kernel.Utils.Common
import Servant
import Tools.Auth.Dashboard
import Tools.Auth.DashboardLoginFlow (DashboardLoginFlow, withDashboardDbFlowHandlerAPI)

type API =
  "user"
    :> ( "login"
           :> ReqBody '[JSON] DReg.LoginReq
           :> Post '[JSON] DReg.LoginRes
           :<|> "logout"
             :> DashboardAuth 'DASHBOARD_USER
             :> Post '[JSON] DReg.LogoutRes
           :<|> "logoutAllMerchants"
             :> DashboardAuth 'DASHBOARD_USER
             :> Post '[JSON] DReg.LogoutRes
           :<|> "initiate2FaSetup"
             :> ReqBody '[JSON] DReg.Initiate2FASetupReq
             :> Post '[JSON] DReg.Initiate2FASetupRes
           :<|> "verify2FaSetup"
             :> ReqBody '[JSON] DReg.Verify2FASetupReq
             :> Post '[JSON] DReg.Enable2FARes
           :<|> "twoFaStatus"
             :> DashboardAuth 'DASHBOARD_USER
             :> Get '[JSON] DReg.TwoFaStatusRes
           :<|> "twoFaAdminReset"
             :> DashboardAuth 'DASHBOARD_USER
             :> ReqBody '[JSON] DReg.TwoFaAdminResetReq
             :> Post '[JSON] DReg.TwoFaAdminResetRes
           -- SUPER_ADMIN only (checked in the handler; DashboardAuth has no tier for it).
           :<|> "twoFaMode"
             :> DashboardAuth 'DASHBOARD_ADMIN
             :> ReqBody '[JSON] DReg.TwoFaModeReq
             :> Post '[JSON] APISuccess
           :<|> "switchMerchant"
             :> DashboardAuth 'DASHBOARD_USER
             :> ReqBody '[JSON] DReg.SwitchMerchantReq
             :> Post '[JSON] DReg.LoginRes
           :<|> "switchMerchantAndCity"
             :> DashboardAuth 'DASHBOARD_USER
             :> ReqBody '[JSON] DReg.SwitchMerchantAndCityReq
             :> Post '[JSON] DReg.LoginRes
           -- No login: the user forgot their password. Same answer for every email.
           :<|> "forgotPassword"
             :> ReqBody '[JSON] DForgot.ForgotPasswordReq
             :> Post '[JSON] DForgot.ForgotPasswordRes
           -- No login: the one-time token from the emailed link proves who the user is.
           :<|> "resetPassword"
             :> ReqBody '[JSON] DForgot.ResetPasswordReq
             :> Post '[JSON] APISuccess
       )

handler :: DashboardLoginFlow r => FlowServerR r API
handler =
  login
    :<|> logout
    :<|> logoutAllMerchants
    :<|> initiate2FASetup
    :<|> verify2FASetup
    :<|> twoFaStatus
    :<|> twoFaAdminReset
    :<|> setTwoFaMode
    :<|> switchMerchant
    :<|> switchMerchantAndCity
    :<|> forgotPassword
    :<|> resetPassword

login :: DashboardLoginFlow r => DReg.LoginReq -> FlowHandlerR r DReg.LoginRes
login = withDashboardDbFlowHandlerAPI . DReg.login

logout :: DashboardLoginFlow r => TokenInfo -> FlowHandlerR r DReg.LogoutRes
logout = withDashboardDbFlowHandlerAPI . DReg.logout

logoutAllMerchants :: DashboardLoginFlow r => TokenInfo -> FlowHandlerR r DReg.LogoutRes
logoutAllMerchants = withDashboardDbFlowHandlerAPI . DReg.logoutAllMerchants

initiate2FASetup :: DashboardLoginFlow r => DReg.Initiate2FASetupReq -> FlowHandlerR r DReg.Initiate2FASetupRes
initiate2FASetup = withDashboardDbFlowHandlerAPI . DReg.initiate2FASetup

verify2FASetup :: DashboardLoginFlow r => DReg.Verify2FASetupReq -> FlowHandlerR r DReg.Enable2FARes
verify2FASetup = withDashboardDbFlowHandlerAPI . DReg.verify2FASetup

twoFaStatus :: DashboardLoginFlow r => TokenInfo -> FlowHandlerR r DReg.TwoFaStatusRes
twoFaStatus = withDashboardDbFlowHandlerAPI . DReg.getTwoFaStatus

twoFaAdminReset :: DashboardLoginFlow r => TokenInfo -> DReg.TwoFaAdminResetReq -> FlowHandlerR r DReg.TwoFaAdminResetRes
twoFaAdminReset token = withDashboardDbFlowHandlerAPI . DReg.adminResetTwoFa token

setTwoFaMode :: DashboardLoginFlow r => TokenInfo -> DReg.TwoFaModeReq -> FlowHandlerR r APISuccess
setTwoFaMode token = withDashboardDbFlowHandlerAPI . DReg.setTwoFaMode token

switchMerchant :: DashboardLoginFlow r => TokenInfo -> DReg.SwitchMerchantReq -> FlowHandlerR r DReg.LoginRes
switchMerchant token = withDashboardDbFlowHandlerAPI . DReg.switchMerchant token

switchMerchantAndCity :: DashboardLoginFlow r => TokenInfo -> DReg.SwitchMerchantAndCityReq -> FlowHandlerR r DReg.LoginRes
switchMerchantAndCity token = withDashboardDbFlowHandlerAPI . DReg.switchMerchantAndCity token

forgotPassword :: DashboardLoginFlow r => DForgot.ForgotPasswordReq -> FlowHandlerR r DForgot.ForgotPasswordRes
forgotPassword = withDashboardDbFlowHandlerAPI . DForgot.forgotPassword

resetPassword :: DashboardLoginFlow r => DForgot.ResetPasswordReq -> FlowHandlerR r APISuccess
resetPassword = withDashboardDbFlowHandlerAPI . DForgot.resetPassword
