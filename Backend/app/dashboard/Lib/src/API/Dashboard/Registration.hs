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
import qualified Domain.Action.Dashboard.Passkey as DPasskey
import qualified Domain.Action.Dashboard.Registration as DReg
import qualified Domain.Types.PasskeyCredential as DPKC
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess)
import Kernel.Types.Id (Id)
import Kernel.Utils.Common
import Servant
import Tools.Auth.Dashboard
import Tools.Auth.DashboardLoginFlow (DashboardLoginFlow, withDashboardDbFlowHandlerAPI)
import Tools.Servant.DeviceHeaders (DeviceHandler, WithDeviceHeaders, withLoginDevice)

type API =
  "user"
    :> ( "login"
           :> WithDeviceHeaders
                ( ReqBody '[JSON] DReg.LoginReq
                    :> Post '[JSON] DReg.LoginRes
                )
           :<|> "logout"
             :> DashboardAuth 'DASHBOARD_USER
             :> QueryParam "logoutFromAllDevices" Bool
             :> Post '[JSON] DReg.LogoutRes
           :<|> "logoutAllMerchants"
             :> DashboardAuth 'DASHBOARD_USER
             :> Post '[JSON] DReg.LogoutRes
           :<|> "otherSessions"
             :> DashboardAuth 'DASHBOARD_USER
             :> Get '[JSON] DReg.OtherSessionsRes
           :<|> "logoutOtherSessions"
             :> DashboardAuth 'DASHBOARD_USER
             :> ReqBody '[JSON] DReg.LogoutOtherSessionsReq
             :> Post '[JSON] DReg.LogoutSessionsRes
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
             :> WithDeviceHeaders
                  ( ReqBody '[JSON] DReg.SwitchMerchantReq
                      :> Post '[JSON] DReg.LoginRes
                  )
           :<|> "switchMerchantAndCity"
             :> DashboardAuth 'DASHBOARD_USER
             :> WithDeviceHeaders
                  ( ReqBody '[JSON] DReg.SwitchMerchantAndCityReq
                      :> Post '[JSON] DReg.LoginRes
                  )
           -- No login: the user forgot their password. Same answer for every email.
           :<|> "forgotPassword"
             :> ReqBody '[JSON] DForgot.ForgotPasswordReq
             :> Post '[JSON] DForgot.ForgotPasswordRes
           -- No login: the one-time token from the emailed link proves who the user is.
           :<|> "resetPassword"
             :> ReqBody '[JSON] DForgot.ResetPasswordReq
             :> Post '[JSON] APISuccess
           -- Passkey (WebAuthn). register/* are logged-in enrolment; login/* are the
           -- usernameless sign-in ceremony. Options return / verify consume opaque
           -- webauthn-json payloads (DPasskey.RawJSON).
           :<|> "passkey"
             :> ( "register"
                    :> ( "options"
                           :> DashboardAuth 'DASHBOARD_USER
                           :> Post '[JSON] DPasskey.RawJSON
                           :<|> "verify"
                             :> DashboardAuth 'DASHBOARD_USER
                             :> ReqBody '[JSON] DPasskey.RawJSON
                             :> Post '[JSON] APISuccess
                       )
                    :<|> "login"
                      :> ( "options"
                             :> Post '[JSON] DPasskey.RawJSON
                             :<|> "verify"
                               :> WithDeviceHeaders
                                    ( ReqBody '[JSON] DPasskey.RawJSON
                                        :> Post '[JSON] DReg.LoginRes
                                    )
                         )
                    -- Authed "manage devices": the signed-in user's own enrolled passkeys.
                    :<|> "list"
                      :> DashboardAuth 'DASHBOARD_USER
                      :> Get '[JSON] [DPasskey.PasskeyInfo]
                    :<|> "delete"
                      :> DashboardAuth 'DASHBOARD_USER
                      :> Capture "passkeyId" (Id DPKC.PasskeyCredential)
                      :> Delete '[JSON] APISuccess
                )
           -- The fleets this session works on (fleet scope). The session is the token the request came with.
           :<|> "switchScope"
             :> DashboardAuth 'DASHBOARD_USER
             :> ReqBody '[JSON] DReg.SwitchScopeReq
             :> Post '[JSON] DReg.SwitchScopeRes
       )

handler :: DashboardLoginFlow r => FlowServerR r API
handler =
  login
    :<|> logout
    :<|> logoutAllMerchants
    :<|> otherSessions
    :<|> logoutOtherSessions
    :<|> initiate2FASetup
    :<|> verify2FASetup
    :<|> twoFaStatus
    :<|> twoFaAdminReset
    :<|> setTwoFaMode
    :<|> switchMerchant
    :<|> switchMerchantAndCity
    :<|> forgotPassword
    :<|> resetPassword
    :<|> ( (passkeyRegisterOptions :<|> passkeyRegisterVerify)
             :<|> (passkeyLoginOptions :<|> passkeyLoginVerify)
             :<|> passkeyList
             :<|> passkeyDelete
         )
    :<|> switchScope

login :: DashboardLoginFlow r => DeviceHandler (DReg.LoginReq -> FlowHandlerR r DReg.LoginRes)
login = withLoginDevice $ \getDevice req -> withDashboardDbFlowHandlerAPI $ getDevice >>= \device -> DReg.login device req

logout :: DashboardLoginFlow r => TokenInfo -> Maybe Bool -> FlowHandlerR r DReg.LogoutRes
logout tokenInfo = withDashboardDbFlowHandlerAPI . DReg.logout tokenInfo

logoutAllMerchants :: DashboardLoginFlow r => TokenInfo -> FlowHandlerR r DReg.LogoutRes
logoutAllMerchants = withDashboardDbFlowHandlerAPI . DReg.logoutAllMerchants

otherSessions :: DashboardLoginFlow r => TokenInfo -> FlowHandlerR r DReg.OtherSessionsRes
otherSessions = withDashboardDbFlowHandlerAPI . DReg.listOtherSessions

logoutOtherSessions :: DashboardLoginFlow r => TokenInfo -> DReg.LogoutOtherSessionsReq -> FlowHandlerR r DReg.LogoutSessionsRes
logoutOtherSessions tokenInfo = withDashboardDbFlowHandlerAPI . DReg.logoutOtherSessions tokenInfo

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

switchMerchant :: DashboardLoginFlow r => TokenInfo -> DeviceHandler (DReg.SwitchMerchantReq -> FlowHandlerR r DReg.LoginRes)
switchMerchant token = withLoginDevice $ \getDevice req -> withDashboardDbFlowHandlerAPI $ getDevice >>= \device -> DReg.switchMerchant device token req

switchMerchantAndCity :: DashboardLoginFlow r => TokenInfo -> DeviceHandler (DReg.SwitchMerchantAndCityReq -> FlowHandlerR r DReg.LoginRes)
switchMerchantAndCity token = withLoginDevice $ \getDevice req -> withDashboardDbFlowHandlerAPI $ getDevice >>= \device -> DReg.switchMerchantAndCity device token req

switchScope :: DashboardLoginFlow r => TokenInfo -> DReg.SwitchScopeReq -> FlowHandlerR r DReg.SwitchScopeRes
switchScope token = withDashboardDbFlowHandlerAPI . DReg.switchScope token

forgotPassword :: DashboardLoginFlow r => DForgot.ForgotPasswordReq -> FlowHandlerR r DForgot.ForgotPasswordRes
forgotPassword = withDashboardDbFlowHandlerAPI . DForgot.forgotPassword

resetPassword :: DashboardLoginFlow r => DForgot.ResetPasswordReq -> FlowHandlerR r APISuccess
resetPassword = withDashboardDbFlowHandlerAPI . DForgot.resetPassword

passkeyRegisterOptions :: DashboardLoginFlow r => TokenInfo -> FlowHandlerR r DPasskey.RawJSON
passkeyRegisterOptions = withDashboardDbFlowHandlerAPI . DPasskey.passkeyRegisterOptions

passkeyRegisterVerify :: DashboardLoginFlow r => TokenInfo -> DPasskey.RawJSON -> FlowHandlerR r APISuccess
passkeyRegisterVerify token = withDashboardDbFlowHandlerAPI . DPasskey.passkeyRegisterVerify token

passkeyLoginOptions :: DashboardLoginFlow r => FlowHandlerR r DPasskey.RawJSON
passkeyLoginOptions = withDashboardDbFlowHandlerAPI DPasskey.passkeyLoginOptions

passkeyLoginVerify :: DashboardLoginFlow r => DeviceHandler (DPasskey.RawJSON -> FlowHandlerR r DReg.LoginRes)
passkeyLoginVerify = withLoginDevice $ \getDevice req -> withDashboardDbFlowHandlerAPI $ getDevice >>= \device -> DPasskey.passkeyLoginVerify device req

passkeyList :: DashboardLoginFlow r => TokenInfo -> FlowHandlerR r [DPasskey.PasskeyInfo]
passkeyList = withDashboardDbFlowHandlerAPI . DPasskey.passkeyList

passkeyDelete :: DashboardLoginFlow r => TokenInfo -> Id DPKC.PasskeyCredential -> FlowHandlerR r APISuccess
passkeyDelete token = withDashboardDbFlowHandlerAPI . DPasskey.passkeyDelete token
