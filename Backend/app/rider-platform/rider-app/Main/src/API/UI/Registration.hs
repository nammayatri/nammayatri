{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.Registration
  ( DRegistration.AuthReq (..),
    DRegistration.AuthRes (..),
    DRegistration.ResendAuthRes,
    DRegistration.AuthVerifyReq (..),
    DRegistration.AuthVerifyRes (..),
    DRegistration.PasswordAuthReq (..),
    DRegistration.GetTokenReq (..),
    DRegistration.TempCodeRes (..),
    DRegistration.CustomerSignatureRes (..),
    DRegistration.SendBusinessEmailVerificationReq (..),
    DRegistration.SendBusinessEmailVerificationRes (..),
    DRegistration.VerifyBusinessEmailReq (..),
    DRegistration.VerifyBusinessEmailRes (..),
    HTMLResponse (..),
    API,
    handler,
  )
where

import AppAttestation.API (WithAttestationHeaders, mkAttestationHeaders)
import qualified AppAttestation.Challenge as Attestation
import qualified AppAttestation.KeyRegistry as Attestation
import AppAttestation.Types (AttestationHeaders)
import qualified Data.ByteString.Lazy as BS
import Data.OpenApi (NamedSchema (..), ToSchema (..), binarySchema)
import qualified Data.Text.Encoding as TE
import qualified Domain.Action.UI.ParkingVendorWebhook as DParkingVendor
import qualified Domain.Action.UI.Registration as DRegistration
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.Person as SP
import qualified Domain.Types.RegistrationToken as SR
import qualified Domain.Types.RegistrationToken as SRT
import Environment
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Types.Version
import Kernel.Utils.Common
import Kernel.Utils.Servant.HTML
import Servant hiding (throwError)
import Storage.Beam.SystemConfigs ()
import qualified Storage.Queries.Person as Person
import Tools.Auth (TokenAuth)
import Tools.Error
import Tools.FlowHandling (withFlowHandlerAPIPersonId)
import Tools.SignatureAuth (SignatureAuth, SignatureAuthResult (..))
import Tools.SignatureResponseBody (SignedResponse)

-- Newtype wrapper for HTML responses to support OpenAPI schema generation
newtype HTMLResponse = HTMLResponse BS.ByteString
  deriving (Show)

instance ToSchema HTMLResponse where
  declareNamedSchema _ = pure $ NamedSchema (Just "HTMLResponse") binarySchema

instance MimeRender HTML HTMLResponse where
  mimeRender _ (HTMLResponse bs) = bs

instance MimeUnrender HTML HTMLResponse where
  mimeUnrender _ bs = Right (HTMLResponse bs)

type AttestationHeadersHandler res = Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> FlowHandler res

withAttestationHeaders :: (AttestationHeaders -> FlowHandler res) -> AttestationHeadersHandler res
withAttestationHeaders continueWith platform challengeId token keyId assertion clientError captchaToken =
  continueWith $ mkAttestationHeaders platform challengeId token keyId assertion clientError captchaToken

---- Registration Flow ------
type API =
  "auth"
    :> ( ReqBody '[JSON] DRegistration.AuthReq
           :> Header "x-bundle-version" Version
           :> Header "x-client-version" Version
           :> Header "x-config-version" Version
           :> Header "x-rn-version" Text
           :> Header "x-device" Text
           :> Header "x-forwarded-for" Text
           :> Header "x-sender-hash" Text
           :> WithAttestationHeaders (Post '[JSON] DRegistration.AuthRes)
           :<|> "attestation"
             :> ( "challenge"
                    :> Header "x-forwarded-for" Text
                    :> Get '[JSON] Attestation.Challenge
                    :<|> "ios"
                      :> "key"
                      :> Header "x-forwarded-for" Text
                      :> ReqBody '[JSON] Attestation.RegisterKeyReq
                      :> Post '[JSON] Attestation.RegisterKeyRes
                )
           :<|> "signature"
             :> SignatureAuth DRegistration.AuthReq "x-sdk-authorization"
             :> Header "x-bundle-version" Version
             :> Header "x-client-version" Version
             :> Header "x-config-version" Version
             :> Header "x-rn-version" Text
             :> Header "x-device" Text
             :> Post '[JSON] DRegistration.AuthRes
           :<|> "password"
             :> ReqBody '[JSON] DRegistration.PasswordAuthReq
             :> Post '[JSON] DRegistration.AuthRes
           :<|> "get-token"
             :> ReqBody '[JSON] DRegistration.GetTokenReq
             :> Post '[JSON] DRegistration.AuthRes
           :<|> "business-email"
             :> ( "send-verification"
                    :> TokenAuth
                    :> Post '[JSON] APISuccess
                    :<|> "verify"
                      :> ( TokenAuth
                             :> ReqBody '[JSON] DRegistration.VerifyBusinessEmailReq
                             :> Post '[JSON] DRegistration.VerifyBusinessEmailRes
                         )
                    :<|> "verify-redirect"
                      :> QueryParam' '[Required, Strict] "token" Text
                      :> Get '[HTML] HTMLResponse
                    :<|> "resend"
                      :> TokenAuth
                      :> Post '[JSON] APISuccess
                )
           :<|> Capture "authId" (Id SRT.RegistrationToken)
             :> "verify"
             :> ReqBody '[JSON] DRegistration.AuthVerifyReq
             :> Header "x-package" Text
             :> Header "x-forwarded-for" Text
             :> Post '[JSON] DRegistration.AuthVerifyRes
           :<|> "otp"
             :> Capture "authId" (Id SRT.RegistrationToken)
             :> Header "x-sender-hash" Text
             :> Header "x-forwarded-for" Text
             :> WithAttestationHeaders ("resend" :> Post '[JSON] DRegistration.ResendAuthRes)
           :<|> "generate-temp-app-code"
             :> TokenAuth
             :> Post '[JSON] DRegistration.TempCodeRes
           :<|> "makeSignature"
             :> TokenAuth
             :> QueryParam "vendorId" Text
             :> QueryParam "vendorBookingId" Text
             :> Post '[JSON] (SignedResponse DRegistration.CustomerSignatureRes)
           :<|> "logout"
             :> TokenAuth
             :> Post '[JSON] APISuccess
       )

handler :: FlowServer API
handler =
  auth
    :<|> (attestationChallenge :<|> registerAppAttestKey)
    :<|> signatureAuth
    :<|> passwordBasedAuth
    :<|> getToken
    :<|> (sendBusinessEmailVerification :<|> verifyBusinessEmailWithAuth :<|> verifyBusinessEmailRedirect :<|> resendBusinessEmailVerification)
    :<|> verify
    :<|> resend
    :<|> generateTempAppCode
    :<|> makeSignature
    :<|> logout

auth :: DRegistration.AuthReq -> Maybe Version -> Maybe Version -> Maybe Version -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> AttestationHeadersHandler DRegistration.AuthRes
auth req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice mbXForwardedFor mbSenderHash =
  withAttestationHeaders $
    withFlowHandlerAPI . DRegistration.auth req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice mbXForwardedFor mbSenderHash Nothing . Just

attestationChallenge :: Maybe Text -> FlowHandler Attestation.Challenge
attestationChallenge mbXForwardedFor = withFlowHandlerAPI $ DRegistration.extractClientIP mbXForwardedFor >>= Attestation.createChallenge

registerAppAttestKey :: Maybe Text -> Attestation.RegisterKeyReq -> FlowHandler Attestation.RegisterKeyRes
registerAppAttestKey mbXForwardedFor = withFlowHandlerAPI . DRegistration.registerAppAttestKey mbXForwardedFor

signatureAuth :: SignatureAuthResult DRegistration.AuthReq -> Maybe Version -> Maybe Version -> Maybe Version -> Maybe Text -> Maybe Text -> FlowHandler DRegistration.AuthRes
signatureAuth (SignatureAuthResult req _) mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion =
  withFlowHandlerAPI . DRegistration.signatureAuth req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion

verify :: Id SR.RegistrationToken -> DRegistration.AuthVerifyReq -> Maybe Text -> Maybe Text -> FlowHandler DRegistration.AuthVerifyRes
verify tokenId req mbClientId mbXForwardedFor = withFlowHandlerAPI $ DRegistration.verify tokenId req mbClientId mbXForwardedFor

passwordBasedAuth :: DRegistration.PasswordAuthReq -> FlowHandler DRegistration.AuthRes
passwordBasedAuth req = withFlowHandlerAPI $ DRegistration.passwordBasedAuth req

getToken :: DRegistration.GetTokenReq -> FlowHandler DRegistration.AuthRes
getToken req = withFlowHandlerAPI $ DRegistration.getToken req

resend :: Id SR.RegistrationToken -> Maybe Text -> Maybe Text -> AttestationHeadersHandler DRegistration.ResendAuthRes
resend tokenId mbSenderHash mbXForwardedFor =
  withAttestationHeaders $
    withFlowHandlerAPI . DRegistration.resend tokenId mbSenderHash mbXForwardedFor . Just

generateTempAppCode :: (Id SP.Person, Id Merchant.Merchant) -> FlowHandler DRegistration.TempCodeRes
generateTempAppCode (perosnId, _) = withFlowHandlerAPIPersonId perosnId . withPersonIdLogTag perosnId $ DRegistration.generateTempAppCode perosnId

-- | With a vendor booking id, the signed data also carries that booking, for the vendor's page to extend it.
makeSignature :: (Id SP.Person, Id Merchant.Merchant) -> Maybe Text -> Maybe Text -> FlowHandler (SignedResponse DRegistration.CustomerSignatureRes)
makeSignature (personId, merchantId) mbVendorId mbVendorBookingId = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ do
  mbExtend <- forM mbVendorBookingId $ \vendorBookingId -> do
    vendorId <- mbVendorId & fromMaybeM (InvalidRequest "vendorId is required with vendorBookingId")
    DParkingVendor.extensionContextOf personId vendorId vendorBookingId
  DRegistration.makeSignature personId merchantId mbExtend

logout :: (Id SP.Person, Id Merchant.Merchant) -> FlowHandler APISuccess
logout (personId, _) = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DRegistration.logout personId

sendBusinessEmailVerification :: (Id SP.Person, Id Merchant.Merchant) -> FlowHandler APISuccess
sendBusinessEmailVerification (personId, merchantId) = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let merchantOperatingCityId = person.merchantOperatingCityId
  DRegistration.sendBusinessEmailVerification personId merchantId merchantOperatingCityId

-- Verify business email without auth (for magic link from email)
_verifyBusinessEmailWithoutAuth :: DRegistration.VerifyBusinessEmailReq -> FlowHandler DRegistration.VerifyBusinessEmailRes
_verifyBusinessEmailWithoutAuth req = withFlowHandlerAPI $ DRegistration.verifyBusinessEmail Nothing req

-- Verify business email with auth (for OTP entered in app)
verifyBusinessEmailWithAuth :: (Id SP.Person, Id Merchant.Merchant) -> DRegistration.VerifyBusinessEmailReq -> FlowHandler DRegistration.VerifyBusinessEmailRes
verifyBusinessEmailWithAuth (personId, _) req = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DRegistration.verifyBusinessEmail (Just personId) req

-- Verify business email via magic link redirect (GET endpoint)
verifyBusinessEmailRedirect :: Text -> FlowHandler HTMLResponse
verifyBusinessEmailRedirect token = withFlowHandlerAPI $ do
  -- Create the verification request with the token
  let verifyReq = DRegistration.VerifyBusinessEmailReq {token = Just token, otp = Nothing}

  -- Call the verification logic
  result <- DRegistration.verifyBusinessEmail Nothing verifyReq

  -- Return HTML response based on success/failure
  if DRegistration.verified result
    then return $ HTMLResponse $ BS.fromStrict $ TE.encodeUtf8 successHtml
    else return $ HTMLResponse $ BS.fromStrict $ TE.encodeUtf8 errorHtml
  where
    successHtml =
      "<!DOCTYPE html>\
      \<html>\
      \<head><title>Email Verified</title></head>\
      \<body style='font-family: Arial; text-align: center; padding: 50px;'>\
      \<h1 style='color: green;'>✓ Email Verified Successfully!</h1>\
      \<p>Your business email has been verified.</p>\
      \<p>You can now close this window and return to the app.</p>\
      \</body>\
      \</html>"

    errorHtml =
      "<!DOCTYPE html>\
      \<html>\
      \<head><title>Verification Failed</title></head>\
      \<body style='font-family: Arial; text-align: center; padding: 50px;'>\
      \<h1 style='color: red;'>✗ Verification Failed</h1>\
      \<p>The verification link is invalid or has expired.</p>\
      \<p>Please request a new verification email from the app.</p>\
      \</body>\
      \</html>"

-- Resend business email verification OTP
resendBusinessEmailVerification :: (Id SP.Person, Id Merchant.Merchant) -> FlowHandler APISuccess
resendBusinessEmailVerification (personId, merchantId) = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let merchantOperatingCityId = person.merchantOperatingCityId
  DRegistration.resendBusinessEmailVerification personId merchantId merchantOperatingCityId
