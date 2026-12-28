{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE PackageImports #-}

-- | Passkey (WebAuthn / FIDO2) ceremonies for dashboard login, built on the
-- @webauthn@ library. Two ceremonies, each a server-issued challenge followed by
-- a client assertion the server verifies:
--
--   * Registration (enrolment): the logged-in user adds a passkey. Verified
--     credentials go into the passkey_credential table. This is purely additive --
--     the person keeps their existing two_fa_mode (AUTHENTICATOR_APP / MOBILE_OTP);
--     a passkey is an optional alternative at login, never a forced replacement.
--   * Authentication (login): usernameless -- the authenticator returns a
--     discoverable credential, which we look up by its globally-unique id, so no
--     email/password is needed. On success we mint the same session token the
--     password login issues (reusing 'DReg.resolvePrimaryMerchantCity' +
--     'DReg.generateLoginResWithoutOtp').
--
-- Per-ceremony challenges live in Redis (not the DB), mirroring the existing
-- MOBILE_OTP flow. The relying-party id and allowed origins are derived from the
-- @controlCentreUrl@ dhall value (see 'passkeyRpConfig'), so they track the real
-- dashboard URL per deployment (integ / prod / EU) without a separate code change.
module Domain.Action.Dashboard.Passkey
  ( RawJSON (..),
    PasskeyInfo (..),
    passkeyRegisterOptions,
    passkeyRegisterVerify,
    passkeyLoginOptions,
    passkeyLoginVerify,
    passkeyList,
    passkeyDelete,
  )
where

import "crypton" Crypto.Hash (hash)
import qualified Crypto.WebAuthn as WA
import qualified Crypto.WebAuthn.Cose.SignAlg as Cose
import qualified Data.Aeson as A
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import qualified Data.ByteString as BS
import qualified Data.Hourglass as HG
import qualified Data.List.NonEmpty as NE
import Data.OpenApi (NamedSchema (..), ToSchema (declareNamedSchema))
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Validation (toEither)
import qualified Domain.Action.Dashboard.Registration as DReg
import qualified Domain.Types.LoginDevice as DLD
import qualified Domain.Types.PasskeyCredential as DPK
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.BeamFlow (BeamFlow)
import qualified Storage.Queries.PasskeyCredential as QPK
import qualified Storage.Queries.Person as QP
import Tools.Auth.Common (AuthFlow)
import Tools.Auth.Dashboard (TokenInfo (..))

-- | Opaque JSON passthrough for the webauthn-json wire payloads (creation /
-- request options going out, credential assertions coming in). We keep them as
-- raw 'A.Value' and let the @webauthn@ library's own encoders/decoders own the
-- exact shape, rather than re-modelling PublicKeyCredential in Haskell.
newtype RawJSON = RawJSON A.Value
  deriving newtype (Show, ToJSON, FromJSON)

instance ToSchema RawJSON where
  declareNamedSchema _ = pure $ NamedSchema (Just "PasskeyJSON") mempty

-- | Body of the login-verify call: the opaque assertion plus the requestId that
-- ties it back to the Redis-stored challenge from 'passkeyLoginOptions'.
data LoginVerifyBody = LoginVerifyBody
  { requestId :: Text,
    credential :: A.Value
  }
  deriving (Generic, FromJSON)

-- Ceremony tuning -----------------------------------------------------------

-- | Signature algorithms we accept, most-preferred first: ES256 (the near-universal
-- platform-authenticator default), then RS256 and EdDSA.
pubKeyCredParams :: [WA.CredentialParameters]
pubKeyCredParams =
  mkParam <$> [Cose.CoseAlgorithmES256, Cose.CoseAlgorithmRS256, Cose.CoseAlgorithmEdDSA]
  where
    mkParam alg = WA.CredentialParameters {WA.cpTyp = WA.CredentialTypePublicKey, WA.cpAlg = alg}

passkeyChallengeTTLSecs :: Int
passkeyChallengeTTLSecs = 300

passkeyTimeout :: WA.Timeout
passkeyTimeout = WA.Timeout 120000

makeRegChallengeKey :: Id DP.Person -> Text
makeRegChallengeKey personId = "Dashboard:2FA:Passkey:Reg:" <> personId.getId

makeLoginChallengeKey :: Text -> Text
makeLoginChallengeKey requestId = "Dashboard:2FA:Passkey:Login:" <> requestId

-- base64url helpers for the raw credential-id / public-key bytes we persist ---

b64uEncode :: BS.ByteString -> Text
b64uEncode bs = TE.decodeUtf8 (convertToBase Base64URLUnpadded bs)

b64uDecode :: Text -> Either String BS.ByteString
b64uDecode t = convertFromBase Base64URLUnpadded (TE.encodeUtf8 t)

-- | base64url-decode or reject the request with a fixed message (the decode error is never leaked).
decodeB64uOrThrow :: MonadFlow m => Text -> Text -> m BS.ByteString
decodeB64uOrThrow errMsg = either (const . throwError $ InvalidRequest errMsg) pure . b64uDecode

-- | Parse a JSON value into @a@ or reject the request, appending aeson's error to @errPrefix@. The
-- result type (and so the FromJSON instance) is fixed by how the caller uses the value.
fromJSONOrThrow :: (MonadFlow m, A.FromJSON a) => Text -> A.Value -> m a
fromJSONOrThrow errPrefix value = case A.fromJSON value of
  A.Success a -> pure a
  A.Error e -> throwError $ InvalidRequest (errPrefix <> T.pack e)

-- WebAuthn plumbing ---------------------------------------------------------

rpIdHashFromText :: Text -> WA.RpIdHash
rpIdHashFromText = WA.RpIdHash . hash . TE.encodeUtf8

-- | Resolve the WebAuthn relying-party id + allowed origin from @controlCentreUrl@ (the dashboard
-- frontend base URL already configured in dhall, e.g. "http://localhost:5173"). The allowed origin
-- IS that URL's scheme+authority; the rpId is its host (no scheme/port). One source of truth,
-- already set per-environment — so the passkey config can't drift from the real control-centre URL.
-- Falls back to the local Vite dev server when unset.
passkeyRpConfig ::
  (MonadFlow m, HasFlowEnv m r '["controlCentreUrl" ::: Maybe Text]) =>
  m (Text, NE.NonEmpty WA.Origin)
passkeyRpConfig = do
  url <- fromMaybe "http://localhost:5173" <$> asks (.controlCentreUrl)
  let u = T.dropWhileEnd (== '/') url
      (scheme, afterScheme) = case T.breakOn "://" u of
        (s, r) | not (T.null r) -> (s, T.drop 3 r)
        _ -> ("https", u)
      authority = T.takeWhile (/= '/') afterScheme
      host = T.takeWhile (/= ':') authority
  pure (host, NE.singleton (WA.Origin (scheme <> "://" <> authority)))

-- | A stable per-person WebAuthn user handle. We use the (opaque, non-PII) person
-- id rather than storing a separate random handle; it is reconstructed identically
-- at authentication time.
userHandleFor :: Id DP.Person -> WA.UserHandle
userHandleFor personId = WA.UserHandle (TE.encodeUtf8 personId.getId)

-- | Current time as an hourglass 'DateTime'. Only consulted for attestation
-- certificate validity; with AttestationConveyancePreferenceNone there is no chain,
-- but the verifier still takes it.
hourglassNow :: MonadFlow m => m HG.DateTime
hourglassNow = do
  posix <- liftIO getPOSIXTime
  pure $ HG.timeConvert (HG.Elapsed (HG.Seconds (round posix)))

fromWATransport :: WA.AuthenticatorTransport -> Maybe DPK.AuthenticatorTransport
fromWATransport WA.AuthenticatorTransportUSB = Just DPK.USB
fromWATransport WA.AuthenticatorTransportNFC = Just DPK.NFC
fromWATransport WA.AuthenticatorTransportBLE = Just DPK.BLE
fromWATransport WA.AuthenticatorTransportInternal = Just DPK.INTERNAL
fromWATransport _ = Nothing

credentialDescriptorFor :: DPK.PasskeyCredential -> WA.CredentialDescriptor
credentialDescriptorFor cred =
  WA.CredentialDescriptor
    { WA.cdTyp = WA.CredentialTypePublicKey,
      WA.cdId = WA.CredentialId (either (const BS.empty) identity (b64uDecode (DPK.getCredentialId cred.credentialId))),
      WA.cdTransports = Nothing
    }

-- | Build the registration options. @user@ and @existing@ matter only when issuing the challenge:
-- corUser populates the account name the OS/browser passkey prompt shows, and corExcludeCredentials
-- stops the authenticator re-enrolling a credential the person already has. Registration
-- verification consults neither -- see 'mkRegistrationOptionsForVerify'.
mkRegistrationOptions :: Text -> WA.CredentialUserEntity -> [DPK.PasskeyCredential] -> WA.Challenge -> WA.CredentialOptions 'WA.Registration
mkRegistrationOptions rpId user existing challenge =
  WA.CredentialOptionsRegistration
    { WA.corRp = WA.CredentialRpEntity {WA.creId = Just (WA.RpId rpId), WA.creName = WA.RelyingPartyName rpId},
      WA.corUser = user,
      WA.corChallenge = challenge,
      WA.corPubKeyCredParams = pubKeyCredParams,
      WA.corTimeout = Just passkeyTimeout,
      WA.corExcludeCredentials = credentialDescriptorFor <$> existing,
      WA.corAuthenticatorSelection =
        Just
          WA.AuthenticatorSelectionCriteria
            { WA.ascAuthenticatorAttachment = Nothing,
              -- Required so the credential is discoverable, which is what makes the
              -- usernameless login ceremony below work.
              WA.ascResidentKey = WA.ResidentKeyRequirementRequired,
              WA.ascUserVerification = WA.UserVerificationRequirementPreferred
            },
      WA.corAttestation = WA.AttestationConveyancePreferenceNone,
      WA.corExtensions = Nothing
    }

-- | The account entity shown in the OS/browser passkey prompt at enrolment.
userEntityFor :: DP.Person -> WA.CredentialUserEntity
userEntityFor person =
  WA.CredentialUserEntity
    { WA.cueId = userHandleFor person.id,
      WA.cueDisplayName = WA.UserAccountDisplayName (person.firstName <> " " <> person.lastName),
      WA.cueName = WA.UserAccountName person.id.getId
    }

mkRegistrationOptionsForVerify :: Text -> WA.Challenge -> WA.CredentialOptions 'WA.Registration
mkRegistrationOptionsForVerify rpId = mkRegistrationOptions rpId placeholderUserEntity []

placeholderUserEntity :: WA.CredentialUserEntity
placeholderUserEntity =
  WA.CredentialUserEntity
    { WA.cueId = WA.UserHandle "",
      WA.cueDisplayName = WA.UserAccountDisplayName "",
      WA.cueName = WA.UserAccountName ""
    }

-- | Usernameless authentication options: empty allowCredentials lets the
-- authenticator offer any discoverable credential for this relying party.
mkAuthenticationOptions :: Text -> WA.Challenge -> WA.CredentialOptions 'WA.Authentication
mkAuthenticationOptions rpId challenge =
  WA.CredentialOptionsAuthentication
    { WA.coaChallenge = challenge,
      WA.coaTimeout = Just passkeyTimeout,
      WA.coaRpId = Just (WA.RpId rpId),
      WA.coaAllowCredentials = [],
      WA.coaUserVerification = WA.UserVerificationRequirementPreferred,
      WA.coaExtensions = Nothing
    }

-- Registration ceremony -----------------------------------------------------

type PasskeyEnv m r =
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    MonadFlow m,
    HasFlowEnv m r '["controlCentreUrl" ::: Maybe Text]
  )

passkeyRegisterOptions :: PasskeyEnv m r => TokenInfo -> m RawJSON
passkeyRegisterOptions tokenInfo = do
  let personId = tokenInfo.personId
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  (rpId, _) <- passkeyRpConfig
  challenge <- liftIO WA.generateChallenge
  Redis.setExp (makeRegChallengeKey personId) (b64uEncode (WA.unChallenge challenge)) passkeyChallengeTTLSecs
  existing <- QPK.findAllByPersonId personId
  let opts = mkRegistrationOptions rpId (userEntityFor person) existing challenge
  pure $ RawJSON $ A.toJSON $ WA.wjEncodeCredentialOptionsRegistration opts

passkeyRegisterVerify :: PasskeyEnv m r => TokenInfo -> RawJSON -> m APISuccess
passkeyRegisterVerify tokenInfo (RawJSON body) = do
  let personId = tokenInfo.personId
  (rpId, origins) <- passkeyRpConfig
  wjCred <- fromJSONOrThrow "Malformed passkey credential: " body
  cred <- either (throwError . InvalidRequest . ("Undecodable passkey credential: " <>)) pure (WA.wjDecodeCredentialRegistration wjCred)
  challengeB64 <- Redis.get (makeRegChallengeKey personId) >>= fromMaybeM (InvalidRequest "Passkey enrolment challenge expired; start again")
  challengeBytes <- decodeB64uOrThrow "Corrupt passkey challenge" challengeB64
  now <- hourglassNow
  let opts = mkRegistrationOptionsForVerify rpId (WA.Challenge challengeBytes)
  case toEither $ WA.verifyRegistrationResponse origins (rpIdHashFromText rpId) mempty now opts cred of
    Left errs -> throwError $ InvalidRequest ("Passkey registration failed: " <> T.pack (show errs))
    Right regResult -> do
      let entry = WA.rrEntry regResult
      Redis.del (makeRegChallengeKey personId)
      newId <- generateGUID
      createdAt <- getCurrentTime
      QPK.create
        DPK.PasskeyCredential
          { DPK.id = newId,
            DPK.personId = personId,
            DPK.credentialId = DPK.CredentialId (b64uEncode (WA.unCredentialId (WA.ceCredentialId entry))),
            DPK.publicKey = DPK.CredentialPublicKey (b64uEncode (WA.unPublicKeyBytes (WA.cePublicKeyBytes entry))),
            DPK.signCounter = WA.unSignatureCounter (WA.ceSignCounter entry),
            DPK.transports = mapMaybe fromWATransport (WA.ceTransports entry),
            DPK.deviceName = Nothing,
            DPK.aaguid = Nothing,
            DPK.createdAt = createdAt,
            DPK.lastUsedAt = Nothing
          }
      -- Additive: we do NOT change person.twoFaMode. The person keeps AUTHENTICATOR_APP / MOBILE_OTP
      -- as their default second factor; the enrolled passkey is simply offered as an alternative at
      -- login (the usernameless login ceremony below works for anyone with an enrolled credential,
      -- independent of their configured mode).
      pure Success

-- Authentication ceremony (usernameless) ------------------------------------

passkeyLoginOptions :: PasskeyEnv m r => m RawJSON
passkeyLoginOptions = do
  (rpId, _) <- passkeyRpConfig
  challenge <- liftIO WA.generateChallenge
  requestId <- generateGUIDText
  Redis.setExp (makeLoginChallengeKey requestId) (b64uEncode (WA.unChallenge challenge)) passkeyChallengeTTLSecs
  let opts = mkAuthenticationOptions rpId challenge
  pure $
    RawJSON $
      A.object
        [ "requestId" A..= requestId,
          "publicKey" A..= WA.wjEncodeCredentialOptionsAuthentication opts
        ]

passkeyLoginVerify ::
  ( PasskeyEnv m r,
    AuthFlow m r,
    EncFlow m r
  ) =>
  DLD.LoginDevice ->
  RawJSON ->
  m DReg.LoginRes
passkeyLoginVerify device (RawJSON body) = do
  (rpId, origins) <- passkeyRpConfig
  LoginVerifyBody {requestId, credential = credValue} <- fromJSONOrThrow "Malformed passkey request: " body
  wjCred <- fromJSONOrThrow "Malformed passkey assertion: " credValue
  cred <- either (throwError . InvalidRequest . ("Undecodable passkey assertion: " <>)) pure (WA.wjDecodeCredentialAuthentication wjCred)
  challengeB64 <- Redis.get (makeLoginChallengeKey requestId) >>= fromMaybeM (InvalidRequest "Passkey login challenge expired; start again")
  challengeBytes <- decodeB64uOrThrow "Corrupt passkey challenge" challengeB64
  let credIdText = b64uEncode (WA.unCredentialId (WA.cIdentifier cred))
  stored <- QPK.findByCredentialId (DPK.CredentialId credIdText) >>= fromMaybeM (InvalidRequest "Unknown passkey")
  pubKeyBytes <- decodeB64uOrThrow "Corrupt stored passkey" (DPK.getCredentialPublicKey stored.publicKey)
  storedCredIdBytes <- decodeB64uOrThrow "Corrupt stored passkey" (DPK.getCredentialId stored.credentialId)
  let entry =
        WA.CredentialEntry
          { WA.ceCredentialId = WA.CredentialId storedCredIdBytes,
            WA.ceUserHandle = userHandleFor stored.personId,
            WA.cePublicKeyBytes = WA.PublicKeyBytes pubKeyBytes,
            WA.ceSignCounter = WA.SignatureCounter stored.signCounter,
            WA.ceTransports = []
          }
      opts = mkAuthenticationOptions rpId (WA.Challenge challengeBytes)
  case toEither $ WA.verifyAuthenticationResponse origins (rpIdHashFromText rpId) (Just (userHandleFor stored.personId)) entry opts cred of
    Left errs -> throwError $ InvalidRequest ("Passkey authentication failed: " <> T.pack (show errs))
    Right authResult -> do
      Redis.del (makeLoginChallengeKey requestId)
      case WA.arSignatureCounterResult authResult of
        WA.SignatureCounterUpdated newCounter -> QPK.updateCounterAndLastUsed stored.id (WA.unSignatureCounter newCounter)
        WA.SignatureCounterZero -> QPK.updateCounterAndLastUsed stored.id stored.signCounter
        WA.SignatureCounterPotentiallyCloned -> throwError $ InvalidRequest "Passkey replay detected"
      person <- QP.findById stored.personId >>= fromMaybeM (PersonDoesNotExist stored.personId.getId)
      (merchant, city) <- DReg.resolvePrimaryMerchantCity person
      DReg.generateLoginResWithoutOtp (DReg.NewLogin DLD.PASSKEY) device person merchant city

-- Manage enrolled passkeys --------------------------------------------------

-- | Display-only summary of an enrolled passkey. Omits the public key (not needed client-side) but
-- DOES carry the WebAuthn credential id (a public, non-secret identifier): the profile UI replays it
-- through the WebAuthn Signal API on removal so the browser's passkey manager can prune the local
-- copy too. Otherwise the fields are what the user recognises a device by.
data PasskeyInfo = PasskeyInfo
  { id :: Id DPK.PasskeyCredential,
    credentialId :: DPK.CredentialId,
    deviceName :: Maybe Text,
    transports :: [DPK.AuthenticatorTransport],
    createdAt :: UTCTime,
    lastUsedAt :: Maybe UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

toPasskeyInfo :: DPK.PasskeyCredential -> PasskeyInfo
toPasskeyInfo cred =
  PasskeyInfo
    { id = cred.id,
      credentialId = cred.credentialId,
      deviceName = cred.deviceName,
      transports = cred.transports,
      createdAt = cred.createdAt,
      lastUsedAt = cred.lastUsedAt
    }

-- | The caller's own enrolled passkeys.
passkeyList :: PasskeyEnv m r => TokenInfo -> m [PasskeyInfo]
passkeyList tokenInfo = do
  creds <- QPK.findAllByPersonId tokenInfo.personId
  pure $ toPasskeyInfo <$> creds

-- | Revoke one of the caller's own passkeys. Resolving through the caller's own
-- credential list is what enforces ownership -- a passkey id that isn't theirs is
-- simply "Unknown passkey", never deletable.
passkeyDelete :: PasskeyEnv m r => TokenInfo -> Id DPK.PasskeyCredential -> m APISuccess
passkeyDelete tokenInfo pkId = do
  creds <- QPK.findAllByPersonId tokenInfo.personId
  unless (any ((== pkId) . (.id)) creds) $ throwError (InvalidRequest "Unknown passkey")
  QPK.deleteById pkId
  pure Success
