{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module App.CrossCloudProxy (crossCloudProxy) where

import qualified API as DriverAPI
import qualified API.UI as UI
import qualified AppAttestation.KeyRegistry as Attestation
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as LBS
import qualified Domain.Action.UI.Registration as DReg
import qualified Domain.Action.UI.SocialLogin as DSocial
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RegistrationToken as Fields
import Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Storage.Queries.SystemConfigs as QSC
import qualified Kernel.Types.App as Fields
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Types.Version (CloudType (..))
import qualified Network.HTTP.Client as Http
import qualified Network.Wai as Wai
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.RegistrationToken as QRT
import Tools.Auth (authTokenCacheKey, merchantIdFallback)
import qualified "utils" Utils.Common.CrossCloudProxy as CCP

crossCloudProxy :: Http.Manager -> CCP.ForwardSigning -> Env -> Wai.Middleware
crossCloudProxy manager forwardSigning env =
  case env.appEnv.cloudType of
    Just podCloud | podCloud /= UNAVAILABLE -> CCP.crossCloudProxyMiddleware env.flowRuntime env.appEnv podCloud [UI.uiApiPrefix] manager forwardSigning resolveOwner (CCP.AuthRouting loadLoginRoutingConfig resolveAuthOwner resolveCloudOwner loadForwarderConfig loadWebhookForwarderConfig (CCP.cloudRuleFor DriverAPI.driverOfferAPI) resolveEntityCloud)
    _ -> identity

resolveOwner :: Text -> Flow (Maybe (CloudType, BaseUrl))
resolveOwner token = do
  mbAuthCached :: Maybe (Id DP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) <- Redis.safeGet (authTokenCacheKey token)
  mbIds <- case mbAuthCached of
    Just (_, merchantId, mocId) -> pure (Just (merchantId, mocId))
    Nothing -> fmap (\sr -> (merchantIdFallback (Id sr.merchantId), Id sr.merchantOperatingCityId)) <$> QRT.findByToken token
  maybe (pure Nothing) (uncurry ownerOfCity) mbIds

-- | The fields of a driver login body that decide its city.
data AuthRoutingReq = AuthRoutingReq
  { authIdentifierType :: Maybe DP.IdentifierType,
    authMerchantId :: Text,
    authCity :: Maybe Context.City
  }

instance FromJSON AuthRoutingReq where
  parseJSON = A.withObject "AuthRoutingReq" $ \obj ->
    AuthRoutingReq <$> obj A..:? "identifierType" <*> obj A..: "merchantId" <*> obj A..:? "merchantOperatingCity"

-- | Forwarder switch, cached 30s, so a change needs no restart.
loadForwarderConfig :: Flow (Maybe Text)
loadForwarderConfig =
  IM.withInMemCache [CQMOC.crossCloudProxyCacheKeyPrefix, CCP.forwarderConfigId] 30 $
    QSC.findById CCP.forwarderConfigId

-- | Login routing switch, cached 30s, so a change needs no restart.
loadLoginRoutingConfig :: Flow (Maybe Text)
loadLoginRoutingConfig =
  IM.withInMemCache [CQMOC.crossCloudProxyCacheKeyPrefix, CCP.loginRoutingConfigId] 30 $
    QSC.findById CCP.loginRoutingConfigId

-- | A driver login's city, found the same way its handler finds it.
resolveAuthOwner :: CCP.LoginKind -> LBS.ByteString -> Flow (Maybe (Text, (CloudType, BaseUrl)))
resolveAuthOwner loginKind authBody = do
  mbLoginCity <- case loginKind of
    CCP.OtpLogin -> cityOf $ \(body :: AuthRoutingReq) -> idsOf <$> DReg.resolveAuthMerchantAndCity body.authIdentifierType body.authMerchantId body.authCity
    CCP.SignatureLogin -> cityOf $ \(body :: AuthRoutingReq) -> idsOf <$> DReg.resolveSignatureAuthMerchantAndCity body.authMerchantId body.authCity
    CCP.AttestKeyRegistration -> cityOf $ \(body :: Attestation.RegisterKeyReq) -> idsOf <$> DReg.resolveAuthMerchantAndCity Nothing body.merchantId body.city
    CCP.EmailOtpLogin -> cityOf DSocial.resolveEmailAuthMerchantAndCity
    CCP.SocialLogin -> cityIfAny DSocial.resolveSocialLoginMerchantAndCity
    CCP.SocialLoginV2 _ _ -> cityIfAny DSocial.resolveSocialLoginV2MerchantAndCity
    CCP.PasswordLogin -> pure Nothing
  case mbLoginCity of
    Nothing -> pure Nothing
    Just (merchantId, mocId) -> fmap (mocId.getId,) <$> ownerOfCity merchantId mocId
  where
    -- A body that doesn't decode isn't routed.
    cityOf :: FromJSON req => (req -> Flow LoginCity) -> Flow (Maybe LoginCity)
    cityOf resolve = traverse resolve (A.decode authBody)
    cityIfAny :: FromJSON req => (req -> Flow (Maybe LoginCity)) -> Flow (Maybe LoginCity)
    cityIfAny resolve = join <$> traverse resolve (A.decode authBody)
    idsOf (merchant :: DM.Merchant, mocId) = (merchant.id, mocId)

-- | The merchant and operating city a login belongs to.
type LoginCity = (Id DM.Merchant, Id DMOC.MerchantOperatingCity)

-- | A city's owning cloud (city row, else merchant row). Used for token calls and logins.
ownerOfCity :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow (Maybe (CloudType, BaseUrl))
ownerOfCity merchantId mocId =
  IM.withInMemCache (CQMOC.crossCloudProxyCacheKeyParts mocId) 60 $
    CCP.firstCompleteOwner
      [ maybe (Nothing, Nothing) (\(moc :: DMOC.MerchantOperatingCity) -> (moc.cloudType, moc.cloudBaseUrl)) <$> CQMOC.findById mocId,
        maybe (Nothing, Nothing) (\(merchant :: DM.Merchant) -> (merchant.cloudType, merchant.cloudBaseUrl)) <$> CQM.findById merchantId
      ]

-- | Webhook switch, cached 30s. A missing row = webhooks are handled where they arrive.
loadWebhookForwarderConfig :: Flow (Maybe Text)
loadWebhookForwarderConfig =
  IM.withInMemCache [CQMOC.crossCloudProxyCacheKeyPrefix, CCP.webhookForwarderConfigId] 30 $
    QSC.findById CCP.webhookForwarderConfigId

-- | The cloud a named kind of thing lives in.
resolveEntityCloud :: Text -> Text -> Flow (Maybe CloudType)
resolveEntityCloud _entityKind _entityId = pure Nothing

-- | This app's URL on a cloud, for @verify@ / @resend@ / @get-token@.
resolveCloudOwner :: CloudType -> Flow (Maybe (CloudType, BaseUrl))
resolveCloudOwner cloud = fmap (cloud,) . lookup cloud <$> cloudBaseUrls

-- | Each cloud's URL for this app, from the Cloud Switch rows. Cached 60s.
cloudBaseUrls :: Flow [(CloudType, BaseUrl)]
cloudBaseUrls = IM.withInMemCache [CQMOC.crossCloudProxyCacheKeyPrefix, "cloudBaseUrls"] 60 $ do
  merchants <- CQM.loadAllProviders
  cities <- concat <$> mapM (CQMOC.findAllByMerchantId . (.id)) merchants
  pure . CCP.cloudBaseUrlsFrom $
    map (\moc -> (moc.cloudType, moc.cloudBaseUrl)) cities
      <> map (\merchant -> (merchant.cloudType, merchant.cloudBaseUrl)) merchants
