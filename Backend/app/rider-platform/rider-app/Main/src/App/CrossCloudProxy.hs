{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module App.CrossCloudProxy (crossCloudProxy) where

import qualified API as RiderAPI
import qualified API.UI as UI
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as LBS
import qualified Domain.Action.UI.Registration as DReg
import qualified Domain.Action.UI.SocialLogin as DSocial
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RegistrationToken as Fields
import qualified Domain.Types.RegistrationToken as SR
import Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Storage.Queries.SystemConfigs as QSC
import qualified Kernel.Types.App as Fields
import Kernel.Types.Id
import Kernel.Types.Version (CloudType (..))
import Kernel.Utils.Common (fork)
import qualified Network.HTTP.Client as Http
import qualified Network.Wai as Wai
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.MerchantOperatingCity as QMOC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RegistrationToken as QRT
import qualified Storage.Queries.RegistrationTokenExtra as QRTExtra
import Tools.Auth (authTokenCacheKey, merchantIdFallback)
import qualified "utils" Utils.Common.CrossCloudProxy as CCP

crossCloudProxy :: Http.Manager -> CCP.ForwardSigning -> Env -> Wai.Middleware
crossCloudProxy manager forwardSigning env =
  case env.appEnv.cloudType of
    Just podCloud | podCloud /= UNAVAILABLE -> CCP.crossCloudProxyMiddleware env.flowRuntime env.appEnv podCloud [UI.uiApiPrefix] manager forwardSigning resolveOwner (CCP.AuthRouting loadLoginRoutingConfig resolveAuthOwner resolveCloudOwner loadForwarderConfig loadWebhookForwarderConfig (CCP.cloudRuleFor RiderAPI.riderAPI) resolveEntityCloud)
    _ -> identity

resolveOwner :: Text -> Flow (Maybe (CloudType, BaseUrl))
resolveOwner token = do
  mbAuthCached :: Maybe (Id DP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) <- Redis.safeGet (authTokenCacheKey token)
  mbIds <- case mbAuthCached of
    Just ids -> pure (Just ids)
    Nothing -> do
      mbRegToken <- QRT.findByToken token
      forM_ mbRegToken $ fork "backfillRegistrationTokenCity" . backfillTokenCity
      pure $ fmap (\sr -> (Id sr.entityId, merchantIdFallback (Id sr.merchantId), Id sr.merchantOperatingCityId)) mbRegToken
  maybe (pure Nothing) ownerOfToken mbIds

ownerOfToken :: (Id DP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Flow (Maybe (CloudType, BaseUrl))
ownerOfToken (personId, merchantId, tokenMocId) =
  CCP.firstCompleteOwner
    [ cityCloudConfig tokenMocId,
      QPerson.findById personId >>= maybe (pure (Nothing, Nothing)) (cityCloudConfig . (.merchantOperatingCityId)),
      merchantCloudConfig merchantId
    ]

backfillTokenCity :: SR.RegistrationToken -> Flow ()
backfillTokenCity sr = do
  tokenCityOwner <- CCP.firstCompleteOwner [cityCloudConfig (Id sr.merchantOperatingCityId)]
  when (isNothing tokenCityOwner) $
    QPerson.findById (Id sr.entityId) >>= \mbPerson ->
      forM_ mbPerson $ \person -> do
        riderCityOwner <- CCP.firstCompleteOwner [cityCloudConfig person.merchantOperatingCityId]
        when (isJust riderCityOwner) $ QRTExtra.backfillMerchantOperatingCityId sr.id person.merchantOperatingCityId

cityCloudConfig :: Id DMOC.MerchantOperatingCity -> Flow (Maybe CloudType, Maybe BaseUrl)
cityCloudConfig mocId =
  IM.withInMemCache [CQMOC.crossCloudProxyCacheKeyPrefix, "cityCloudConfig", mocId.getId] 60 $
    maybe (Nothing, Nothing) (\(moc :: DMOC.MerchantOperatingCity) -> (moc.cloudType, moc.cloudBaseUrl)) <$> CQMOC.findById mocId

merchantCloudConfig :: Id DM.Merchant -> Flow (Maybe CloudType, Maybe BaseUrl)
merchantCloudConfig merchantId =
  maybe (Nothing, Nothing) (\(merchant :: DM.Merchant) -> (merchant.cloudType, merchant.cloudBaseUrl)) <$> CQM.findById merchantId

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

-- | A rider login's city, found the same way its handler finds it.
resolveAuthOwner :: CCP.LoginKind -> LBS.ByteString -> Flow (Maybe (Text, (CloudType, BaseUrl)))
resolveAuthOwner loginKind loginBody = do
  mbLoginCity <- case loginKind of
    CCP.OtpLogin -> cityOf DReg.resolveAuthMerchantAndCity
    CCP.EmailOtpLogin -> cityOf DSocial.resolveEmailAuthMerchantAndCity
    CCP.SocialLogin -> cityIfAny DSocial.resolveSocialLoginMerchantAndCity
    CCP.SocialLoginV2 mbXForwardedFor mbPackage -> cityIfAny (DSocial.resolveSocialLoginV2MerchantAndCity mbXForwardedFor mbPackage)
    CCP.SignatureLogin -> cityOf DReg.resolveSignatureAuthMerchantAndCity
    CCP.PasswordLogin -> cityIfAny DReg.resolvePasswordAuthMerchantAndCity
    CCP.AttestKeyRegistration -> cityOf DReg.resolveAttestKeyMerchantAndCity
  case mbLoginCity of
    Nothing -> pure Nothing
    Just (merchantId, mocId) -> fmap (mocId.getId,) <$> ownerOfCity merchantId mocId
  where
    -- A body that doesn't decode isn't routed.
    cityOf :: FromJSON req => (req -> Flow LoginCity) -> Flow (Maybe LoginCity)
    cityOf resolve = traverse resolve (A.decode loginBody)
    cityIfAny :: FromJSON req => (req -> Flow (Maybe LoginCity)) -> Flow (Maybe LoginCity)
    cityIfAny resolve = join <$> traverse resolve (A.decode loginBody)

-- | The merchant and operating city a login belongs to.
type LoginCity = (Id DM.Merchant, Id DMOC.MerchantOperatingCity)

-- | A city's owning cloud (city row, else merchant row). Used for logins.
ownerOfCity :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow (Maybe (CloudType, BaseUrl))
ownerOfCity merchantId mocId =
  IM.withInMemCache (CQMOC.crossCloudProxyCacheKeyParts mocId) 60 $
    CCP.firstCompleteOwner
      [ cityCloudConfig mocId,
        merchantCloudConfig merchantId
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
  merchants <- CQM.loadAllBaps
  cities <- concat <$> mapM (QMOC.findAllByMerchantId . (.id)) merchants
  pure . CCP.cloudBaseUrlsFrom $
    map (\moc -> (moc.cloudType, moc.cloudBaseUrl)) cities
      <> map (\merchant -> (merchant.cloudType, merchant.cloudBaseUrl)) merchants
