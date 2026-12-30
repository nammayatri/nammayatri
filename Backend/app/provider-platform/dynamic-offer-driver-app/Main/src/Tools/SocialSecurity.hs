module Tools.SocialSecurity
  ( getEShramConfig,
    mkLaunchUrl,
    getAppReturnUrl,
    buildEShramRegistration,
    verifyEShramResult,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.Extra.MerchantServiceConfig as ExtraMSC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified Kernel.External.SocialSecurity.EShram.Types as EShram
import qualified Kernel.External.SocialSecurity.Interface as SocialSecurity
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))

-- | Fails when the city has no eShram settings, or has them without the ones for registration.
getEShramConfig ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  m ExtraMSC.EShramCfg
getEShramConfig merchantOpCityId = do
  msc <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DMSC.SocialSecurityService SocialSecurity.EShram)}) Nothing
      >>= fromMaybeM (InternalError $ "eShram service config not found for merchantOpCityId: " <> merchantOpCityId.getId)
  case msc.serviceConfig of
    DMSC.SocialSecurityServiceConfig cfg -> do
      let eshramCfg :: EShram.EShramConfig = cfg.eshram
      when (isNothing eshramCfg.registrationConfig) $ throwError (InternalError "eShram registrationConfig is not configured")
      pure cfg
    _ -> throwError $ InternalError "Unexpected service config shape for SocialSecurityService EShram"

-- | The page that sends the driver to eShram ("API.EShramBrowser").
mkLaunchUrl :: ExtraMSC.EShramCfg -> Text -> Text
mkLaunchUrl cfg launchToken = T.dropWhileEnd (== '/') cfg.launchBaseUrl <> "/eshram/launch/" <> launchToken

getAppReturnUrl :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m Text
getAppReturnUrl merchantOpCityId = (\cfg -> cfg.appReturnUrl) <$> getEShramConfig merchantOpCityId

buildEShramRegistration :: (EncFlow m r) => ExtraMSC.EShramCfg -> SocialSecurity.WorkerRegistrationReq -> m SocialSecurity.WorkerRegistrationResp
buildEShramRegistration cfg = SocialSecurity.buildWorkerRegistration (SocialSecurity.EShramSocialSecurityConfig cfg.eshram)

verifyEShramResult :: (EncFlow m r) => ExtraMSC.EShramCfg -> Text -> m SocialSecurity.WorkerRegistrationResult
verifyEShramResult cfg = SocialSecurity.verifyWorkerRegistrationResult (SocialSecurity.EShramSocialSecurityConfig cfg.eshram)
