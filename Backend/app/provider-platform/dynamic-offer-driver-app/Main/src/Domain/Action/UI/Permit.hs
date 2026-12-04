-- | Public citizen APIs of the permit library. They are NoAuth at the route level:
-- every call after sign-in authenticates the citizen's own permit token here.
module Domain.Action.UI.Permit
  ( postPermitAuthOtp,
    postPermitAuthVerify,
    postPermitAuthLogout,
    getPermitLimits,
    getPermitApplicationList,
    postPermitApplication,
    putPermitApplication,
    getPermitApplication,
    postPermitApplicationDocument,
    postPermitApplicationUndertakingOtp,
    postPermitApplicationSubmit,
    postPermitApplicationWithdraw,
    getPermitApplicationPass,
  )
where

import Data.Time (Day)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Environment (Flow)
import qualified Environment as Fields
import Kernel.Prelude
import qualified Kernel.Storage.Queries.SystemConfigs as KSQS
import Kernel.Types.APISuccess (APISuccess (..))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Text (decodeFromText')
import Lib.Permit.Api.Types
import qualified Lib.Permit.Application as Permit
import qualified Lib.Permit.Auth as PermitAuth
import qualified Lib.Permit.Config as PermitConfig
import qualified Lib.Permit.Domain.Types.PermitApplication as DPermit
import Lib.Permit.Otp (PermitHost)
import Lib.Permit.Types (PermitType (..))
import qualified SharedLogic.Permit as SLPermit
import Storage.Beam.Permit ()
import Storage.Beam.SystemConfigs ()
import qualified "utils" Utils.Common.RateLimit as RL

-- | Anyone can reach the sign-in calls, so only cities with picnic permits switched on are served.
resolvePermitCity :: Text -> Context.City -> Flow (Id DM.Merchant, Id DMOC.MerchantOperatingCity)
resolvePermitCity merchantShortId city = do
  (merchantId, cityId) <- SLPermit.resolveCity (ShortId merchantShortId) city
  _ <- PermitConfig.openSettings (cast cityId) PICNIC
  pure (merchantId, cityId)

hostFor :: PermitAuth.PermitSession -> Flow (PermitHost Flow)
hostFor session = SLPermit.mkPermitHost (cast session.merchantId) (cast session.merchantOperatingCityId)

postPermitAuthOtp :: Maybe Text -> PermitAuthOtpReq -> Flow APISuccess
postPermitAuthOtp mbForwardedFor req = do
  (merchantId, cityId) <- resolvePermitCity req.merchantShortId req.city
  host <- SLPermit.mkPermitHost merchantId cityId
  clientAddress <- clientAddressFrom mbForwardedFor
  PermitAuth.sendLoginOtp host (cast merchantId) clientAddress req.mobileCountryCode req.mobileNumber
  pure Success

clientAddressFrom :: Maybe Text -> Flow (Maybe Text)
clientAddressFrom mbForwardedFor = do
  position <- liftIO RL.lookupClientIpPositionFromRight
  trusted <- fromMaybe [] . decodeFromText' <$> KSQS.findById RL.trustedProxiesConfigId
  pure $ mbForwardedFor >>= RL.clientIpFromXff position trusted

postPermitAuthVerify :: PermitAuthVerifyReq -> Flow PermitAuthVerifyRes
postPermitAuthVerify req = do
  (merchantId, cityId) <- resolvePermitCity req.merchantShortId req.city
  token <- PermitAuth.verifyLoginOtp (cast merchantId) (cast cityId) req.mobileCountryCode req.mobileNumber req.otp
  pure PermitAuthVerifyRes {token}

postPermitAuthLogout :: Maybe Text -> Flow APISuccess
postPermitAuthLogout mbToken = do
  PermitAuth.logout mbToken
  pure Success

getPermitLimits :: Maybe Day -> PermitType -> Maybe Text -> Flow PermitLimitsRes
getPermitLimits mbTravelDate permitType mbToken = do
  session <- PermitAuth.authenticate mbToken
  Permit.getLimits session permitType mbTravelDate

getPermitApplicationList :: PermitType -> Maybe Text -> Flow PermitApplicationListRes
getPermitApplicationList permitType mbToken = do
  session <- PermitAuth.authenticate mbToken
  Permit.listMine session permitType

postPermitApplication :: Maybe Text -> PermitCreateApplicationReq -> Flow PermitCreateApplicationRes
postPermitApplication mbToken req = do
  session <- PermitAuth.authenticate mbToken
  Permit.createDraft session req

putPermitApplication :: Id DPermit.PermitApplication -> Maybe Text -> PermitUpdateApplicationReq -> Flow APISuccess
putPermitApplication applicationId mbToken req = do
  session <- PermitAuth.authenticate mbToken
  host <- hostFor session
  Permit.updateDraft host session applicationId req

getPermitApplication :: Id DPermit.PermitApplication -> Maybe Text -> Flow PermitMyApplicationRes
getPermitApplication applicationId mbToken = do
  session <- PermitAuth.authenticate mbToken
  host <- hostFor session
  Permit.getMine host session applicationId

postPermitApplicationDocument :: Id DPermit.PermitApplication -> Maybe Text -> PermitDocumentUploadReq -> Flow APISuccess
postPermitApplicationDocument applicationId mbToken req = do
  session <- PermitAuth.authenticate mbToken
  host <- hostFor session
  Permit.uploadDocument host session applicationId req

postPermitApplicationUndertakingOtp :: Id DPermit.PermitApplication -> Maybe Text -> Flow PermitUndertakingOtpRes
postPermitApplicationUndertakingOtp applicationId mbToken = do
  session <- PermitAuth.authenticate mbToken
  host <- hostFor session
  Permit.requestUndertakingOtps host session applicationId

postPermitApplicationSubmit :: Id DPermit.PermitApplication -> Maybe Text -> PermitSubmitReq -> Flow APISuccess
postPermitApplicationSubmit applicationId mbToken req = do
  session <- PermitAuth.authenticate mbToken
  Permit.submit session applicationId req

postPermitApplicationWithdraw :: Id DPermit.PermitApplication -> Maybe Text -> Flow APISuccess
postPermitApplicationWithdraw applicationId mbToken = do
  session <- PermitAuth.authenticate mbToken
  Permit.withdraw session applicationId

getPermitApplicationPass :: Id DPermit.PermitApplication -> Maybe Text -> Flow PermitPassRes
getPermitApplicationPass applicationId mbToken = do
  session <- PermitAuth.authenticate mbToken
  Permit.getPass session applicationId
