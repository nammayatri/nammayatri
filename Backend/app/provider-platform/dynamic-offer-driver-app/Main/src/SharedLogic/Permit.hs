-- | What the driver app provides to the permit library.
module SharedLogic.Permit
  ( resolveCity,
    mkPermitHost,
    onIdfyResult,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Text as T
import Data.Time (Day, UTCTime (..), defaultTimeLocale, parseTimeM)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Environment (Flow)
import qualified Environment as Fields
import qualified Kernel.External.Verification as KV
import qualified Kernel.External.Verification.Interface.Idfy as Idfy
import qualified Kernel.External.Verification.Types as VT
import Kernel.Prelude
import qualified Kernel.Sms.Config as Fields
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error (TransporterError (..))
import Kernel.Types.Id
import Kernel.Utils.Common (fromMaybeM, withTryCatch)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Permit.Otp (PermitHost (..))
import qualified Lib.Permit.Verification as PermitCheck
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.OTP as SOTP
import Storage.Beam.GovtDataRC ()
import Storage.Beam.Permit ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Tools.Verification as TV

resolveCity :: ShortId DM.Merchant -> Context.City -> Flow (Id DM.Merchant, Id DMOC.MerchantOperatingCity)
resolveCity merchantShortId city = do
  merchant <- findMerchantByShortId merchantShortId
  cityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just city)
  pure (merchant.id, cityId)

-- | Permit applicants are not drivers or any other 'Person'. The person id that OTP
-- sending asks for is used only to tag its logs.
mkPermitHost :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow (PermitHost Flow)
mkPermitHost merchantId cityId = do
  smsCfg <- asks (.smsCfg)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound cityId.getId)
  pure
    PermitHost
      { sendOtpSms = \countryCode mobile code ->
          SOTP.sendOTP SOTP.SMS code (Id "permit-applicant") merchantId cityId transporterConfig Nothing (Just countryCode) (Just mobile) Nothing Nothing,
        -- The platform's existing test setting: when set, no SMS is sent.
        fakeOtp = show <$> smsCfg.useFakeSms,
        verifyRc = \groupId registrationNo ->
          startCheck "permitVerifyRC" $
            KV.verifyRC (TV.getServiceConfig cityId) [VT.Idfy] KV.VerifyRCReq {rcNumber = registrationNo, driverId = groupId, token = Nothing, udinNo = Nothing, engineNumber = Nothing, chassisNumber = Nothing, applicantMobile = Nothing}
              <&> \res -> case res.verifyRCResp of
                KV.AsyncResp started -> Just started.requestId
                KV.SyncResp _ -> Nothing,
        verifyDl = \groupId licenceNo born ->
          startCheck "permitVerifyDL" $
            KV.verifyDL (TV.getServiceConfig cityId) [VT.Idfy] KV.VerifyDLReq {dlNumber = licenceNo, driverId = groupId, dateOfBirth = UTCTime born 0, returnState = Just True, applicantMobile = Nothing}
              <&> \res -> case res.verifyDLResp of
                KV.AsyncDLResp started -> Just started.requestId
                KV.SyncDLResp _ -> Nothing
      }

-- | Idfy only, whatever the city's own provider list says. A failed call is logged by
-- 'withTryCatch' and gives Nothing, so the document is marked unavailable.
startCheck :: Text -> Flow (Maybe Text) -> Flow (Maybe Text)
startCheck tag call = either (const Nothing) identity <$> withTryCatch tag call

-- | A permit check's result from Idfy, as the permit library's facts.
onIdfyResult :: Idfy.IdfyResponse Idfy.IdfyResult -> Flow ()
onIdfyResult rsp = PermitCheck.recordResult rsp.group_id rsp.request_id facts
  where
    facts = case rsp.result of
      Just (Idfy.RCResult (Idfy.ExtractionOutput o)) -> byLookup o.status (PermitCheck.RcFound (rcFacts o))
      Just (Idfy.DLResult (Idfy.SourceOutput o)) -> byLookup o.status (PermitCheck.DlFound (dlFacts o))
      _ -> PermitCheck.SourceDown
    byLookup lookupStatus found = case lookupStatus of
      Just "id_not_found" -> PermitCheck.NotFound
      Just "source_down" -> PermitCheck.SourceDown
      _ -> found
    rcFacts o =
      PermitCheck.RcFacts
        { ownerNameHash = PermitCheck.nameHash <$> o.owner_name,
          blacklisted = maybe False isBlacklisted o.blacklist_status,
          vehicleClass = o.vehicle_class,
          vehicleCategory = o.vehicle_category,
          seatingCapacity = o.seating_capacity >>= asInt,
          insuranceUntil = day o.insurance_validity,
          pucUntil = day (o.puc_valid_upto <|> o.puc_validity_upto),
          taxUntil = day o.mv_tax_upto,
          fitnessUntil = day o.fitness_upto,
          permitUntil = day (o.permit_validity_upto <|> o.npermit_upto)
        }
    dlFacts o =
      PermitCheck.DlFacts
        { holderNameHash = PermitCheck.nameHash <$> o.name,
          nonTransportUntil = day o.nt_validity_to,
          transportUntil = day o.t_validity_to,
          classes = maybe [] (map (.cov)) o.cov_details,
          hillUntil = day o.hill_valid_till
        }

day :: Maybe Text -> Maybe Day
day = (>>= parseTimeM True defaultTimeLocale "%Y-%-m-%-d" . T.unpack . T.strip)

asInt :: A.Value -> Maybe Int
asInt = \case
  A.Number n -> Just (round n)
  A.String text -> readMaybe (T.unpack (T.strip text))
  _ -> Nothing

-- | Vahan's blacklist field has no fixed shape; only a clear "blacklisted" counts.
isBlacklisted :: A.Value -> Bool
isBlacklisted = \case
  A.Bool flag -> flag
  A.String text -> let upper = T.toUpper text in "BLACKLISTED" `T.isInfixOf` upper && not ("NOT" `T.isInfixOf` upper)
  _ -> False
