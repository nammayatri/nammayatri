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
import Data.Time (Day, UTCTime (..))
import qualified Domain.Action.UI.Registration as Registration
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as DTC
import Domain.Utils (convertTextToUTC)
import Environment (Flow)
import qualified Environment as Fields
import Kernel.External.Encryption (getDbHash)
import qualified Kernel.External.Verification as KV
import qualified Kernel.External.Verification.Interface.Idfy as Idfy
import qualified Kernel.External.Verification.Types as VT
import Kernel.Prelude
import qualified Kernel.Sms.Config as Fields
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error (TransporterError (..))
import Kernel.Types.Id
import Kernel.Utils.Common (fromMaybeM, withTryCatch)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.OTP as SOTP
import SharedLogic.Permit.Otp (PermitHost (..), sha256Hex)
import qualified SharedLogic.Permit.Verification as PermitCheck
import Storage.Beam.GovtDataRC ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson
import qualified Tools.Verification as TV

resolveCity :: ShortId DM.Merchant -> Context.City -> Flow (Id DM.Merchant, Id DMOC.MerchantOperatingCity)
resolveCity merchantShortId city = do
  merchant <- findMerchantByShortId merchantShortId
  cityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just city)
  pure (merchant.id, cityId)

-- | The person id that OTP sending asks for is used only to tag its logs.
mkPermitHost :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow (PermitHost Flow)
mkPermitHost merchantId cityId = do
  smsCfg <- asks (.smsCfg)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound cityId.getId)
  pure
    PermitHost
      { sendOtpSms = \countryCode mobile code ->
          SOTP.sendOTP SOTP.SMS code (Id "permit-applicant") merchantId cityId transporterConfig Nothing (Just countryCode) (Just mobile) Nothing Nothing,
        citizenFor = findOrCreateCitizen merchantId cityId transporterConfig,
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

-- | A permit applicant is a CITIZEN person, made with the same placeholders as a new driver.
findOrCreateCitizen :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> DTC.TransporterConfig -> Text -> Text -> Flow (Id DP.Person)
findOrCreateCitizen merchantId cityId transporterConfig countryCode mobile =
  Redis.withWaitAndLockRedis ("permit:citizenLock:" <> merchantId.getId <> ":" <> sha256Hex (countryCode <> mobile)) 10 50000 $ do
    mobileHash <- getDbHash mobile
    QPerson.findByMobileNumberAndMerchantAndRole countryCode mobileHash merchantId DP.CITIZEN >>= \case
      Just citizen -> pure citizen.id
      Nothing -> do
        citizen <- Registration.makePerson authReq transporterConfig Nothing Nothing Nothing Nothing Nothing Nothing Nothing merchantId cityId False (Just DP.CITIZEN)
        QPerson.create citizen
        pure citizen.id
  where
    authReq =
      Registration.AuthReq
        { mobileNumber = Just mobile,
          mobileCountryCode = Just countryCode,
          merchantId = merchantId.getId,
          merchantOperatingCity = Nothing,
          email = Nothing,
          employeeId = Nothing,
          password = Nothing,
          name = Just "Citizen",
          identifierType = Just DP.MOBILENUMBER,
          registrationLat = Nothing,
          registrationLon = Nothing,
          otpChannel = Nothing,
          isOperatorReq = Nothing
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
      Just "id_found" -> found
      Just "id_not_found" -> PermitCheck.NotFound
      _ -> PermitCheck.SourceDown
    rcFacts o =
      PermitCheck.RcFacts
        { ownerNameHash = PermitCheck.nameHash <$> o.owner_name,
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
          hillUntil = day o.hill_valid_till,
          licenceStatus = o.dl_status
        }

day :: Maybe Text -> Maybe Day
day = fmap utctDay . convertTextToUTC . fmap T.strip

asInt :: A.Value -> Maybe Int
asInt = \case
  A.Number n -> Just (round n)
  A.String text -> readMaybe (T.unpack (T.strip text))
  _ -> Nothing
