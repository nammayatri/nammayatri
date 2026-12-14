{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Partner offer enrollment: a partner (authenticated by its API key) creates riders by
-- mobile number and tags them, so that an offer rule can match the tag through personTags.
module Domain.Action.UI.PartnerOrganizationOffer
  ( EnrollReq (..),
    EnrollCustomerReq (..),
    EnrollResp (..),
    EnrollSummary (..),
    EnrollCustomerResult (..),
    EnrollStatus (..),
    EnrollResultOutcome (..),
    enrollCustomers,
  )
where

import Data.Char (isDigit)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Domain.Action.UI.Registration as DReg
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PartnerOfferEnrollment as DPOE
import qualified Domain.Types.PartnerOrgConfig as DPOC
import Domain.Types.PartnerOrganization
import qualified Domain.Types.Person as SP
import qualified Domain.Types.RiderConfig as DRC
import Environment
import Kernel.External.Encryption (DbHash, getDbHash)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Payment.Storage.Queries.Offer as QOffer
import qualified Lib.Yudhishthira.Tools.Utils as LYTU
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.Offer as SOffer
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.PartnerOrgConfig as CQPOC
import qualified Storage.CachedQueries.Person as CQP
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.PartnerOfferEnrollment as QPOE
import qualified Storage.Queries.Person as QPerson
import Tools.Error

---------------------------------------------------------------------------------------------------
-- API types

data EnrollReq = EnrollReq
  { requestId :: Text,
    city :: Context.City,
    offerCode :: Text,
    validityHours :: Maybe Int,
    autoApply :: Maybe Bool,
    customers :: [EnrollCustomerReq]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data EnrollCustomerReq = EnrollCustomerReq
  { mobileNumber :: Text,
    mobileCountryCode :: Maybe Text,
    externalRef :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data EnrollResp = EnrollResp
  { requestId :: Text,
    summary :: EnrollSummary,
    results :: [EnrollCustomerResult]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data EnrollSummary = EnrollSummary
  { total :: Int,
    succeeded :: Int,
    failed :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data EnrollStatus = SUCCESS | FAILED
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

data EnrollResultOutcome = CREATED | EXISTING_TAGGED | TAG_REFRESHED | REPLAYED
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

-- | One result per rider. The mobile number is masked; our rider id is never returned.
data EnrollCustomerResult = EnrollCustomerResult
  { mobileNumber :: Text,
    externalRef :: Maybe Text,
    status :: EnrollStatus,
    outcome :: Maybe EnrollResultOutcome,
    tagExpiresAt :: Maybe UTCTime,
    errorCode :: Maybe Text,
    errorMessage :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

---------------------------------------------------------------------------------------------------
-- Flow

data EnrollCtx = EnrollCtx
  { partnerOrg :: PartnerOrganization,
    cfg :: DPOC.OfferEnrollmentConfig,
    merchant :: DM.Merchant,
    moc :: DMOC.MerchantOperatingCity,
    requestId :: Text,
    offerCode :: Text,
    offerTag :: LYT.TagNameValueExpiry,
    autoApplyTag :: Maybe LYT.TagNameValueExpiry,
    tagExpiresAt :: UTCTime,
    offerListCacheVersion :: Text
  }

enrollCustomers :: PartnerOrganization -> EnrollReq -> Flow EnrollResp
enrollCustomers pOrg req = do
  enrollCfg <- getEnrollmentConfig pOrg.orgId
  validateRequest enrollCfg req
  unless (DPOC.enrollmentAllCities enrollCfg || req.city `elem` fromMaybe [] enrollCfg.allowedCities) $
    throwError (PartnerCityNotAllowed $ show req.city)
  unless (req.offerCode `elem` enrollCfg.allowedOfferCodes) $
    throwError (PartnerOfferNotAllowed req.offerCode)
  let wantAutoApply = fromMaybe False req.autoApply
  when (wantAutoApply && not (DPOC.enrollmentAllowAutoApply enrollCfg)) $
    throwError PartnerAutoApplyNotAllowed
  bapMerchant <- CQM.findById pOrg.merchantId >>= fromMaybeM (MerchantNotFound pOrg.merchantId.getId)
  -- The merchant comes from the API key, so a partner only reaches its own merchant's cities.
  opCity <- CQMOC.findByMerchantIdAndCity bapMerchant.id req.city >>= fromMaybeM (PartnerCityNotServed $ show req.city)
  offer <- QOffer.findByOfferCodeAndCity req.offerCode opCity.id.getId >>= fromMaybeM (PartnerOfferNotFound req.offerCode)
  now <- getCurrentTime
  unless (isOfferLive now offer) $ throwError (PartnerOfferNotActive req.offerCode)
  mbRiderConfig :: Maybe DRC.RiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = opCity.id.getId}) Nothing
  let validity = fromMaybe (DPOC.enrollmentDefaultValidityHours enrollCfg) req.validityHours
      mkTag name = LYTU.mkTagNameValueExpiry (LYT.TagName name) (LYT.TextValue req.offerCode) (Just $ Hours validity) now
      ctx =
        EnrollCtx
          { partnerOrg = pOrg,
            cfg = enrollCfg,
            merchant = bapMerchant,
            moc = opCity,
            requestId = req.requestId,
            offerCode = req.offerCode,
            offerTag = mkTag (DPOC.enrollmentTagName enrollCfg),
            autoApplyTag = if wantAutoApply then Just (mkTag SOffer.autoApplyOfferTagName) else Nothing,
            tagExpiresAt = addUTCTime (3600 * fromIntegral validity) now,
            offerListCacheVersion = fromMaybe "N/A" (mbRiderConfig >>= (.offerListCacheVersion))
          }
  customerResults <- forM (markDuplicates req.customers) $ \case
    (customer, True) -> pure $ failedResult customer "DUPLICATE_IN_REQUEST" "Mobile number repeats in this request."
    (customer, False) -> enrollOne ctx customer
  let resultCount = length customerResults
      successCount = length $ filter ((== SUCCESS) . (.status)) customerResults
  logInfo $ "partner offer enrollment done, total=" <> show resultCount <> " succeeded=" <> show successCount
  pure
    EnrollResp
      { requestId = req.requestId,
        summary = EnrollSummary {total = resultCount, succeeded = successCount, failed = resultCount - successCount},
        results = customerResults
      }

getEnrollmentConfig :: Id PartnerOrganization -> Flow DPOC.OfferEnrollmentConfig
getEnrollmentConfig orgId = do
  pOrgCfg <- CQPOC.findByIdAndCfgType orgId DPOC.OFFER_ENROLLMENT >>= fromMaybeM PartnerEnrollmentDisabled
  enrollCfg <- DPOC.getOfferEnrollmentConfig pOrgCfg.config
  unless enrollCfg.enabled $ throwError PartnerEnrollmentDisabled
  pure enrollCfg

validateRequest :: DPOC.OfferEnrollmentConfig -> EnrollReq -> Flow ()
validateRequest enrollCfg req = do
  let maxBatch = DPOC.enrollmentMaxBatchSize enrollCfg
      maxValidity = DPOC.enrollmentMaxValidityHours enrollCfg
  when (T.null (T.strip req.requestId) || T.length req.requestId > 64) $
    throwError (InvalidRequest "requestId must have 1 to 64 characters.")
  when (T.null (T.strip req.offerCode)) $
    throwError (InvalidRequest "offerCode is required.")
  when (null req.customers) $
    throwError (InvalidRequest "customers must not be empty.")
  when (length req.customers > maxBatch) $
    throwError (InvalidRequest $ "customers must have at most " <> show maxBatch <> " items.")
  whenJust req.validityHours $ \hours ->
    when (hours < 1 || hours > maxValidity) $
      throwError (InvalidRequest $ "validityHours must be between 1 and " <> show maxValidity <> ".")

isOfferLive :: UTCTime -> DOffer.Offer -> Bool
isOfferLive now offer =
  offer.isActive
    && maybe True (<= now) offer.validFrom
    && maybe True (> now) offer.validTill

-- | Marks every repeat of a mobile number (after the first) in one request.
markDuplicates :: [EnrollCustomerReq] -> [(EnrollCustomerReq, Bool)]
markDuplicates = go Set.empty
  where
    keyOf c = (fromMaybe "+91" c.mobileCountryCode, T.strip c.mobileNumber)
    go _ [] = []
    go seen (c : rest)
      | keyOf c `Set.member` seen = (c, True) : go seen rest
      | otherwise = (c, False) : go (Set.insert (keyOf c) seen) rest

enrollOne :: EnrollCtx -> EnrollCustomerReq -> Flow EnrollCustomerResult
enrollOne ctx customer = do
  let countryCode = fromMaybe "+91" customer.mobileCountryCode
      mobile = T.strip customer.mobileNumber
  case validateMobile ctx.cfg countryCode mobile of
    Just (code, message) -> pure $ failedResult customer code message
    Nothing -> do
      mobileHash <- getDbHash mobile
      let lockKey = "PartnerOfferEnroll:Lock:" <> ctx.merchant.id.getId <> ":" <> show mobileHash
      locked <- Redis.tryLockRedis lockKey 30
      if not locked
        then pure $ failedResult customer "CUSTOMER_BUSY" "Another request is enrolling this mobile number. Retry with the same requestId."
        else do
          res <- withTryCatch "partnerOfferEnrollOne" (enrollLocked ctx customer countryCode mobile mobileHash)
          Redis.unlockRedis lockKey
          case res of
            Right result -> pure result
            Left err -> do
              logError $ "partner offer enrollment failed for one rider, externalRef=" <> show customer.externalRef <> " error=" <> show err
              pure $ failedResult customer "ENROLLMENT_FAILED" "Enrollment failed. Retry with the same requestId."

-- | Runs under the per-mobile lock, so the replay check and the rider creation cannot race.
enrollLocked :: EnrollCtx -> EnrollCustomerReq -> Text -> Text -> DbHash -> Flow EnrollCustomerResult
enrollLocked ctx customer countryCode mobile mobileHash =
  QPOE.findByPartnerOrgIdAndRequestIdAndMobileNumberHash ctx.partnerOrg.orgId ctx.requestId mobileHash >>= \case
    Just row -> pure $ successResult customer REPLAYED row.tagExpiresAt
    Nothing ->
      QPerson.findByRoleAndMobileNumberAndMerchantId SP.USER countryCode mobileHash ctx.merchant.id >>= \case
        Nothing
          | not (DPOC.enrollmentAllowCreate ctx.cfg) ->
            pure $ failedResult customer "CUSTOMER_NOT_FOUND" "No rider with this mobile number."
          | otherwise -> do
            person <- createRider ctx countryCode mobile
            tagRider ctx customer mobileHash person DPOE.CREATED
        Just person
          | person.blocked -> pure $ failedResult customer "CUSTOMER_BLOCKED" "The rider is blocked."
          | otherwise -> do
            let hadTag = LYTU.elemTagNameValue ctx.offerTag (fromMaybe [] person.customerNammaTags)
            tagRider ctx customer mobileHash person (if hadTag then DPOE.TAG_REFRESHED else DPOE.EXISTING_TAGGED)

createRider :: EnrollCtx -> Text -> Text -> Flow SP.Person
createRider ctx countryCode mobile = do
  person <- DReg.createPerson (partnerAuthReq ctx.merchant countryCode mobile) SP.MOBILENUMBER Nothing Nothing Nothing Nothing Nothing Nothing Nothing ctx.merchant (Just ctx.partnerOrg.orgId) Nothing
  -- createPerson puts the rider in the merchant default city. Move it to the requested city.
  when (person.merchantOperatingCityId /= ctx.moc.id) $
    CQP.updateCityInfoById person.id ctx.merchant.id ctx.moc.city ctx.moc.id
  pure person

tagRider :: EnrollCtx -> EnrollCustomerReq -> DbHash -> SP.Person -> DPOE.EnrollmentOutcome -> Flow EnrollCustomerResult
tagRider ctx customer mobileHash person enrollOutcome = do
  let addTag tags newTag = LYTU.removeTagNameValue (Just tags) newTag ++ [newTag]
      withOfferTag = addTag (fromMaybe [] person.customerNammaTags) ctx.offerTag
      newTags = maybe withOfferTag (addTag withOfferTag) ctx.autoApplyTag
  CQP.updateCustomerTags (Just newTags) person.id
  -- The offer list is cached per rider for hours. Drop it so that the offer shows at once.
  DPayment.invalidateOfferListCacheServiceForAllServiceTypes person.id.getId ctx.offerListCacheVersion
  now <- getCurrentTime
  enrollmentId <- generateGUID
  QPOE.create
    DPOE.PartnerOfferEnrollment
      { id = enrollmentId,
        partnerOrgId = ctx.partnerOrg.orgId,
        requestId = ctx.requestId,
        mobileNumberHash = mobileHash,
        personId = person.id,
        offerCode = ctx.offerCode,
        tag = ctx.offerTag.getTagNameValueExpiry,
        tagExpiresAt = ctx.tagExpiresAt,
        outcome = enrollOutcome,
        externalRef = customer.externalRef,
        merchantId = ctx.merchant.id,
        merchantOperatingCityId = ctx.moc.id,
        createdAt = now,
        updatedAt = now
      }
  pure $ successResult customer (toResultOutcome enrollOutcome) ctx.tagExpiresAt

toResultOutcome :: DPOE.EnrollmentOutcome -> EnrollResultOutcome
toResultOutcome = \case
  DPOE.CREATED -> CREATED
  DPOE.EXISTING_TAGGED -> EXISTING_TAGGED
  DPOE.TAG_REFRESHED -> TAG_REFRESHED

-- | Returns the error code and message when the number is not valid.
validateMobile :: DPOC.OfferEnrollmentConfig -> Text -> Text -> Maybe (Text, Text)
validateMobile enrollCfg countryCode mobile
  | countryCode `notElem` DPOC.enrollmentAllowedCountryCodes enrollCfg =
    Just ("COUNTRY_CODE_NOT_ALLOWED", "Country code " <> countryCode <> " is not enabled for this partner.")
  | T.null mobile || not (T.all isDigit mobile) =
    Just ("INVALID_MOBILE_NUMBER", "Mobile number must have digits only.")
  | countryCode == "+91" && T.length mobile /= 10 =
    Just ("INVALID_MOBILE_NUMBER", "Mobile number must have 10 digits.")
  | T.length mobile < 5 || T.length mobile > 15 =
    Just ("INVALID_MOBILE_NUMBER", "Mobile number must have 5 to 15 digits.")
  | otherwise = Nothing

partnerAuthReq :: DM.Merchant -> Text -> Text -> DReg.AuthReq
partnerAuthReq bapMerchant countryCode mobile =
  DReg.AuthReq
    { mobileNumber = Just mobile,
      mobileCountryCode = Just countryCode,
      identifierType = Just SP.MOBILENUMBER,
      merchantId = bapMerchant.shortId,
      deviceToken = Nothing,
      notificationToken = Nothing,
      whatsappNotificationEnroll = Nothing,
      firstName = Nothing,
      middleName = Nothing,
      lastName = Nothing,
      email = Nothing,
      businessEmail = Nothing,
      language = Nothing,
      gender = Nothing,
      otpChannel = Nothing,
      registrationLat = Nothing,
      registrationLon = Nothing,
      enableOtpLessRide = Nothing,
      allowBlockedUserLogin = Nothing,
      isOperatorReq = Nothing,
      reuseToken = Nothing,
      operatorBadgeToken = Nothing,
      deviceSerialNumber = Nothing,
      vehicleType = Nothing
    }

maskMobile :: Text -> Text
maskMobile mobile =
  let digits = T.strip mobile
   in if T.length digits > 4 then "******" <> T.takeEnd 4 digits else "****"

successResult :: EnrollCustomerReq -> EnrollResultOutcome -> UTCTime -> EnrollCustomerResult
successResult customer resultOutcome expiresAt =
  EnrollCustomerResult
    { mobileNumber = maskMobile customer.mobileNumber,
      externalRef = customer.externalRef,
      status = SUCCESS,
      outcome = Just resultOutcome,
      tagExpiresAt = Just expiresAt,
      errorCode = Nothing,
      errorMessage = Nothing
    }

failedResult :: EnrollCustomerReq -> Text -> Text -> EnrollCustomerResult
failedResult customer code message =
  EnrollCustomerResult
    { mobileNumber = maskMobile customer.mobileNumber,
      externalRef = customer.externalRef,
      status = FAILED,
      outcome = Nothing,
      tagExpiresAt = Nothing,
      errorCode = Just code,
      errorMessage = Just message
    }
