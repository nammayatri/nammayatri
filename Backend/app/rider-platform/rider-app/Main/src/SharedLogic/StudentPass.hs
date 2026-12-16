module SharedLogic.StudentPass
  ( RoutePair (..),
    RoutePairCheck (..),
    studentPassIntegratedBPPConfig,
    checkRoutePair,
    processRoutePairs,
    uniqueRoutePairs,
    studentPassAmount,
    stageFare,
    loadStudentPass,
    isAllowedStudentStatus,
    studentPassGetFare,
    saveStudentPassRoutes,
    studentPassConfigFromPass,
    verifyStudentPass,
    UMISStudentResp (..),
    getUMISConfig,
    fetchStudents,
    sendStudentPassOtp,
    verifyStudentPassOtp,
    getUMISRecords,
    confirmUMISRecord,
    StudentPassTerm (..),
    isStudentPassType,
    studentPassListing,
    studentPassTerm,
    resolveStudentPassTerm,
    activateStudentPass,
    activationTtl,
  )
where

import qualified API.Types.UI.Pass as PassAPI
import qualified BecknV2.OnDemand.Enums as Enums
import qualified Data.Aeson as A
import Data.Char (isDigit)
import qualified Data.List as L
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Data.Time as Time
import qualified Domain.Types.FRFSStageFare as DFRFSStageFare
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified Domain.Types.Pass as DPass
import qualified Domain.Types.PassOverrideConfig as DPassOverrideConfig
import qualified Domain.Types.PassType as DPassType
import qualified Domain.Types.PassVerifyTransaction as DPassVerifyTransaction
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import Domain.Types.PurchasedPassPayment (PurchasedPassPayment (..))
import qualified Domain.Types.RouteStopMapping as Fields
import qualified Domain.Types.Station as Fields
import Domain.Types.StudentPassDetails (RoutePair (..))
import qualified Domain.Types.StudentPassDetails as DSPD
import Domain.Types.TranslationKey (textAsReceived)
import qualified Domain.Types.UMISStudentDetails as DUMIS
import qualified Environment
import qualified EulerHS.Language as EL
import EulerHS.Prelude hiding (id, pass)
import qualified EulerHS.Types as ET
import Kernel.External.Encryption (DbHash, Encrypted (..), EncryptedHashed (..), decrypt, encrypt, getDbHash)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude (showBaseUrl)
import Kernel.Sms.Config (useFakeSms)
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.APISuccess (APISuccess (..))
import Kernel.Types.Common (HighPrecMoney, Meters (..), highPrecMetersToMeters)
import qualified Kernel.Types.Id as Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common (fromMaybeM, getCurrentTime, throwError)
import qualified Kernel.Utils.Common as Utils
import Kernel.Utils.Servant.Client (HttpClientOptions (..))
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions, slidingWindowLimiter)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Network.HTTP.Types.Status (statusCode)
import Servant (Capture, Get, Header, JSON, (:>))
import Servant.Client.Core (ClientError (..), ResponseF (..))
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.OTP as SOTP
import qualified Storage.CachedQueries.Merchant.MerchantServiceConfig as CQMSC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.CachedQueries.Pass as CQPass
import qualified Storage.CachedQueries.PassType as CQPassType
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import qualified Storage.Queries.FRFSStageFare as QFRFSStageFare
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Storage.Queries.StudentPassDetails as QStudentPassDetails
import qualified Storage.Queries.UMISStudentDetails as QUMISStudentDetails
import Tools.Error

data RoutePairCheck = RoutePairCheck
  { forwardRouteCodes :: [Text],
    reverseRouteCodes :: [Text],
    numberOfStages :: Int
  }
  deriving (Show, Eq)

studentPassConfigFromPass :: Utils.MonadFlow m => DPass.Pass -> m DPassOverrideConfig.StudentPassConfig
studentPassConfigFromPass pass =
  (pass.passExtraConfig >>= DPassOverrideConfig.extraStudentPassConfig)
    & fromMaybeM (InvalidRequest $ "Pass has no student pass config: " <> pass.id.getId)

studentPassIntegratedBPPConfig :: Id.Id DMOC.MerchantOperatingCity -> Environment.Flow DIBC.IntegratedBPPConfig
studentPassIntegratedBPPConfig moid = SIBC.findIntegratedBPPConfig Nothing moid Enums.BUS DIBC.MULTIMODAL

-- Direct routes only, the same check route pass uses; Nothing when no bus runs from src to dest.
checkRoutePair :: DIBC.IntegratedBPPConfig -> Text -> Text -> Environment.Flow (Maybe RoutePairCheck)
checkRoutePair integratedBPPConfig srcStopCode destStopCode
  | srcStopCode == destStopCode = throwError (InvalidRequest "Source and destination stops must be different")
  | otherwise = do
    forwardSpans <- FRFSUtils.stopPairStageSpans integratedBPPConfig srcStopCode destStopCode
    case FRFSUtils.mostCommonStage forwardSpans of
      Nothing -> pure Nothing
      Just stage -> do
        reverseSpans <- FRFSUtils.stopPairStageSpans integratedBPPConfig destStopCode srcStopCode
        pure . Just $
          RoutePairCheck
            { forwardRouteCodes = L.nub (map (.routeCode) forwardSpans),
              reverseRouteCodes = L.nub (map (.routeCode) reverseSpans),
              numberOfStages = max 1 stage
            }

-- A→B and B→A are one pair: processRoutePairs adds the reverse direction itself.
uniqueRoutePairs :: [RoutePair] -> [RoutePair]
uniqueRoutePairs = L.nubBy (\a b -> stops a == stops b || stops a == swap (stops b))
  where
    stops pair = (pair.srcStopId, pair.destStopId)

processRoutePairs :: DIBC.IntegratedBPPConfig -> [RoutePair] -> Environment.Flow ([Text], [RoutePair], Int)
processRoutePairs integratedBPPConfig routePairs = do
  results <- forM (uniqueRoutePairs routePairs) $ \pair -> do
    pairCheck <-
      checkRoutePair integratedBPPConfig pair.srcStopId pair.destStopId
        >>= fromMaybeM (StudentPassRouteUnserviceable pair.srcStopId pair.destStopId)
    srcLatLong <- stopLatLong integratedBPPConfig pair.srcStopId
    destLatLong <- stopLatLong integratedBPPConfig pair.destStopId
    let forwardPair =
          RoutePair
            { srcStopName = pair.srcStopName,
              srcStopId = pair.srcStopId,
              destStopName = pair.destStopName,
              destStopId = pair.destStopId,
              srcLatLong = Just srcLatLong,
              destLatLong = Just destLatLong
            }
        reversePair =
          RoutePair
            { srcStopName = pair.destStopName,
              srcStopId = pair.destStopId,
              destStopName = pair.srcStopName,
              destStopId = pair.srcStopId,
              srcLatLong = Just destLatLong,
              destLatLong = Just srcLatLong
            }
        savedPairs = forwardPair : [reversePair | not (null pairCheck.reverseRouteCodes)]
    pure (pairCheck.forwardRouteCodes <> pairCheck.reverseRouteCodes, savedPairs, pairCheck.numberOfStages)
  pure
    ( L.nub (concatMap (\(routeCodes, _, _) -> routeCodes) results),
      concatMap (\(_, pairs, _) -> pairs) results,
      sum (map (\(_, _, stages) -> stages) results)
    )

stopLatLong :: DIBC.IntegratedBPPConfig -> Text -> Environment.Flow LatLong
stopLatLong integratedBPPConfig stopCode = do
  mbStation <- OTPRest.getStationByGtfsIdAndStopCode stopCode integratedBPPConfig
  let mbStationLatLong = do
        station <- mbStation
        lat <- station.lat
        lon <- station.lon
        pure LatLong {lat, lon}
  case mbStationLatLong of
    Just latLong -> pure latLong
    Nothing -> do
      mappings <- OTPRest.getRouteStopMappingByStopCode stopCode integratedBPPConfig
      ((.stopPoint) <$> listToMaybe mappings) & fromMaybeM (InvalidRequest $ "Missing coordinates for stop " <> stopCode)

loadStudentPass :: Id.Id DM.Merchant -> Id.Id DPass.Pass -> Environment.Flow DPass.Pass
loadStudentPass merchantId passId = do
  pass <- CQPass.findById passId >>= fromMaybeM (PassNotFound passId.getId)
  unless (pass.merchantId == merchantId) $ throwError (PassNotFound passId.getId)
  passType <- CQPassType.findById pass.passTypeId >>= fromMaybeM (PassTypeNotFound pass.passTypeId.getId)
  unless (passType.passEnum == Just DPassType.StudentPass) $ throwError (InvalidRequest $ "Not a student pass: " <> passId.getId)
  pure pass

isAllowedStudentStatus :: DPassOverrideConfig.StudentPassConfig -> Maybe Text -> Bool
isAllowedStudentStatus config = maybe False (\status -> normalise status `elem` map normalise config.allowedStudentStatuses)
  where
    normalise = T.toLower . T.strip

studentPassGetFare ::
  (Maybe (Id.Id DP.Person), Id.Id DM.Merchant) ->
  PassAPI.StudentPassRoutesReq ->
  Environment.Flow PassAPI.StudentPassRoutesResp
studentPassGetFare (mbPersonId, merchantId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "personId")
  rateLimitOptions <- asks (.searchRateLimitOptions)
  checkSlidingWindowLimitWithOptions ("StudentPassGetFare:PersonId:" <> personId.getId) rateLimitOptions
  pass <- loadStudentPass merchantId req.passId
  config <- studentPassConfigFromPass pass
  (_, _, numberOfStages, amount) <- routePairsFare config pass.merchantOperatingCityId req.routePairs
  pure PassAPI.StudentPassRoutesResp {amount, numberOfStages}

routePairsFare :: DPassOverrideConfig.StudentPassConfig -> Id.Id DMOC.MerchantOperatingCity -> [RoutePair] -> Environment.Flow ([Text], [RoutePair], Int, HighPrecMoney)
routePairsFare config merchantOperatingCityId routePairs = do
  let pairs = uniqueRoutePairs routePairs
  when (null pairs || length pairs > config.maxRoutePairs) $
    throwError (StudentPassTooManyRoutePairs config.maxRoutePairs)
  integratedBPPConfig <- studentPassIntegratedBPPConfig merchantOperatingCityId
  (routeIds, savedPairs, stages) <- processRoutePairs integratedBPPConfig pairs
  amount <- studentPassAmount config stages
  pure (routeIds, savedPairs, stages, amount)

saveStudentPassRoutes ::
  (Maybe (Id.Id DP.Person), Id.Id DM.Merchant) ->
  Id.Id DSPD.StudentPassDetails ->
  PassAPI.StudentPassRoutesReq ->
  Environment.Flow PassAPI.StudentPassRoutesResp
saveStudentPassRoutes (mbPersonId, merchantId) detailsId req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "personId")
  rateLimitOptions <- asks (.searchRateLimitOptions)
  checkSlidingWindowLimitWithOptions ("StudentPassRoutes:PersonId:" <> personId.getId) rateLimitOptions
  withLock (rowLockKey personId) 30 $ do
    details <- ownedRow personId merchantId detailsId
    unless (details.lookupStatus == DSPD.LINKED) $ throwError StudentNotEligible
    record <- maybe (pure Nothing) QUMISStudentDetails.findById details.umisStudentDetailsId >>= fromMaybeM StudentNotEligible
    pass <- loadStudentPass merchantId req.passId
    unless (pass.merchantOperatingCityId == details.merchantOperatingCityId) $ throwError (PassNotFound req.passId.getId)
    config <- studentPassConfigFromPass pass
    unless (isAllowedStudentStatus config record.currentStatusOfStudent) $ throwError StudentNotEligible
    (routeIds, savedPairs, stages, amount) <- routePairsFare config details.merchantOperatingCityId req.routePairs
    now <- getCurrentTime
    QStudentPassDetails.updateByPrimaryKey
      details
        { DSPD.routePairs = savedPairs,
          DSPD.applicableRouteIds = Just routeIds,
          DSPD.numberOfStages = Just stages,
          DSPD.updatedAt = now
        }
    pure PassAPI.StudentPassRoutesResp {amount, numberOfStages = stages}

-- The row with the highest stage not above numberOfStages; above every row, the highest row applies.
studentPassAmount :: DPassOverrideConfig.StudentPassConfig -> Int -> Environment.Flow HighPrecMoney
studentPassAmount config numberOfStages = do
  stageFares <- QFRFSStageFare.findAllByFarePolicyId (Id.Id config.stageFarePolicyId)
  stageFare numberOfStages [(row.stage, row.amount) | row <- stageFares]
    & fromMaybeM (InvalidRequest $ "No student pass fare for " <> show numberOfStages <> " stages")

stageFare :: Int -> [(Int, HighPrecMoney)] -> Maybe HighPrecMoney
stageFare numberOfStages fares = snd <$> listToMaybe (L.sortOn (Down . fst) (filter ((<= numberOfStages) . fst) fares))

verifyStudentPass ::
  Meters ->
  Int ->
  [Text] ->
  [LatLong] ->
  Maybe Text ->
  [LatLong] ->
  DPassVerifyTransaction.PassVerifiedStatus
verifyStudentPass thresholdMeters minMatchingStops studentRouteIds studentStops mbBusRouteCode busStops =
  let applicableRouteIds = filter (not . T.null) (map T.strip studentRouteIds)
      primaryMatch = case T.strip <$> mbBusRouteCode of
        Just rc | not (T.null rc) -> rc `elem` applicableRouteIds
        _ -> False
   in if primaryMatch
        then DPassVerifyTransaction.FULLY_VERIFIED
        else
          let isWithinThreshold bus user =
                getMeters (highPrecMetersToMeters (distanceBetweenInMeters bus user)) <= getMeters thresholdMeters
              uniqueStudentStops = L.nubBy (\a b -> a.lat == b.lat && a.lon == b.lon) studentStops
              matches = [(busIdx, userIdx) | (busIdx, bus) <- zip [0 :: Int ..] busStops, (userIdx, user) <- zip [0 :: Int ..] uniqueStudentStops, isWithinThreshold bus user]
              matchingStopCount = min (length (L.nub (map fst matches))) (length (L.nub (map snd matches)))
           in if matchingStopCount >= minMatchingStops
                then DPassVerifyTransaction.PARTIALLY_VERIFIED
                else DPassVerifyTransaction.NOT_VERIFIED

-- No Show: the record is personal data and must never reach a log; ToJSON is for the options cache only.
data UMISStudentResp = UMISStudentResp
  { studentName :: Maybe Text,
    gender :: Maybe Text,
    emailId :: Maybe Text,
    mobileNumber :: Maybe Text,
    communicationPostalAddress :: Maybe Text,
    communicationAddressDistrict :: Maybe Text,
    communicationAddressVillage :: Maybe Text,
    currentStatusOfStudent :: Maybe Text,
    instituteId :: Maybe Text,
    instituteName :: Maybe Text,
    academicYearOfJoining :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON)

type UMISStudentAPI =
  "api"
    :> "ADWD"
    :> "BusPass"
    :> Capture "mobileNumber" Text
    :> Header "Authorization" Text
    :> Get '[JSON] [UMISStudentResp]

umisStudentAPI :: Proxy UMISStudentAPI
umisStudentAPI = Proxy

getUMISConfig :: Id.Id DM.Merchant -> Id.Id DMOC.MerchantOperatingCity -> Environment.Flow DMSC.UMISConfig
getUMISConfig merchantId moid = do
  let serviceName = DMSC.StudentVerificationService DMSC.UMIS
  msc <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = moid.getId, merchantId = merchantId.getId, serviceName = Just serviceName}) (Just (maybeToList <$> CQMSC.findByMerchantOpCityIdAndService merchantId moid serviceName))
      >>= fromMaybeM (StudentVerificationServiceError "UMIS is not configured for this city")
  case msc.serviceConfig of
    DMSC.StudentVerificationServiceConfig config -> pure config
    _ -> throwError (StudentVerificationServiceError "Unexpected service config for UMIS")

-- EL.callAPI', not callAPI: callAPI logs the response body and the URL holding the mobile number.
fetchStudents :: DMSC.UMISConfig -> Text -> Environment.Flow (Either Text [UMISStudentResp])
fetchStudents config mobileNumber = do
  apiKey <- decrypt config.apiKey
  res <-
    Utils.withTryCatch "UMIS:fetchStudents" $
      Utils.measuringDuration (Metrics.addRequestLatency (showBaseUrl config.baseUrl) "umisStudentLookup") $
        EL.callAPI' (Just Utils.defaultHttpManager) config.baseUrl (ET.client umisStudentAPI mobileNumber (Just apiKey))
  case res of
    Left _ -> failWith "UMIS call threw an exception"
    Right (Right students) -> pure (Right students)
    Right (Left err) -> case clientErrorStatus err of
      Just 204 -> pure (Right [])
      mbStatus -> failWith ("UMIS lookup failed, status: " <> maybe "no response" show mbStatus)
  where
    failWith reason = do
      Utils.logError reason
      pure (Left reason)
    clientErrorStatus = \case
      FailureResponse _ resp -> Just (statusOf resp)
      DecodeFailure _ resp -> Just (statusOf resp)
      UnsupportedContentType _ resp -> Just (statusOf resp)
      InvalidContentTypeHeader resp -> Just (statusOf resp)
      ConnectionError _ -> Nothing
    statusOf = statusCode . responseStatusCode

-- Pending OTP for a person; one at a time, keyed by person, never logged.
data StudentPassOtp = StudentPassOtp
  { otp :: Text,
    mobileNumberHash :: DbHash,
    attempts :: Int
  }
  deriving (Generic, FromJSON, ToJSON)

data CachedUMISOption = CachedUMISOption
  { optionId :: Int,
    recordHash :: DbHash,
    student :: UMISStudentResp,
    eligible :: Bool,
    fetchedAt :: Time.UTCTime
  }
  deriving (Generic, FromJSON, ToJSON)

otpKey :: Id.Id DP.Person -> Text
otpKey personId = "StudentPass:Otp:" <> personId.getId

optionsKey :: Id.Id DSPD.StudentPassDetails -> Text
optionsKey detailsId = "StudentPass:UMISOptions:" <> detailsId.getId

rowLockKey :: Id.Id DP.Person -> Text
rowLockKey personId = "StudentPass:RowLock:" <> personId.getId

recordLockKey :: DbHash -> Text
recordLockKey recordHash = "StudentPass:RecordLock:" <> hashText recordHash

-- Fails fast when busy; the TTL must outlast the work so the lock can't expire mid-way.
withLock :: Text -> Int -> Environment.Flow a -> Environment.Flow a
withLock key ttl action =
  Redis.whenWithLockRedisAndReturnValue key ttl action >>= either (const $ throwError StudentPassRequestInProgress) pure

otpLockKey :: Id.Id DP.Person -> Text
otpLockKey personId = "StudentPass:OtpLock:" <> personId.getId

mobileChangesKey :: Id.Id DP.Person -> Text
mobileChangesKey personId = "StudentPass:MobileChanges:" <> personId.getId

hashText :: DbHash -> Text
hashText recordHash = case A.toJSON recordHash of
  A.String hex -> hex
  _ -> ""

optionsCacheSeconds :: Int
optionsCacheSeconds = 600

-- Encrypted with passetto so Redis never holds the records in clear.
cacheOptions :: Id.Id DSPD.StudentPassDetails -> [CachedUMISOption] -> Environment.Flow ()
cacheOptions detailsId options = do
  payload :: Encrypted Text <- encrypt (decodeUtf8 (A.encode options))
  Redis.setExp (optionsKey detailsId) (unEncrypted payload) optionsCacheSeconds

readOptions :: Id.Id DSPD.StudentPassDetails -> Environment.Flow (Maybe [CachedUMISOption])
readOptions detailsId = do
  mbPayload <- Redis.get (optionsKey detailsId)
  forM mbPayload $ \payload -> do
    json <- decrypt (Encrypted payload :: Encrypted Text)
    A.decode (encodeUtf8 json) & fromMaybeM StudentPassOptionsExpired

-- A UMIS record is identified by the student's name and the mobile hash.
recordHashOf :: Maybe Text -> DbHash -> Environment.Flow DbHash
recordHashOf mbName mobileHash = getDbHash (maybe "" (T.toLower . T.strip) mbName <> "|" <> hashText mobileHash)

personAndUMISConfig :: Maybe (Id.Id DP.Person) -> Id.Id DM.Merchant -> Environment.Flow (DP.Person, DMSC.UMISConfig)
personAndUMISConfig mbPersonId merchantId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "personId")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  config <- getUMISConfig merchantId person.merchantOperatingCityId
  pure (person, config)

ownedRow :: Id.Id DP.Person -> Id.Id DM.Merchant -> Id.Id DSPD.StudentPassDetails -> Environment.Flow DSPD.StudentPassDetails
ownedRow personId merchantId detailsId = do
  row <- QStudentPassDetails.findById detailsId >>= fromMaybeM (StudentPassDetailsNotFound detailsId.getId)
  unless (row.personId == personId && row.merchantId == merchantId) $ throwError (StudentPassDetailsNotFound detailsId.getId)
  pure row

-- Deletes the row's UMIS record unless another row links it.
releaseUMISRecord :: DSPD.StudentPassDetails -> Environment.Flow ()
releaseUMISRecord row = whenJust row.umisStudentDetailsId $ \umisId -> do
  mbLinker <- QStudentPassDetails.findByUmisStudentDetailsId (Just umisId)
  when (maybe True ((== row.id) . (.id)) mbLinker) $ QUMISStudentDetails.deleteById umisId

countMobileChange :: DMSC.UMISConfig -> Id.Id DP.Person -> Environment.Flow ()
countMobileChange config personId =
  unlessM (slidingWindowLimiter (mobileChangesKey personId) config.maxMobileChanges (config.mobileChangeWindowDays * 86400)) $
    throwError (StudentPassMobileLimitReached config.maxMobileChanges)

sendStudentPassOtp :: (Maybe (Id.Id DP.Person), Id.Id DM.Merchant) -> PassAPI.StudentPassSendOtpReq -> Environment.Flow APISuccess
sendStudentPassOtp (mbPersonId, merchantId) req = do
  (person, config) <- personAndUMISConfig mbPersonId merchantId
  checkSlidingWindowLimitWithOptions ("StudentPass:sendOtp:" <> person.id.getId <> ":hitsCount") config.sendOtpRateLimit
  unless (T.length req.mobileNumber == 10 && T.all isDigit req.mobileNumber) $ throwError (InvalidRequest "Invalid mobile number")
  mobileHash <- getDbHash req.mobileNumber
  smsCfg <- asks (.smsCfg)
  otp <- maybe Utils.generateOTPCode pure ((show <$> useFakeSms smsCfg) <|> person.useFakeOtp)
  withLock (otpLockKey person.id) 10 $ Redis.setExp (otpKey person.id) (StudentPassOtp otp mobileHash 0) config.otpExpirySeconds
  SOTP.sendOTP SOTP.SMS otp person.id merchantId person.merchantOperatingCityId person.language (Just (fromMaybe "+91" person.mobileCountryCode)) (Just req.mobileNumber) Nothing Nothing Nothing Nothing
  pure Success

-- The row changes only here, after the OTP matches: a new number overwrites it and clears the link and routes.
verifyStudentPassOtp :: (Maybe (Id.Id DP.Person), Id.Id DM.Merchant) -> PassAPI.StudentPassVerifyOtpReq -> Environment.Flow PassAPI.StudentPassVerifyOtpResp
verifyStudentPassOtp (mbPersonId, merchantId) req = do
  (person, config) <- personAndUMISConfig mbPersonId merchantId
  mobileHash <- getDbHash req.mobileNumber
  withLock (otpLockKey person.id) 10 $ do
    stored <- (Redis.get (otpKey person.id) :: Environment.Flow (Maybe StudentPassOtp)) >>= fromMaybeM StudentPassOtpNotVerified
    unless (stored.mobileNumberHash == mobileHash) $ throwError StudentPassOtpNotVerified
    when (stored.otp /= req.otp) $ do
      checkSlidingWindowLimitWithOptions ("StudentPass:verifyOtp:" <> person.id.getId <> ":hitsCount") config.verifyOtpFailureRateLimit
      let attempts = stored.attempts + 1
      remaining <- Redis.ttl (otpKey person.id)
      when (remaining <= 0) $ Redis.del (otpKey person.id) >> throwError StudentPassOtpNotVerified
      if attempts >= config.otpMaxAttempts
        then Redis.del (otpKey person.id) >> throwError StudentPassOtpAttemptsExceeded
        else do
          Redis.setExp (otpKey person.id) (StudentPassOtp stored.otp stored.mobileNumberHash attempts) (fromIntegral remaining)
          throwError StudentPassInvalidOtp
    withLock (rowLockKey person.id) 10 $ verifiedRow config person merchantId mobileHash req.mobileNumber

verifiedRow :: DMSC.UMISConfig -> DP.Person -> Id.Id DM.Merchant -> DbHash -> Text -> Environment.Flow PassAPI.StudentPassVerifyOtpResp
verifiedRow config person merchantId mobileHash mobileNumber = do
  Redis.del (otpKey person.id)
  mbRow <- QStudentPassDetails.findByPersonId person.id
  case mbRow of
    Just row | row.mobileNumber.hash == mobileHash -> pure (PassAPI.StudentPassVerifyOtpResp row.id)
    _ -> do
      countMobileChange config person.id
      now <- getCurrentTime
      encryptedMobile <- encrypt mobileNumber
      case mbRow of
        Nothing -> do
          rowId <- Utils.generateGUID
          QStudentPassDetails.create
            DSPD.StudentPassDetails
              { id = rowId,
                personId = person.id,
                mobileNumber = encryptedMobile,
                lookupStatus = DSPD.OTP_VERIFIED,
                umisStudentDetailsId = Nothing,
                routePairs = [],
                applicableRouteIds = Nothing,
                numberOfStages = Nothing,
                merchantId = merchantId,
                merchantOperatingCityId = person.merchantOperatingCityId,
                createdAt = now,
                updatedAt = now
              }
          pure (PassAPI.StudentPassVerifyOtpResp rowId)
        Just row -> do
          releaseUMISRecord row
          Redis.del (optionsKey row.id)
          QStudentPassDetails.updateByPrimaryKey
            row{DSPD.mobileNumber = encryptedMobile,
                DSPD.lookupStatus = DSPD.OTP_VERIFIED,
                DSPD.umisStudentDetailsId = Nothing,
                DSPD.routePairs = [],
                DSPD.applicableRouteIds = Nothing,
                DSPD.numberOfStages = Nothing,
                DSPD.updatedAt = now
               }
          pure (PassAPI.StudentPassVerifyOtpResp row.id)

-- Without a passId every option is eligible; routes, select and renewal still check the status.
getUMISRecords :: (Maybe (Id.Id DP.Person), Id.Id DM.Merchant) -> Id.Id DSPD.StudentPassDetails -> Maybe (Id.Id DPass.Pass) -> Environment.Flow [PassAPI.StudentPassUMISOption]
getUMISRecords (mbPersonId, merchantId) detailsId mbPassId = do
  (person, config) <- personAndUMISConfig mbPersonId merchantId
  checkSlidingWindowLimitWithOptions ("StudentPass:umisRecords:" <> person.id.getId <> ":hitsCount") config.umisRecordsRateLimit
  mbPassConfig <- forM mbPassId (loadStudentPass merchantId >=> studentPassConfigFromPass)
  httpTimeoutMs <- asks (.httpClientOptions.timeoutMs)
  withLock (rowLockKey person.id) (httpTimeoutMs `div` 1000 + 10) $ do
    row <- ownedRow person.id merchantId detailsId
    mobileNumber <- decrypt row.mobileNumber
    students <- fetchStudents config mobileNumber >>= either (throwError . StudentVerificationServiceError) pure
    now <- getCurrentTime
    if null students
      then do
        Redis.del (optionsKey row.id)
        unless (row.lookupStatus == DSPD.LINKED) $ do
          releaseUMISRecord row
          QStudentPassDetails.updateByPrimaryKey
            row{DSPD.lookupStatus = DSPD.UMIS_NOT_FOUND,
                DSPD.umisStudentDetailsId = Nothing,
                DSPD.routePairs = [],
                DSPD.applicableRouteIds = Nothing,
                DSPD.numberOfStages = Nothing,
                DSPD.updatedAt = now
               }
        pure []
      else do
        when (row.lookupStatus == DSPD.UMIS_NOT_FOUND) $
          QStudentPassDetails.updateByPrimaryKey row {DSPD.lookupStatus = DSPD.OTP_VERIFIED, DSPD.updatedAt = now}
        hashed <- forM students $ \student -> (,student) <$> recordHashOf student.studentName row.mobileNumber.hash
        let cached =
              [ CachedUMISOption {optionId, recordHash, student, eligible, fetchedAt = now}
                | (optionId, (recordHash, student)) <- zip [0 ..] (L.sortOn (hashText . fst) hashed),
                  let eligible = maybe True (\passConfig -> isAllowedStudentStatus passConfig student.currentStatusOfStudent) mbPassConfig
              ]
        cacheOptions row.id cached
        forM cached $ \option -> do
          linkStatus <- recordLinkStatus row option.recordHash
          pure (umisOption linkStatus option)

recordLinkStatus :: DSPD.StudentPassDetails -> DbHash -> Environment.Flow PassAPI.StudentPassLinkStatus
recordLinkStatus row recordHash = do
  mbRecord <- QUMISStudentDetails.findByRecordHash recordHash
  mbLinker <- maybe (pure Nothing) (QStudentPassDetails.findByUmisStudentDetailsId . Just . (.id)) mbRecord
  pure $ case mbLinker of
    Nothing -> PassAPI.NOT_LINKED
    Just linker | linker.id == row.id -> PassAPI.LINKED_TO_YOU
    Just _ -> PassAPI.LINKED_TO_OTHER

-- A record linked to someone else shows only the name.
umisOption :: PassAPI.StudentPassLinkStatus -> CachedUMISOption -> PassAPI.StudentPassUMISOption
umisOption linkStatus option =
  PassAPI.StudentPassUMISOption
    { optionId = option.optionId,
      linkStatus,
      eligible = option.eligible && linkStatus /= PassAPI.LINKED_TO_OTHER,
      studentName = option.student.studentName,
      currentStatusOfStudent = if linkStatus == PassAPI.LINKED_TO_OTHER then Nothing else textAsReceived <$> option.student.currentStatusOfStudent
    }

-- The record comes from the options cache, never from the client; the lock on recordHash stops two accounts linking it at once.
confirmUMISRecord :: (Maybe (Id.Id DP.Person), Id.Id DM.Merchant) -> Id.Id DSPD.StudentPassDetails -> Int -> Environment.Flow APISuccess
confirmUMISRecord (mbPersonId, merchantId) detailsId optionId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "personId")
  withLock (rowLockKey personId) 10 $ do
    row <- ownedRow personId merchantId detailsId
    when (row.lookupStatus == DSPD.UMIS_NOT_FOUND) $ throwError StudentPassOptionsExpired
    cached <- readOptions row.id >>= fromMaybeM StudentPassOptionsExpired
    option <- find ((== optionId) . (.optionId)) cached & fromMaybeM StudentPassOptionsExpired
    unless option.eligible $ throwError StudentNotEligible
    withLock (recordLockKey option.recordHash) 10 $ do
      mbRecord <- QUMISStudentDetails.findByRecordHash option.recordHash
      mbLinker <- maybe (pure Nothing) (QStudentPassDetails.findByUmisStudentDetailsId . Just . (.id)) mbRecord
      whenJust mbLinker $ \linker -> unless (linker.id == row.id) $ throwError StudentPassRecordAlreadyLinked
      whenJust mbRecord $ \saved -> when (saved.lastFetchedAt > option.fetchedAt) $ throwError StudentPassOptionsExpired
      record <- upsertUMISRecord row option.recordHash option.student option.fetchedAt mbRecord
      now <- getCurrentTime
      let sameRecord = row.umisStudentDetailsId == Just record.id
      unless sameRecord $ releaseUMISRecord row
      QStudentPassDetails.updateByPrimaryKey
        row{DSPD.umisStudentDetailsId = Just record.id,
            DSPD.lookupStatus = DSPD.LINKED,
            DSPD.routePairs = if sameRecord then row.routePairs else [],
            DSPD.applicableRouteIds = if sameRecord then row.applicableRouteIds else Nothing,
            DSPD.numberOfStages = if sameRecord then row.numberOfStages else Nothing,
            DSPD.updatedAt = now
           }
  pure Success

upsertUMISRecord :: DSPD.StudentPassDetails -> DbHash -> UMISStudentResp -> Time.UTCTime -> Maybe DUMIS.UMISStudentDetails -> Environment.Flow DUMIS.UMISStudentDetails
upsertUMISRecord row recordHash student fetchedAt mbRecord = do
  now <- getCurrentTime
  emailId <- mapM encrypt student.emailId
  recordId <- maybe Utils.generateGUID (pure . (.id)) mbRecord
  let record =
        DUMIS.UMISStudentDetails
          { id = recordId,
            recordHash,
            studentName = student.studentName,
            gender = student.gender,
            emailId = emailId,
            communicationPostalAddress = student.communicationPostalAddress,
            communicationAddressDistrict = student.communicationAddressDistrict,
            communicationAddressVillage = student.communicationAddressVillage,
            currentStatusOfStudent = student.currentStatusOfStudent,
            instituteId = student.instituteId,
            instituteName = student.instituteName,
            academicYearOfJoining = student.academicYearOfJoining,
            lastFetchedAt = fetchedAt,
            merchantId = row.merchantId,
            merchantOperatingCityId = row.merchantOperatingCityId,
            createdAt = maybe now (.createdAt) mbRecord,
            updatedAt = now
          }
  maybe (QUMISStudentDetails.create record) (const $ QUMISStudentDetails.updateByPrimaryKey record) mbRecord
  pure record

studentPassDetailsEntity :: DSPD.StudentPassDetails -> DUMIS.UMISStudentDetails -> PassAPI.StudentPassDetailsAPIEntity
studentPassDetailsEntity row record =
  PassAPI.StudentPassDetailsAPIEntity
    { id = row.id,
      status = row.lookupStatus,
      studentName = record.studentName,
      instituteName = record.instituteName,
      currentStatusOfStudent = textAsReceived <$> record.currentStatusOfStudent,
      routePairs = row.routePairs,
      numberOfStages = row.numberOfStages
    }

data StudentPassTerm = StudentPassTerm
  { detailsId :: Id.Id DSPD.StudentPassDetails,
    amount :: HighPrecMoney,
    numberOfStages :: Int,
    routePairs :: [RoutePair],
    applicableRouteIds :: [Text],
    dailyLimit :: Int
  }

isStudentPassType :: DPass.Pass -> Environment.Flow Bool
isStudentPassType pass = do
  mbPassType <- CQPassType.findById pass.passTypeId
  pure ((mbPassType >>= (.passEnum)) == Just DPassType.StudentPass)

linkedRowAndRecord :: Id.Id DP.Person -> DPass.Pass -> Environment.Flow (DSPD.StudentPassDetails, DUMIS.UMISStudentDetails)
linkedRowAndRecord personId pass = do
  row <- QStudentPassDetails.findByPersonId personId >>= fromMaybeM StudentNotEligible
  unless (row.lookupStatus == DSPD.LINKED && row.merchantId == pass.merchantId) $ throwError StudentNotEligible
  record <- maybe (pure Nothing) QUMISStudentDetails.findById row.umisStudentDetailsId >>= fromMaybeM StudentNotEligible
  pure (row, record)

termFromRow :: DPassOverrideConfig.StudentPassConfig -> DSPD.StudentPassDetails -> Environment.Flow StudentPassTerm
termFromRow config row = do
  stages <- row.numberOfStages & fromMaybeM StudentPassRoutesNotSet
  when (null row.routePairs) $ throwError StudentPassRoutesNotSet
  when (length (uniqueRoutePairs row.routePairs) > config.maxRoutePairs) $ throwError (StudentPassTooManyRoutePairs config.maxRoutePairs)
  amount <- studentPassAmount config stages
  pure
    StudentPassTerm
      { detailsId = row.id,
        amount,
        numberOfStages = stages,
        routePairs = row.routePairs,
        applicableRouteIds = fromMaybe [] row.applicableRouteIds,
        dailyLimit = length row.routePairs
      }

-- The listing: eligible when LINKED with an allowed status; the stage fare once routes are saved, else pass.amount. Details only for a LINKED row.
studentPassListing :: Id.Id DP.Person -> DPass.Pass -> Environment.Flow (Bool, HighPrecMoney, Maybe PassAPI.StudentPassDetailsAPIEntity)
studentPassListing personId pass = do
  res <- Utils.withTryCatch "StudentPass:listing" $ do
    config <- studentPassConfigFromPass pass
    (row, record) <- linkedRowAndRecord personId pass
    let details = Just (studentPassDetailsEntity row record)
    if not (isAllowedStudentStatus config record.currentStatusOfStudent)
      then pure (False, pass.amount, details)
      else do
        amount <- if null row.routePairs then pure pass.amount else (.amount) <$> termFromRow config row
        pure (True, amount, details)
  pure $ case res of
    Left _ -> (False, pass.amount, Nothing)
    Right listing -> listing

-- calculateFare: the saved record, no UMIS call.
studentPassTerm :: Id.Id DP.Person -> DPass.Pass -> Environment.Flow StudentPassTerm
studentPassTerm personId pass = do
  config <- studentPassConfigFromPass pass
  (row, record) <- linkedRowAndRecord personId pass
  unless (isAllowedStudentStatus config record.currentStatusOfStudent) $ throwError StudentNotEligible
  termFromRow config row

-- Select, first purchase or renewal: UMIS is asked again unless fetched in the last 10 minutes; UMIS down uses the saved record.
resolveStudentPassTerm :: DP.Person -> DPass.Pass -> Environment.Flow StudentPassTerm
resolveStudentPassTerm person pass = do
  config <- studentPassConfigFromPass pass
  httpTimeoutMs <- asks (.httpClientOptions.timeoutMs)
  withLock (rowLockKey person.id) (httpTimeoutMs `div` 1000 + 10) $ do
    (row, record) <- linkedRowAndRecord person.id pass
    now <- getCurrentTime
    mbRecord <-
      if Time.diffUTCTime now record.lastFetchedAt < fromIntegral optionsCacheSeconds
        then pure (Just record)
        else refreshRecord row record
    case mbRecord of
      Just fresh
        | isAllowedStudentStatus config fresh.currentStatusOfStudent -> termFromRow config row
        | otherwise -> throwError StudentNotEligible
      Nothing -> do
        QStudentPassDetails.updateByPrimaryKey row {DSPD.lookupStatus = DSPD.INELIGIBLE, DSPD.updatedAt = now}
        throwError StudentNotEligible

-- Nothing when UMIS no longer has the linked record.
refreshRecord :: DSPD.StudentPassDetails -> DUMIS.UMISStudentDetails -> Environment.Flow (Maybe DUMIS.UMISStudentDetails)
refreshRecord row record = do
  umisConfig <- getUMISConfig row.merchantId row.merchantOperatingCityId
  mobileNumber <- decrypt row.mobileNumber
  fetchStudents umisConfig mobileNumber >>= \case
    Left _ -> pure (Just record)
    Right students -> do
      hashed <- forM students $ \student -> (,student) <$> recordHashOf student.studentName row.mobileNumber.hash
      now <- getCurrentTime
      forM (snd <$> find ((== record.recordHash) . fst) hashed) $ \student ->
        upsertUMISRecord row record.recordHash student now (Just record)

-- One activation per saved route pair per IST day; a transaction is saved only when the bus is on the routes.
activateStudentPass ::
  DPurchasedPass.PurchasedPass ->
  Time.UTCTime ->
  Maybe Text ->
  [NandiTypes.RouteStopMappingInMemoryServer] ->
  (DPassVerifyTransaction.PassVerifiedStatus -> Environment.Flow ()) ->
  Environment.Flow ()
activateStudentPass purchasedPass istTime mbBusRouteCode routeStopMapping saveTransaction = do
  let today = Time.utctDay istTime
  payment <-
    QPurchasedPassPayment.findAllByPurchasedPassIdAndStatus Nothing Nothing purchasedPass.id [DPurchasedPass.Active] today
      >>= fromMaybeM (PurchasedPassPaymentNotFound purchasedPass.id.getId) . find ((<= today) . (.startDate))
  routePairs <- payment.studentRoutePairs & fromMaybeM StudentPassRoutesNotSet
  when (null routePairs) $ throwError StudentPassRoutesNotSet
  passId <- payment.passId & fromMaybeM (PassNotFound purchasedPass.id.getId)
  config <- CQPass.findById passId >>= fromMaybeM (PassNotFound passId.getId) >>= studentPassConfigFromPass
  let limit = length routePairs
      studentStops = concatMap (\pair -> catMaybes [pair.srcLatLong, pair.destLatLong]) routePairs
      status =
        verifyStudentPass
          (Meters config.distanceThresholdMeters)
          config.minMatchingStops
          (fromMaybe [] payment.studentApplicableRouteIds)
          studentStops
          mbBusRouteCode
          (map (.stopPoint) routeStopMapping)
      countKey = "StudentPass:Activations:" <> payment.id.getId <> ":" <> show today
      ttl = activationTtl istTime
  withLock ("StudentPass:ActivationLock:" <> payment.id.getId) 10 $ do
    used <- fromMaybe 0 <$> (Redis.get countKey :: Environment.Flow (Maybe Int))
    when (used >= limit) $ throwError (StudentPassActivationLimitReached limit)
    when (status == DPassVerifyTransaction.NOT_VERIFIED) $ throwError StudentPassRouteNotAdherent
    void $ Redis.incr countKey
    Redis.expire countKey ttl
    Utils.withTryCatch "StudentPass:activation" (saveTransaction status) >>= \case
      Left err -> Redis.decr countKey >> throwM err
      Right () -> pure ()

-- Seconds until an hour after the next IST midnight; istTime is the IST wall clock as a UTCTime.
activationTtl :: Time.UTCTime -> Int
activationTtl istTime = 86400 - floor (Time.utctDayTime istTime) + 3600
