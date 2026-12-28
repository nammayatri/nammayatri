module Domain.Action.UI.DriverOnboarding.CourtRecordCheck
  ( runCourtRecordCheck,
    onVerifyCRC,
    onVerifyCRCError,
    reportUrl,
  )
where

import qualified AWS.S3 as S3
import Control.Applicative ((<|>))
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text as T
import Data.Time (utctDay)
import qualified Domain.Types.DriverIdentityInfo as DDII
import qualified Domain.Types.DriverInformation as Fields
import qualified Domain.Types.DriverPanCard as Fields
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as Person
import Environment
import qualified EulerHS.Language as L
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Verification.Interface.Types as VI
import qualified Kernel.External.Verification.Types as VT
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.TLS as Http
import qualified Network.HTTP.Types as HttpTypes
import qualified SharedLogic.DriverIdentityInfo as DIInfo
import qualified Storage.Queries.DriverIdentityInfo as QDII
import qualified Storage.Queries.DriverInformationExtra as QDI
import qualified Storage.Queries.DriverPanCard as QPanCard
import qualified Tools.Verification as Verification

runCourtRecordCheck :: Person.Person -> DMOC.MerchantOperatingCity -> Flow ()
runCourtRecordCheck person merchantOpCity = do
  mbDriverInfo <- QDI.findById (cast person.id)
  whenJust mbDriverInfo $ \driverInfo -> do
    mbIdentityInfoPre <- QDII.findByDriverId person.id
    when (isNothing mbIdentityInfoPre) $
      Redis.withWaitAndLockRedis (DIInfo.driverIdentityInfoLockKey person.id) 10 50000 $ do
        mbExisting <- QDII.findByDriverId person.id
        when (isNothing mbExisting) $
          void $ DIInfo.upsertDriverIdentityInfo mbExisting person.id person.merchantId merchantOpCity.id driverInfo Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    mbIdentityInfo <- QDII.findByDriverId person.id
    -- skip only when a successful result is already stored; a stored error should still retry
    if isJust (mbIdentityInfo >>= (.courtRecord) >>= (.result))
      then logInfo $ "CourtRecordCheck: court record already present for driver " <> person.id.getId <> ", skipping submit"
      else do
        mbPanCard <- QPanCard.findByDriverId person.id
        mbPanFromInfo <- mapM decrypt driverInfo.panNumber
        mbPanFromCard <- mapM (decrypt . (.panCardNumber)) mbPanCard
        let driverName = person.firstName <> maybe "" (" " <>) person.lastName
            mbDob = (utctDay <$> driverInfo.driverDob) <|> (utctDay <$> (mbPanCard >>= (.driverDob)))
            mbPanNumber = mbPanFromInfo <|> mbPanFromCard
            mbAddress = mbIdentityInfo >>= (.address)
            req =
              VI.VerifyCRCReq
                { name = driverName,
                  fatherName = Nothing,
                  dob = mbDob,
                  address = mbAddress,
                  panNumber = mbPanNumber,
                  entityType = VT.Individual,
                  driverId = person.id.getId
                }
        result <- withTryCatch "courtRecordCheck:submit" $ Verification.verifyCRCAsync person.merchantId merchantOpCity.id req
        case result of
          Right resp -> logInfo $ "CourtRecordCheck: submitted CRC for driver " <> person.id.getId <> " requestId=" <> resp.requestId
          Left err -> do
            logError $ "CourtRecordCheck: submit failed for driver " <> person.id.getId <> ": " <> show err
            onVerifyCRCError person.id (show err)

onVerifyCRC :: Id Person.Person -> VT.CRCVerificationResponse -> Flow ()
onVerifyCRC driverId crcOutput = do
  QDII.updateCourtRecord (Just $ storedResult Nothing) driverId
  logInfo $ "CourtRecordCheck: stored court record for driver " <> driverId.getId
  -- Copied in the background so Idfy's webhook doesn't wait on the download.
  whenJust crcOutput.reportDownloadLink $ \reportLink ->
    fork "courtRecordCheck:keepReport" $ do
      mbReportFilePath <- keepReport driverId reportLink
      whenJust mbReportFilePath $ \reportFilePath -> QDII.updateCourtRecord (Just $ storedResult (Just reportFilePath)) driverId
  where
    storedResult reportFilePath = DDII.CourtRecordResult {result = Just crcOutput, errorMessage = Nothing, reportFilePath}

onVerifyCRCError :: Id Person.Person -> Text -> Flow ()
onVerifyCRCError driverId errMsg = do
  QDII.updateCourtRecord (Just DDII.CourtRecordResult {result = Nothing, errorMessage = Just errMsg, reportFilePath = Nothing}) driverId
  logInfo $ "CourtRecordCheck: stored court record error for driver " <> driverId.getId

-- | Idfy's report link expires a day after the check, so the report is copied to our storage while the link still works.
keepReport :: Id Person.Person -> Text -> Flow (Maybe Text)
keepReport driverId reportLink = do
  res <- withTryCatch "courtRecordCheck:keepReport" $ do
    report <- downloadReport reportLink
    filePath <- S3.createFilePath "/court-record-report/" ("driver-" <> driverId.getId) S3.PDF ".pdf"
    S3.putRaw (T.unpack filePath) (BSL.toStrict report) "application/pdf"
    pure filePath
  case res of
    Right filePath -> pure (Just filePath)
    Left err -> do
      logError $ "CourtRecordCheck: could not keep the report for driver " <> driverId.getId <> ": " <> describeError err
      pure Nothing

-- | The error without the request: its query string is the signed report link.
describeError :: SomeException -> Text
describeError e = case fromException e of
  Just (Http.HttpExceptionRequest _ content) -> T.takeWhile (/= ' ') (show content)
  Just (Http.InvalidUrlException _ _) -> "invalid URL"
  Nothing -> show e

downloadReport :: Text -> Flow BSL.ByteString
downloadReport reportLink = do
  response <- L.runIO $ do
    manager <- Http.getGlobalManager
    request <- Http.parseRequest (T.unpack reportLink)
    Http.httpLbs request {Http.responseTimeout = Http.responseTimeoutMicro (reportDownloadTimeoutSeconds * 1000000)} manager
  let status = HttpTypes.statusCode (Http.responseStatus response)
  unless (status == 200) $ throwError (InternalError $ "Court record report download returned HTTP " <> show status)
  pure (Http.responseBody response)

reportDownloadTimeoutSeconds :: Int
reportDownloadTimeoutSeconds = 20

-- | Our copy of the report, signed only when asked for; a check from before reports were kept has only Idfy's link.
reportUrl :: DDII.CourtRecordResult -> Flow (Maybe Text)
reportUrl courtRecord = case courtRecord.reportFilePath of
  Just filePath -> Just <$> S3.generateDownloadUrl (T.unpack filePath) reportUrlExpiry
  Nothing -> pure (courtRecord.result >>= (.reportDownloadLink))

reportUrlExpiry :: Seconds
reportUrlExpiry = 300
