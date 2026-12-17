-- | Number plates through Internal-OCR, which is in-cluster only. Waiting here, a few ms from the service,
-- costs a few in-cluster polls instead of one mobile round trip per poll from the marshal's device.
module SharedLogic.PlateOcr (readPlate) where

import Data.Aeson (object, withObject, (.:), (.:?), (.=))
import qualified EulerHS.Types as ET
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error
import Kernel.Utils.Common
import Servant hiding (throwError)

type SubmitAPI = "numberPlate" :> ReqBody '[JSON] Value :> Post '[JSON] Job

type ResultAPI = "numberPlate" :> Capture "sessionId" Text :> Get '[JSON] Job

-- | Both answers: the submit's {sessionId, status = accepted} and the poll's NumberPlateResult.
data Job = Job {sessionId :: Text, status :: Text, plateNumber :: Maybe Text, confidence :: Maybe Double, failure :: Maybe Text}
  deriving (Generic, ToJSON)

instance FromJSON Job where
  parseJSON = withObject "NumberPlateResult" $ \o -> do
    extracted <- o .:? "extractedData"
    Job <$> o .: "sessionId" <*> o .: "status"
      <*> maybe (pure Nothing) (.:? "plateNumber") extracted
      <*> maybe (pure Nothing) (.:? "confidence") extracted
      <*> o .:? "error"

pollEveryMs, pollLimit :: Int
pollEveryMs = 100
pollLimit = 80 -- 8 s; the scanner tries again with a fresh frame

-- | The plate in a camera frame (base64 JPEG), Nothing when the frame has no readable plate.
readPlate :: (HasCallStack, CoreMetrics m, MonadFlow m, MonadReader r m, HasRequestId r) => BaseUrl -> Text -> m (Maybe Text, Maybe Double)
readPlate url image = do
  started <- getCurrentTime
  job <- ocr url (ET.client (Proxy @SubmitAPI) $ object ["image" .= image]) "submit" (Proxy @SubmitAPI)
  done <- poll job.sessionId pollLimit
  took <- (`diffUTCTime` started) <$> getCurrentTime
  logInfo $ "Plate OCR " <> job.sessionId <> " took " <> show took
  pure (done.plateNumber >>= \p -> if p == "" then Nothing else Just p, done.confidence)
  where
    poll sid n = do
      threadDelayMilliSec (Milliseconds pollEveryMs)
      job <- ocr url (ET.client (Proxy @ResultAPI) sid) "result" (Proxy @ResultAPI)
      case job.status of
        "processing"
          | n > 1 -> poll sid (n - 1)
          | otherwise -> throwError $ InternalError "Internal-OCR took longer than 8 s"
        "done" -> pure job
        _ -> throwError . InternalError $ "Internal-OCR could not read the plate: " <> fromMaybe "no reason given" job.failure

ocr :: CallAPI' m r api Job Job
ocr url req name proxy = callAPI url req ("plateOcr:" <> name) proxy >>= fromEitherM (\e -> InternalError $ "Internal-OCR " <> name <> " failed: " <> show e)
