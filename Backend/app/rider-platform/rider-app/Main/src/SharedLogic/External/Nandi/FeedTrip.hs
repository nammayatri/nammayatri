-- | One trip of a GTFS feed as GIMS serves it now: GET /trip/{trip_id}?gtfs_id=<feed>. A feed whose trips live in the GTFS
-- editor answers with what is committed there.
module SharedLogic.External.Nandi.FeedTrip
  ( FeedTrip (..),
    FeedTripCall (..),
    getFeedTrip,
  )
where

import qualified EulerHS.Types as ET
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error
import Kernel.Utils.Common
import Network.HTTP.Types (statusCode)
import Servant (Capture, Get, JSON, QueryParam, (:>))
import Servant.Client (ClientError (FailureResponse), responseStatusCode)
import SharedLogic.External.Nandi.Types (StopInfo)

-- | stops and schedule are the same calls, in driving order.
data FeedTrip = FeedTrip
  { tripId :: Text,
    routeId :: Text, -- <feed>:<route>
    stops :: [StopInfo],
    schedule :: [FeedTripCall]
  }
  deriving (Show, Generic, FromJSON, ToJSON)

-- | Scheduled times, in seconds after the service day's midnight.
data FeedTripCall = FeedTripCall {stopCode :: Text, arrivalTime :: Maybe Int, departureTime :: Maybe Int}
  deriving (Show, Generic, FromJSON, ToJSON)

type FeedTripAPI = "trip" :> Capture "trip_id" Text :> QueryParam "gtfs_id" Text :> Get '[JSON] FeedTrip

feedTripAPI :: Proxy FeedTripAPI
feedTripAPI = Proxy

feedTripClient :: Text -> Maybe Text -> ET.EulerClient FeedTrip
feedTripClient = ET.client feedTripAPI

-- | Nothing when the feed has no such trip. Any other failure is thrown: a trip is never taken for deleted because GIMS could
-- not answer.
getFeedTrip :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> m (Maybe FeedTrip)
getFeedTrip baseUrl gtfsId trip =
  withShortRetry $
    callAPI baseUrl (feedTripClient trip (Just gtfsId)) "getFeedTrip" feedTripAPI >>= \case
      Right found -> pure (Just found)
      Left (FailureResponse _ res) | statusCode (responseStatusCode res) == 404 -> pure Nothing
      Left err -> throwError $ ExternalAPICallError (Just "UNABLE_TO_CALL_GIMS_TRIP_API") baseUrl err
