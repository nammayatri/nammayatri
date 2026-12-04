{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.CallBPPInternal where

import API.Types.UI.FavouriteDriver
import qualified API.Types.UI.RideFeedback as RideFeedbackAPI
import qualified Dashboard.Common.Merchant as DM
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as LBS
import qualified Data.HashMap.Strict as HM
import Data.Text as T hiding (filter, map)
import Data.Time.Calendar (Day)
import Domain.Types.Common
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.FeedbackForm as DFF
import Domain.Types.Merchant
import qualified Domain.Types.RefereeLink as LibTypes
import qualified Domain.Types.Ride as DRide
import EulerHS.Types (EulerClient, client)
import IssueManagement.Common (IssueReportType)
import Kernel.External.Encryption (DbHash)
import Kernel.External.Maps.Types
import qualified Kernel.External.Maps.Types as Maps
import Kernel.External.Slack.Types
import Kernel.External.Types (Language)
import Kernel.Prelude
import Kernel.ServantMultipart
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id (Id)
import Kernel.Utils.Common hiding (Error)
import qualified Kernel.Utils.Servant.Client as EC
import Lib.Queries.SpecialLocation (SpecialLocationFull)
import qualified Lib.Types.SpecialLocation as SL
import Servant hiding (throwError)
import qualified SharedLogic.RideFeedback.Types as RideFeedback
import Tools.Metrics (CoreMetrics)

-- import Kernel.Types.Common
-- import Domain.Types.ServiceTierType
-- import Domain.Types.Trip

data RefereeLinkInfoReq = RefereeLinkInfoReq
  { referralCode :: Text,
    customerMobileNumber :: Text,
    customerMobileCountryCode :: Text,
    isMultipleDeviceIdExist :: Maybe Bool,
    alreadyReferred :: Maybe Bool,
    shareReferrerInfo :: Maybe Bool,
    merchantOperatingCityId :: Text,
    refereeLocation :: Maybe LatLong
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

type LinkRefereeAPI =
  "internal"
    :> Capture "merchantId" Text
    :> "referee"
    :> Header "token" Text
    :> ReqBody '[JSON] RefereeLinkInfoReq
    :> Post '[JSON] LibTypes.LinkRefereeRes

linkRefereeClient :: Text -> Maybe Text -> RefereeLinkInfoReq -> EulerClient LibTypes.LinkRefereeRes
linkRefereeClient = client likeRefereeApi

likeRefereeApi :: Proxy LinkRefereeAPI
likeRefereeApi = Proxy

linkReferee ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  Text ->
  Text ->
  Text ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe LatLong ->
  m LibTypes.LinkRefereeRes
linkReferee apiKey internalUrl driverMerchantId driverMerchantOperatingCityId referralCode phoneNumber countryCode isMultipleDeviceIdExist alreadyReferred shareReferrerInfo mbCustomerLocation = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (linkRefereeClient driverMerchantId (Just apiKey) buildLinkRefereeReq) "LinkReferee" likeRefereeApi
  where
    buildLinkRefereeReq = do
      RefereeLinkInfoReq
        { customerMobileNumber = phoneNumber,
          customerMobileCountryCode = countryCode,
          merchantOperatingCityId = driverMerchantOperatingCityId,
          refereeLocation = mbCustomerLocation,
          ..
        }

type CallCustomerFCMAPI =
  "internal"
    :> Capture "rideId" Text
    :> "callCustomerFCM"
    :> Header "token" Text
    :> Post '[JSON] APISuccess

callCustomerFCMClient :: Text -> Maybe Text -> EulerClient APISuccess
callCustomerFCMClient = client callCustomerFCMApi

callCustomerFCMApi :: Proxy CallCustomerFCMAPI
callCustomerFCMApi = Proxy

-- Toll Charge Approval Decision API (BAP -> BPP): relays the rider's approve/reject decision
-- on a driver-declared toll charge back to the ride's own BPP.

type SubmitTollChargeApprovalDecisionAPI =
  "internal"
    :> Capture "rideId" Text
    :> "tollChargeApproval"
    :> Header "token" Text
    :> ReqBody '[JSON] TollChargeApprovalDecisionReq
    :> Post '[JSON] APISuccess

data TollChargeApprovalDecisionReq = TollChargeApprovalDecisionReq
  { approved :: Bool,
    amount :: HighPrecMoney,
    requestId :: Text
  }
  deriving (Generic, Show, ToJSON, FromJSON)

submitTollChargeApprovalDecisionClient :: Text -> Maybe Text -> TollChargeApprovalDecisionReq -> EulerClient APISuccess
submitTollChargeApprovalDecisionClient = client submitTollChargeApprovalDecisionApi

submitTollChargeApprovalDecisionApi :: Proxy SubmitTollChargeApprovalDecisionAPI
submitTollChargeApprovalDecisionApi = Proxy

submitTollChargeApprovalDecision ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  Bool ->
  HighPrecMoney ->
  m APISuccess
submitTollChargeApprovalDecision apiKey internalUrl bppRideId requestId approved amount = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (submitTollChargeApprovalDecisionClient bppRideId (Just apiKey) (TollChargeApprovalDecisionReq {approved, amount, requestId})) "SubmitTollChargeApprovalDecision" submitTollChargeApprovalDecisionApi

-- Acknowledgement (BAP -> BPP): the rider's app has shown the prompt. Only an acknowledged
-- request auto-approves on timeout; a silent one reads as never delivered instead.

type AckTollChargeApprovalAPI =
  "internal"
    :> Capture "rideId" Text
    :> "tollChargeApprovalAck"
    :> Header "token" Text
    :> ReqBody '[JSON] TollChargeApprovalAckReq
    :> Post '[JSON] APISuccess

newtype TollChargeApprovalAckReq = TollChargeApprovalAckReq
  { requestId :: Text
  }
  deriving (Generic, Show, ToJSON, FromJSON)

ackTollChargeApprovalClient :: Text -> Maybe Text -> TollChargeApprovalAckReq -> EulerClient APISuccess
ackTollChargeApprovalClient = client (Proxy @AckTollChargeApprovalAPI)

ackTollChargeApproval ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  m APISuccess
ackTollChargeApproval apiKey internalUrl bppRideId requestId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (ackTollChargeApprovalClient bppRideId (Just apiKey) (TollChargeApprovalAckReq {requestId})) "AckTollChargeApproval" (Proxy @AckTollChargeApprovalAPI)

callCustomerFCM ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m APISuccess
callCustomerFCM apiKey internalUrl bppRideId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (callCustomerFCMClient bppRideId (Just apiKey)) "CallCustomerFCM" callCustomerFCMApi

data FRFSBookingRatingReq = FRFSBookingRatingReq
  { bookingId :: Text,
    driverBadgeToken :: Maybe Text,
    driverRating :: Maybe Int,
    fleetRating :: Maybe Int,
    feedbackDetails :: Maybe Text,
    fleetNumber :: Maybe Text,
    gtfsId :: Maybe Text,
    merchantId :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

type FrfsBookingRatingAPI =
  "internal"
    :> "frfs"
    :> "booking"
    :> "rating"
    :> Header "token" Text
    :> ReqBody '[JSON] FRFSBookingRatingReq
    :> Post '[JSON] APISuccess

frfsBookingRatingClient :: Maybe Text -> FRFSBookingRatingReq -> EulerClient APISuccess
frfsBookingRatingClient = client frfsBookingRatingApi

frfsBookingRatingApi :: Proxy FrfsBookingRatingAPI
frfsBookingRatingApi = Proxy

sendFrfsBookingRating ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  FRFSBookingRatingReq ->
  m APISuccess
sendFrfsBookingRating apiKey internalUrl req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (frfsBookingRatingClient (Just apiKey) req) "SendFrfsBookingRating" frfsBookingRatingApi

data FRFSBookingRatingAggRes = FRFSBookingRatingAggRes
  { driverRating :: Maybe Centesimal,
    driverRatingCount :: Maybe Int,
    fleetRating :: Maybe Centesimal,
    fleetRatingCount :: Maybe Int
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

type FrfsBookingRatingAggAPI =
  "internal"
    :> "frfs"
    :> "booking"
    :> "rating"
    :> QueryParam "merchantId" Text
    :> QueryParam "driverBadgeToken" Text
    :> QueryParam "fleetNumber" Text
    :> QueryParam "gtfsId" Text
    :> Header "token" Text
    :> Get '[JSON] FRFSBookingRatingAggRes

frfsBookingRatingAggClient :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> EulerClient FRFSBookingRatingAggRes
frfsBookingRatingAggClient = client frfsBookingRatingAggApi

frfsBookingRatingAggApi :: Proxy FrfsBookingRatingAggAPI
frfsBookingRatingAggApi = Proxy

getFrfsBookingRatingAgg ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  m FRFSBookingRatingAggRes
getFrfsBookingRatingAgg apiKey internalUrl merchantId mbDriverBadgeToken mbFleetNumber mbGtfsId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (frfsBookingRatingAggClient (Just merchantId) mbDriverBadgeToken mbFleetNumber mbGtfsId (Just apiKey)) "GetFrfsBookingRatingAgg" frfsBookingRatingAggApi

data FeedbackFormReq = FeedbackFormReq
  { rideId :: Text,
    rating :: Maybe Int,
    feedbackDetails :: Maybe Text,
    badges :: Maybe [BadgeMetadata],
    feedback :: Maybe [DFF.FeedbackAnswer]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data BadgeMetadata = BadgeMetadata
  { badgeKey :: Text,
    sendPN :: Bool,
    priority :: Maybe Int,
    badgeText :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

type FeedbackFormAPI =
  "internal"
    :> "beckn"
    :> "booking"
    :> ( "feedback"
           :> ReqBody '[JSON] FeedbackFormReq
           :> Post '[JSON] APISuccess
       )

feedbackFormClient :: FeedbackFormReq -> EulerClient APISuccess
feedbackFormClient = client (Proxy @FeedbackFormAPI)

feedbackFormApi :: Proxy FeedbackFormAPI
feedbackFormApi = Proxy

feedbackForm ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  BaseUrl ->
  FeedbackFormReq ->
  m APISuccess
feedbackForm internalUrl request = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (feedbackFormClient request) "FeedbackForm" feedbackFormApi

data CancellationDuesReq = CancellationDuesReq
  { customerMobileNumberHash :: DbHash
  }
  deriving (Generic, ToJSON, FromJSON)

data CancellationDuesDetailsRes = CancellationDuesDetailsRes
  { cancellationDues :: PriceAPIEntity,
    cancellationDuesPaid :: HighPrecMoney,
    noOfTimesCancellationDuesPaid :: Int,
    waivedOffAmount :: HighPrecMoney,
    noOfTimesWaiveOffUsed :: Int,
    duesBreakup :: Maybe [CancellationDueBreakup]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

-- rideId here is the BPP-side rideId — the only id stored in the BPP
-- cancellation_dues_details table. Consumers on the BAP must translate to
-- Id DRide.Ride before exposing it externally.
data CancellationDueBreakup = CancellationDueBreakup
  { rideId :: Id DRide.BPPRide,
    dueAmount :: PriceAPIEntity,
    dueStatus :: CancellationDuesPaymentStatus
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data CancellationDuesPaymentStatus = PENDING | PAID | WAIVED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

type GetCancellationDuesDetailsAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "merchantCity" Context.City
    :> "getCancellationDuesDetails"
    :> Header "token" Text
    :> QueryParam "includeBreakup" Bool
    :> ReqBody '[JSON] CancellationDuesReq
    :> Get '[JSON] CancellationDuesDetailsRes

getCancellationDuesDetailsClient :: Text -> Context.City -> Maybe Text -> Maybe Bool -> CancellationDuesReq -> EulerClient CancellationDuesDetailsRes
getCancellationDuesDetailsClient = client getCancellationDuesDetailsApi

getCancellationDuesDetailsApi :: Proxy GetCancellationDuesDetailsAPI
getCancellationDuesDetailsApi = Proxy

getCancellationDuesDetails ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  DbHash ->
  Context.City ->
  Bool ->
  m CancellationDuesDetailsRes
getCancellationDuesDetails apiKey internalUrl merchantId mobileHash merchantCity includeBreakup = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getCancellationDuesDetailsClient merchantId merchantCity (Just apiKey) (Just includeBreakup) (CancellationDuesReq mobileHash)) "GetCancellationDuesDetails" getCancellationDuesDetailsApi

data GetFavouriteDriverInfoReq = GetFavouriteDriverInfoReq
  { customerMobileNumber :: Text,
    customerMobileCountryCode :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

type GetFavouriteDriversAPI =
  "internal"
    :> Capture "merchantId" Text
    :> "getFavouriteDrivers"
    :> Header "token" Text
    :> ReqBody '[JSON] GetFavouriteDriverInfoReq
    :> Get '[JSON] [FavouriteDriverResp]

getFavouriteDriversClient :: Text -> Maybe Text -> GetFavouriteDriverInfoReq -> EulerClient [FavouriteDriverResp]
getFavouriteDriversClient = client getFavouriteDriversApi

getFavouriteDriversApi :: Proxy GetFavouriteDriversAPI
getFavouriteDriversApi = Proxy

getFavouriteDriverList ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  Text ->
  m [FavouriteDriverResp]
getFavouriteDriverList apiKey internalUrl merchantId phoneNumber countryCode = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getFavouriteDriversClient merchantId (Just apiKey) (GetFavouriteDriverInfoReq phoneNumber countryCode)) "GetFavouriteDrivers" getFavouriteDriversApi

data RiderConsentItem = RiderConsentItem
  { customerMobileNumber :: Text,
    customerMobileCountryCode :: Text,
    city :: Context.City,
    consentToShareMobileNumber :: Bool
  }
  deriving (Generic, Show, ToJSON, FromJSON)

data SetRiderConsentReq = SetRiderConsentReq
  { bapId :: Text,
    riders :: [RiderConsentItem]
  }
  deriving (Generic, Show, ToJSON, FromJSON)

data SetRiderConsentRes = SetRiderConsentRes
  { updated :: Int,
    created :: Int,
    failedIndices :: [Int]
  }
  deriving (Generic, Show, ToJSON, FromJSON)

type SetRiderConsentAPI =
  "internal"
    :> Capture "merchantId" Text
    :> "riderDetails"
    :> "consent"
    :> Header "token" Text
    :> ReqBody '[JSON] SetRiderConsentReq
    :> Post '[JSON] SetRiderConsentRes

setRiderConsentClient :: Text -> Maybe Text -> SetRiderConsentReq -> EulerClient SetRiderConsentRes
setRiderConsentClient = client setRiderConsentApi

setRiderConsentApi :: Proxy SetRiderConsentAPI
setRiderConsentApi = Proxy

setRiderConsent ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  SetRiderConsentReq ->
  m SetRiderConsentRes
setRiderConsent apiKey internalUrl merchantId req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (setRiderConsentClient merchantId (Just apiKey) req) "SetRiderConsent" setRiderConsentApi

type RemoveFavouriteDriverAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "driverId" Text
    :> "removeFavouriteDriver"
    :> Header "token" Text
    :> ReqBody '[JSON] GetFavouriteDriverInfoReq
    :> Post '[JSON] APISuccess

removeFavouriteDriversClient :: Text -> Text -> Maybe Text -> GetFavouriteDriverInfoReq -> EulerClient APISuccess
removeFavouriteDriversClient = client removeFavouriteDriverApi

removeFavouriteDriverApi :: Proxy RemoveFavouriteDriverAPI
removeFavouriteDriverApi = Proxy

removeFavouriteDriver ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  Text ->
  Text ->
  m APISuccess
removeFavouriteDriver apiKey internalUrl merchantId phoneNumber countryCode driverId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (removeFavouriteDriversClient merchantId driverId (Just apiKey) (GetFavouriteDriverInfoReq phoneNumber countryCode)) "RemoveFavouriteDriver" removeFavouriteDriverApi

data BlackListDriverReq = BlackListDriverReq
  { customerMobileNumber :: Text,
    customerMobileCountryCode :: Text,
    blackListed :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

type BlackListDriverAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "driverId" Text
    :> "blackListDriver"
    :> Header "token" Text
    :> ReqBody '[JSON] BlackListDriverReq
    :> Post '[JSON] APISuccess

blackListDriverClient :: Text -> Text -> Maybe Text -> BlackListDriverReq -> EulerClient APISuccess
blackListDriverClient = client blackListDriverApi

blackListDriverApi :: Proxy BlackListDriverAPI
blackListDriverApi = Proxy

blackListDriver ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  Text ->
  Text ->
  Bool ->
  m APISuccess
blackListDriver apiKey internalUrl merchantId phoneNumber countryCode driverId blackListed = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (blackListDriverClient merchantId driverId (Just apiKey) (BlackListDriverReq phoneNumber countryCode blackListed)) "BlackListDriver" blackListDriverApi

newtype BetterDriverSearchReq = BetterDriverSearchReq
  { bookingId :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

type BetterDriverSearchAPI =
  "internal"
    :> "betterDriverSearch"
    :> ReqBody '[JSON] BetterDriverSearchReq
    :> Post '[JSON] APISuccess

betterDriverSearchClient :: BetterDriverSearchReq -> EulerClient APISuccess
betterDriverSearchClient = client betterDriverSearchApi

betterDriverSearchApi :: Proxy BetterDriverSearchAPI
betterDriverSearchApi = Proxy

-- | Calls the BPP's internal betterDriverSearch endpoint directly - no merchantId/
-- driverId path captures, no auth header, matching that endpoint's actual (simpler)
-- shape (it mirrors BulkLocPickupUpdate's internal-API convention, not
-- BlackListDriver's). The BPP re-checks everything it alone knows (live driver
-- proximity) before actually starting anything; this call only gets the request there.
betterDriverSearch ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  BaseUrl ->
  Text ->
  m APISuccess
betterDriverSearch internalUrl bookingId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (betterDriverSearchClient (BetterDriverSearchReq bookingId)) "BetterDriverSearch" betterDriverSearchApi

type CustomerCancellationDuesSyncAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "merchantCity" Context.City
    :> "customerCancellationDuesSync"
    :> Header "token" Text
    :> ReqBody '[JSON] CustomerCancellationDuesSyncReq
    :> Post '[JSON] APISuccess

data CancellationLedgerAction = SettleCancellationLedger | DueCancellationLedger
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

data CustomerCancellationDuesSyncReq = CustomerCancellationDuesSyncReq
  { customerMobileNumber :: Text,
    customerMobileCountryCode :: Text,
    cancellationLedgerAction :: CancellationLedgerAction,
    bppRideId :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

customerCancellationDuesSyncClient :: Text -> Context.City -> Maybe Text -> CustomerCancellationDuesSyncReq -> EulerClient APISuccess
customerCancellationDuesSyncClient = client customerCancellationDuesSyncApi

customerCancellationDuesSyncApi :: Proxy CustomerCancellationDuesSyncAPI
customerCancellationDuesSyncApi = Proxy

customerCancellationDuesSync ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  Text ->
  Context.City ->
  CancellationLedgerAction ->
  Text ->
  m APISuccess
customerCancellationDuesSync apiKey internalUrl merchantId phoneNumber countryCode merchantCity cancellationLedgerAction bppRideId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (customerCancellationDuesSyncClient merchantId merchantCity (Just apiKey) (CustomerCancellationDuesSyncReq phoneNumber countryCode cancellationLedgerAction bppRideId)) "CustomerCancellationDuesSync" customerCancellationDuesSyncApi

-- DEPRECATED
type ReportACIssueAPI =
  "internal"
    :> Capture "rideId" Text
    :> "reportACIssue"
    :> Header "token" Text
    :> Post '[JSON] APISuccess

reportACIssueClient :: Text -> Maybe Text -> EulerClient APISuccess
reportACIssueClient = client reportACIssueApi

reportACIssueApi :: Proxy ReportACIssueAPI
reportACIssueApi = Proxy

reportACIssue ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m APISuccess
reportACIssue apiKey internalUrl bppRideId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (reportACIssueClient bppRideId (Just apiKey)) "ReportACIssue" reportACIssueApi

type ReportIssueAPI =
  "internal"
    :> Capture "rideId" Text
    :> "reportIssue"
    :> MandatoryQueryParam "issueType" IssueReportType
    :> Header "token" Text
    :> Post '[JSON] APISuccess

reportIssueClient :: Text -> IssueReportType -> Maybe Text -> EulerClient APISuccess
reportIssueClient = client reportIssueApi

reportIssueApi :: Proxy ReportIssueAPI
reportIssueApi = Proxy

reportIssue ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  IssueReportType ->
  m APISuccess
reportIssue apiKey internalUrl bppRideId issueReportType = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (reportIssueClient bppRideId issueReportType (Just apiKey)) "ReportIssue" reportIssueApi

data DriverReview = DriverReview
  { riderName :: Maybe Text,
    review :: Maybe Text,
    feedBackPills :: [Text],
    feedBackPillKeys :: Maybe [Text],
    rating :: Int,
    tripDate :: UTCTime
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

data DriverStatSummary = DriverStatSummary
  { avgRating :: Maybe Centesimal,
    numTrips :: Int,
    cancellationRate :: Int,
    likedByRidersNum :: Int
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

data DriverProfileRes = DriverProfileRes
  { certificates :: [Text],
    homeTown :: Maybe Text,
    driverName :: Text,
    aboutMe :: Maybe Text,
    drivingSince :: Maybe Int,
    onboardedAt :: UTCTime,
    pledges :: [Text],
    driverStats :: DriverStatSummary,
    languages :: [Text],
    aspirations :: [Text],
    vehicleNum :: Maybe Text,
    vechicleVariant :: Maybe Text,
    vehicleTags :: [Text],
    images :: [Text],
    profileImage :: Maybe Text,
    topReviews :: [DriverReview],
    driverSafetyScore :: Maybe A.Value,
    driverTags :: Maybe A.Value
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

type GetgetknowYourDriverDetailsAPI =
  "internal"
    :> Capture "rideId" Text
    :> "knowYourDriver"
    :> QueryParam "isImages" Bool
    :> QueryParam "language" Language
    :> Header "token" Text
    :> Get '[JSON] DriverProfileRes

getknowYourDriverClient :: Text -> Maybe Bool -> Maybe Language -> Maybe Text -> EulerClient DriverProfileRes
getknowYourDriverClient = client getKnowYourDriverApi

getKnowYourDriverApi :: Proxy GetgetknowYourDriverDetailsAPI
getKnowYourDriverApi = Proxy

getknowYourDriverDetails ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Maybe Bool ->
  Maybe Language ->
  m DriverProfileRes
getknowYourDriverDetails apiKey internalUrl bppRideId withImages language = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getknowYourDriverClient bppRideId withImages language (Just apiKey)) "KnowYourDriver" getKnowYourDriverApi

type GetKnowYourFavDriverDetailsAPI =
  "internal"
    :> Capture "driverId" Text
    :> "knowYourFavDriver"
    :> QueryParam "isImages" Bool
    :> QueryParam "language" Language
    :> Header "token" Text
    :> Get '[JSON] DriverProfileRes

getKnowYourDriverClient :: Text -> Maybe Bool -> Maybe Language -> Maybe Text -> EulerClient DriverProfileRes
getKnowYourDriverClient = client getKnowYourFavDriverApi

getKnowYourFavDriverApi :: Proxy GetKnowYourFavDriverDetailsAPI
getKnowYourFavDriverApi = Proxy

getKnowYourFavDriverDetails ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Maybe Bool ->
  Maybe Language ->
  m DriverProfileRes
getKnowYourFavDriverDetails apiKey internalUrl bppRideId withImages language = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getKnowYourDriverClient bppRideId withImages language (Just apiKey)) "KnowYourFavDriver" getKnowYourFavDriverApi

type GetDriverCoordinatesDetailsAPI =
  "internal"
    :> Capture "rideId" Text
    :> "getDriverCoordinates"
    :> Header "token" Text
    :> Get '[JSON] (Maybe Maps.LatLong)

getDriverCoordinatesClient :: Text -> Maybe Text -> EulerClient (Maybe Maps.LatLong)
getDriverCoordinatesClient = client getDriverCoordinatesApi

getDriverCoordinatesApi :: Proxy GetDriverCoordinatesDetailsAPI
getDriverCoordinatesApi = Proxy

getDriverCoordinatesDetails ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m (Maybe Maps.LatLong)
getDriverCoordinatesDetails apiKey internalUrl bppRideId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getDriverCoordinatesClient bppRideId (Just apiKey)) "GetDriverCoordinates" getDriverCoordinatesApi

type PopulateTipAmountAPI =
  "internal"
    :> Capture "rideId" Text
    :> Capture "tipAmount" HighPrecMoney
    :> "populateTipAmount"
    :> Header "token" Text
    :> Post '[JSON] APISuccess

populateTipAmountClient :: Text -> HighPrecMoney -> Maybe Text -> EulerClient APISuccess
populateTipAmountClient = client populateTipAmountApi

populateTipAmountApi :: Proxy PopulateTipAmountAPI
populateTipAmountApi = Proxy

populateTipAmount ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  HighPrecMoney ->
  m APISuccess
populateTipAmount apiKey internalUrl bppRideId tipAmount = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (populateTipAmountClient bppRideId tipAmount (Just apiKey)) "PopulateTipAmount" populateTipAmountApi

data RefundLedgerStatus = APPROVED | REFUNDED | FAILED
  deriving (Generic, Show, Eq, ToJSON, FromJSON, ToSchema)

-- | Per-component refund breakdown (BAP-split). 'component' is the FareComponent enum;
--   Generic JSON encodes it as "RIDE_FARE"/"TOLL"/"PARKING"/"CANCELLATION_FEE". Field names
--   byte-identical to BPP.
data RefundLedgerComponent = RefundLedgerComponent
  { component :: DFareBreakup.RefundFareComponent,
    fareAmount :: HighPrecMoney,
    taxAmount :: HighPrecMoney,
    refundShare :: HighPrecMoney
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

-- | Field names are byte-identical to the BPP RefundLedgerReq so the two
--   independently-defined Generic instances agree on the JSON wire.
data RefundLedgerReq = RefundLedgerReq
  { refundRequestId :: Text,
    refundsAmount :: HighPrecMoney,
    deductFromDriver :: Maybe Bool,
    refundRequestStatus :: RefundLedgerStatus,
    refundComponents :: Maybe [RefundLedgerComponent]
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type RefundLedgerAPI =
  "internal"
    :> Capture "rideId" Text
    :> "refundLedger"
    :> Header "token" Text
    :> ReqBody '[JSON] RefundLedgerReq
    :> Post '[JSON] APISuccess

refundLedgerClient :: Text -> Maybe Text -> RefundLedgerReq -> EulerClient APISuccess
refundLedgerClient = client refundLedgerApi

refundLedgerApi :: Proxy RefundLedgerAPI
refundLedgerApi = Proxy

-- | Best-effort (try-swallow): the BPP handler throws on failure, and on the APPROVED
--   transition this fires before the Stripe refund, so a BPP outage must not abort the
--   refund. Failures still log via the BPP_INTERNAL_API_ERROR counter.
refundLedger ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  RefundLedgerReq ->
  m ()
refundLedger apiKey internalUrl bppRideId req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  res <- try @_ @SomeException $ EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (refundLedgerClient bppRideId (Just apiKey) req) "RefundLedger" refundLedgerApi
  case res of
    Left err -> logError $ "refundLedger: BPP call " <> show req.refundRequestStatus <> " FAILED (no re-trail) for refundRequestId " <> req.refundRequestId <> " bppRideId " <> bppRideId <> ": " <> show err
    Right _ -> pure ()

type GetDeliveryImageAPI =
  "internal"
    :> "ride"
    :> Capture "rideId" Text
    :> "deliveryImage"
    :> Header "token" Text
    :> Get '[JSON] Text

getDeliveryImageApi :: Proxy GetDeliveryImageAPI
getDeliveryImageApi = Proxy

getDeliveryImageClient :: Text -> Maybe Text -> EulerClient Text
getDeliveryImageClient = client getDeliveryImageApi

getDeliveryImage ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m Text
getDeliveryImage apiKey internalUrl bppRideId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getDeliveryImageClient bppRideId (Just apiKey)) "GetDeliveryImage" getDeliveryImageApi

data RideEvidenceInternalItem = RideEvidenceInternalItem
  { evidenceId :: Text,
    evidenceDescription :: Maybe Text,
    evidenceRideStatus :: Text,
    evidenceCreatedAt :: UTCTime,
    evidenceThumbnailUrl :: Maybe Text,
    evidenceImageUrl :: Maybe Text,
    evidenceUrlsExpireAt :: Maybe UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON)

type GetRideEvidenceAPI =
  "internal"
    :> "ride"
    :> Capture "rideId" Text
    :> "evidence"
    :> Header "token" Text
    :> Get '[JSON] [RideEvidenceInternalItem]

getRideEvidenceApi :: Proxy GetRideEvidenceAPI
getRideEvidenceApi = Proxy

getRideEvidenceClient :: Text -> Maybe Text -> EulerClient [RideEvidenceInternalItem]
getRideEvidenceClient = client getRideEvidenceApi

getRideEvidence ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m [RideEvidenceInternalItem]
getRideEvidence apiKey internalUrl bppRideId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getRideEvidenceClient bppRideId (Just apiKey)) "GetRideEvidence" getRideEvidenceApi

type GetRideEvidenceFileAPI =
  "internal"
    :> "ride"
    :> Capture "rideId" Text
    :> "evidence"
    :> Capture "evidenceId" Text
    :> "file"
    :> Header "token" Text
    :> Get '[JSON] Text

getRideEvidenceFileApi :: Proxy GetRideEvidenceFileAPI
getRideEvidenceFileApi = Proxy

getRideEvidenceFileClient :: Text -> Text -> Maybe Text -> EulerClient Text
getRideEvidenceFileClient = client getRideEvidenceFileApi

getRideEvidenceFile ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  m Text
getRideEvidenceFile apiKey internalUrl bppRideId evidenceId' = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getRideEvidenceFileClient bppRideId evidenceId' (Just apiKey)) "GetRideEvidenceFile" getRideEvidenceFileApi

data CalculateFareReq = CalculateFareReq
  { dropLatLong :: Maybe Kernel.External.Maps.Types.LatLong,
    pickupLatLong :: Kernel.External.Maps.Types.LatLong,
    mbDistance :: Maybe Meters,
    mbDuration :: Maybe Seconds,
    mbTripCategory :: Maybe TripCategory
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data FareData = FareData
  { estimatedDistance :: Maybe Meters,
    maxFare :: HighPrecMoney,
    minFare :: HighPrecMoney,
    tollNames :: Maybe [Text],
    tripCategory :: TripCategory,
    vehicleServiceTier :: ServiceTierType,
    vehicleServiceTierName :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data GetFareResponse = FareResponse {estimatedFares :: [FareData]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GetFareAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "merchantCity" Context.City
    :> "calculateFare"
    :> Header "token" Text
    :> ReqBody '[JSON] CalculateFareReq
    :> Post '[JSON] GetFareResponse

getFareClient :: Text -> Context.City -> Maybe Text -> CalculateFareReq -> EulerClient GetFareResponse
getFareClient = client getFareApi

getFareApi :: Proxy GetFareAPI
getFareApi = Proxy

getFare ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  Context.City ->
  CalculateFareReq ->
  m GetFareResponse
getFare merchant city req = do
  let apiKey = merchant.driverOfferApiKey
  let internalUrl = merchant.driverOfferBaseUrl
  let merchantId = merchant.driverOfferMerchantId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getFareClient merchantId city (Just apiKey) req) "GetFare" getFareApi

data IsIntercityReq = IsIntercityReq
  { pickupLatLong :: LatLong,
    mbDropLatLong :: Maybe LatLong
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data IsIntercityResp = IsIntercityResp
  { isInterCity :: Bool,
    isCrossCity :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

-- Fleet Vehicle List Types
data FleetVehicleInfo = FleetVehicleInfo
  { fleetOwnerId :: Text,
    fleetOwnerName :: Text,
    rcId :: Text,
    vehicleNo :: Maybe Text,
    vehicleType :: Maybe Text,
    driverId :: Maybe Text,
    driverName :: Maybe Text,
    isActive :: Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetVehicleListResp = FleetVehicleListResp
  { vehicles :: [FleetVehicleInfo]
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- Fleet Vehicle List API
type FleetVehicleListAPI =
  "internal"
    :> "fleet"
    :> "VehicleAssociation"
    :> "list"
    :> MandatoryQueryParam "ticketPlaceId" Text
    :> QueryParam "limit" Int
    :> QueryParam "offset" Int
    :> QueryParam "searchString" Text
    :> Header "token" Text
    :> Get '[JSON] FleetVehicleListResp

type FleetVehicleListAPIV2 =
  "internal"
    :> "fleet"
    :> "VehicleAssociation"
    :> "list"
    :> "v2"
    :> MandatoryQueryParam "ticketPlaceId" Text
    :> QueryParam "limit" Int
    :> QueryParam "offset" Int
    :> QueryParam "searchString" Text
    :> Header "token" Text
    :> Get '[JSON] FleetVehicleListResp

fleetVehicleListClient :: Text -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Text -> EulerClient FleetVehicleListResp
fleetVehicleListClient = client fleetVehicleListApi

fleetVehicleListApi :: Proxy FleetVehicleListAPI
fleetVehicleListApi = Proxy

fleetVehicleListV2Client :: Text -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Text -> EulerClient FleetVehicleListResp
fleetVehicleListV2Client = client fleetVehicleListApiV2

fleetVehicleListApiV2 :: Proxy FleetVehicleListAPIV2
fleetVehicleListApiV2 = Proxy

getFleetVehicles ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  m FleetVehicleListResp
getFleetVehicles merchant placeId mbLimit mbOffset mbSearchString = do
  let apiKey = merchant.driverOfferApiKey
  let internalUrl = merchant.driverOfferBaseUrl
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (fleetVehicleListClient placeId mbLimit mbOffset mbSearchString (Just apiKey)) "FleetVehicleList" fleetVehicleListApi

getFleetVehiclesV2 ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  m FleetVehicleListResp
getFleetVehiclesV2 merchant placeId mbLimit mbOffset mbSearchString = do
  let apiKey = merchant.driverOfferApiKey
  let internalUrl = merchant.driverOfferBaseUrl
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (fleetVehicleListV2Client placeId mbLimit mbOffset mbSearchString (Just apiKey)) "FleetVehicleListV2" fleetVehicleListApiV2

type GetIsInterCityAPI =
  "internal"
    :> Capture "merchantId" Text
    :> "isInterCity"
    :> Header "token" Text
    :> ReqBody '[JSON] IsIntercityReq
    :> Post '[JSON] IsIntercityResp

getIsInterCityClient :: Text -> Maybe Text -> IsIntercityReq -> EulerClient IsIntercityResp
getIsInterCityClient = client getIsInterCityApi

getIsInterCityApi :: Proxy GetIsInterCityAPI
getIsInterCityApi = Proxy

getIsInterCity ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  IsIntercityReq ->
  m IsIntercityResp
getIsInterCity merchant req = do
  let apiKey = merchant.driverOfferApiKey
  let internalUrl = merchant.driverOfferBaseUrl
  let merchantId = merchant.driverOfferMerchantId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getIsInterCityClient merchantId (Just apiKey) req) "GetIsInterCity" getIsInterCityApi

-- Fleet Booking Information (Create/Update) - provider internal "fleet" APIs

-- Requests mirror provider's Domain.Action.Internal.FleetVehicleAssignment types
data CreateFleetBookingInformationReq = CreateFleetBookingInformationReq
  { bookingId :: Text,
    serviceId :: Text,
    placeName :: Maybe Text,
    serviceName :: Maybe Text,
    personId :: Maybe Text,
    amount :: Maybe HighPrecMoney,
    visitDate :: Maybe Day,
    bookedSeats :: Maybe Int,
    status :: Maybe Text,
    ticketPlaceId :: Maybe Text,
    ticketBookingShortId :: Text,
    ticketBookingServiceShortId :: Text,
    paymentMethod :: Maybe Text,
    customerMobileNumber :: Maybe Text,
    customerName :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data UpdateFleetBookingInformationReq = UpdateFleetBookingInformationReq
  { id :: Maybe Text,
    bookingId :: Text,
    serviceId :: Text,
    fleetOwnerId :: Text,
    vehicleNo :: Text,
    personId :: Maybe Text,
    status :: Maybe Text,
    visitDate :: Maybe Day,
    bookedSeats :: Maybe Int,
    amount :: Maybe HighPrecMoney,
    ticketPlaceId :: Maybe Text,
    ticketBookingShortId :: Text,
    ticketBookingServiceShortId :: Text,
    assignments :: Maybe [BookingAssignment],
    paymentMethod :: Maybe Text,
    customerMobileNumber :: Maybe Text,
    customerName :: Maybe Text,
    serviceName :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data BookingAssignment = BookingAssignment
  { fleetOwnerId :: Text,
    vehicleNo :: Text,
    skuDurationMins :: Maybe Int,
    assignmentStartTime :: Maybe UTCTime,
    assignmentEndTime :: Maybe UTCTime
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data FleetBookingInformationResp = FleetBookingInformationResp
  {assignmentId :: Text}
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

-- API = "fleet" :> (CreateVehicleAssignment :<|> UpdateVehicleAssignment)

type CreateFleetBookingInformationAPI =
  "internal"
    :> "fleet"
    :> "bookingInformation"
    :> "create"
    :> Header "token" Text
    :> ReqBody '[JSON] CreateFleetBookingInformationReq
    :> Post '[JSON] FleetBookingInformationResp

type UpdateFleetBookingInformationAPI =
  "internal"
    :> "fleet"
    :> "bookingInformation"
    :> "update"
    :> Header "token" Text
    :> ReqBody '[JSON] UpdateFleetBookingInformationReq
    :> Post '[JSON] FleetBookingInformationResp

createFleetBookingInformationClient :: Maybe Text -> CreateFleetBookingInformationReq -> EulerClient FleetBookingInformationResp
createFleetBookingInformationClient = client createFleetBookingInformationApi

updateFleetBookingInformationClient :: Maybe Text -> UpdateFleetBookingInformationReq -> EulerClient FleetBookingInformationResp
updateFleetBookingInformationClient = client updateFleetBookingInformationApi

createFleetBookingInformationApi :: Proxy CreateFleetBookingInformationAPI
createFleetBookingInformationApi = Proxy

updateFleetBookingInformationApi :: Proxy UpdateFleetBookingInformationAPI
updateFleetBookingInformationApi = Proxy

createFleetBookingInformation ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  CreateFleetBookingInformationReq ->
  m FleetBookingInformationResp
createFleetBookingInformation merchant req = do
  let apiKey = merchant.driverOfferApiKey
  let internalUrl = merchant.driverOfferBaseUrl
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (createFleetBookingInformationClient (Just apiKey) req) "CreateFleetBookingInformation" createFleetBookingInformationApi

updateFleetBookingInformation ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  UpdateFleetBookingInformationReq ->
  m FleetBookingInformationResp
updateFleetBookingInformation merchant req = do
  let apiKey = merchant.driverOfferApiKey
  let internalUrl = merchant.driverOfferBaseUrl
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (updateFleetBookingInformationClient (Just apiKey) req) "UpdateFleetBookingInformation" updateFleetBookingInformationApi

type GetEstimateDetailsAPI =
  "internal"
    :> "estimates"
    :> Capture "estimateId" Text
    :> Header "token" Text
    :> Get '[JSON] BppEstimate

getEstimateDetailsClient :: Text -> Maybe Text -> EulerClient BppEstimate
getEstimateDetailsClient = client getEstimateDetailsApi

getEstimateDetailsApi :: Proxy GetEstimateDetailsAPI
getEstimateDetailsApi = Proxy

getEstimateDetails ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m BppEstimate
getEstimateDetails apiKey internalUrl bppEstimateId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getEstimateDetailsClient bppEstimateId (Just apiKey)) "GetEstimateDetails" getEstimateDetailsApi

data BppEstimate = BppEstimate
  { congestionMultiplier :: Maybe Centesimal,
    createdAt :: UTCTime,
    currency :: Currency,
    distanceUnit :: DistanceUnit,
    dpVersion :: Maybe Text,
    eligibleForUpgrade :: Bool,
    estimatedDistance :: Maybe Meters,
    estimatedDuration :: Maybe Seconds,
    fareParamsId :: Maybe Text,
    farePolicyId :: Maybe Text,
    fromLocGeohash :: Maybe Text,
    id :: Id BppEstimate,
    isBlockedRoute :: Maybe Bool,
    isCustomerPrefferedSearchRoute :: Maybe Bool,
    isScheduled :: Bool,
    maxFare :: HighPrecMoney,
    mbActualQARCity :: Maybe Double,
    mbActualQARCityPast :: Maybe Double,
    mbActualQARFromLocGeohash :: Maybe Double,
    mbActualQARFromLocGeohashDistance :: Maybe Double,
    mbActualQARFromLocGeohashDistancePast :: Maybe Double,
    mbActualQARFromLocGeohashPast :: Maybe Double,
    mbCongestionCity :: Maybe Double,
    mbCongestionCityPast :: Maybe Double,
    mbCongestionFromLocGeohash :: Maybe Double,
    mbCongestionFromLocGeohashDistance :: Maybe Double,
    mbCongestionFromLocGeohashDistancePast :: Maybe Double,
    mbCongestionFromLocGeohashPast :: Maybe Double,
    merchantId :: Maybe Text,
    merchantOperatingCityId :: Maybe Text,
    minFare :: HighPrecMoney,
    requestId :: Text,
    smartTipReason :: Maybe Text,
    smartTipSuggestion :: Maybe HighPrecMoney,
    specialLocationTag :: Maybe Text,
    supplyDemandRatioFromLoc :: Maybe Double,
    supplyDemandRatioToLoc :: Maybe Double,
    tipOptions :: Maybe [Int],
    tollNames :: Maybe [Text],
    tollIds :: Maybe [Text],
    tripCategory :: TripCategory,
    updatedAt :: UTCTime,
    vehicleServiceTier :: ServiceTierType,
    vehicleServiceTierName :: Maybe Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data PickupInstructionReq = PickupInstructionReq
  { driverId :: Text,
    instruction :: Maybe Text,
    audioUrl :: Maybe Text,
    customerName :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

type SendPickupInstructionAPI =
  "internal"
    :> Capture "driverId" Text
    :> "pickupInstruction"
    :> Header "token" Text
    :> ReqBody '[JSON] PickupInstructionReq
    :> Post '[JSON] APISuccess

sendPickupInstructionClient :: Text -> Maybe Text -> PickupInstructionReq -> EulerClient APISuccess
sendPickupInstructionClient = client sendPickupInstructionApi

sendPickupInstructionApi :: Proxy SendPickupInstructionAPI
sendPickupInstructionApi = Proxy

sendPickupInstruction ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  m APISuccess
sendPickupInstruction apiKey internalUrl driverId instruction audioUrl customerName = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (sendPickupInstructionClient driverId (Just apiKey) (PickupInstructionReq driverId instruction audioUrl customerName)) "SendPickupInstruction" sendPickupInstructionApi

type CustomerCancellationDuesWaiveOffAPI =
  "internal"
    :> Capture "merchantId" Text
    :> "customerCancellationDuesWaiveOff"
    :> Header "token" Text
    :> ReqBody '[JSON] CustomerCancellationDuesWaiveOffReq
    :> Post '[JSON] APISuccess

data CustomerCancellationDuesWaiveOffReq = CustomerCancellationDuesWaiveOffReq
  { rideId :: Text,
    bookingId :: Text,
    waiveOffAmount :: HighPrecMoney
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

customerCancellationDuesWaiveOffClient :: Text -> Maybe Text -> CustomerCancellationDuesWaiveOffReq -> EulerClient APISuccess
customerCancellationDuesWaiveOffClient = client customerCancellationDuesWaiveOffApi

customerCancellationDuesWaiveOffApi :: Proxy CustomerCancellationDuesWaiveOffAPI
customerCancellationDuesWaiveOffApi = Proxy

customerCancellationDuesWaiveOff ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  Text ->
  HighPrecMoney ->
  m APISuccess
customerCancellationDuesWaiveOff apiKey internalUrl merchantId bookingId rideId waiveOffAmount = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (customerCancellationDuesWaiveOffClient merchantId (Just apiKey) (CustomerCancellationDuesWaiveOffReq rideId bookingId waiveOffAmount)) "CustomerCancellationDuesWaiveOff" customerCancellationDuesWaiveOffApi

---------------------------------------------------------------------
-- Special Location Upsert
---------------------------------------------------------------------

data SpecialLocationUpsertReq = SpecialLocationUpsertReq
  { locationGeoms :: [(Text, FilePath)],
    gateGeoms :: [(Text, FilePath)],
    file :: FilePath
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

instance FromMultipart Tmp SpecialLocationUpsertReq where
  fromMultipart form = do
    let locationGeoms' = map (\f -> (fdFileName f, fdPayload f)) (filter (\f -> fdInputName f == T.pack "locationGeoms") $ files form)
        gateGeoms' = map (\f -> (fdFileName f, fdPayload f)) (filter (\f -> fdInputName f == T.pack "gateGeoms") $ files form)
    csvFile <- fmap fdPayload (lookupFile "file" form)
    return $ SpecialLocationUpsertReq locationGeoms' gateGeoms' csvFile

instance ToMultipart Tmp SpecialLocationUpsertReq where
  toMultipart form =
    MultipartData
      []
      ( [FileData "file" (T.pack form.file) "" form.file]
          <> map (\(fileName, fp) -> FileData "locationGeoms" fileName (T.pack fp) fp) form.locationGeoms
          <> map (\(fileName, fp) -> FileData "gateGeoms" fileName (T.pack fp) fp) form.gateGeoms
      )

newtype SpecialLocationUpsertResp = SpecialLocationUpsertResp
  { unprocessedEntities :: [Text]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

type SpecialLocationUpsertAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "city" Context.City
    :> "specialLocation"
    :> "upsert"
    :> Header "api-key" Text
    :> MultipartForm Tmp SpecialLocationUpsertReq
    :> Post '[JSON] SpecialLocationUpsertResp

specialLocationUpsertClient :: Text -> Context.City -> Maybe Text -> (LBS.ByteString, SpecialLocationUpsertReq) -> EulerClient SpecialLocationUpsertResp
specialLocationUpsertClient = client specialLocationUpsertApi

specialLocationUpsertApi :: Proxy SpecialLocationUpsertAPI
specialLocationUpsertApi = Proxy

upsertSpecialLocation ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  Context.City ->
  FilePath ->
  [(Text, FilePath)] ->
  [(Text, FilePath)] ->
  m SpecialLocationUpsertResp
upsertSpecialLocation merchant city csvFile locationGeoms gateGeoms = do
  let internalUrl = merchant.driverOfferBaseUrl
  let merchantId = merchant.driverOfferMerchantId
  let req = SpecialLocationUpsertReq locationGeoms gateGeoms csvFile
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (specialLocationUpsertClient merchantId city (Just merchant.driverOfferApiKey) ("XXX00XXX", req)) "SpecialLocationUpsert" specialLocationUpsertApi

---------------------------------------------------------------------
-- Special Location List
---------------------------------------------------------------------

type SpecialLocationListAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "city" Context.City
    :> "specialLocation"
    :> "list"
    :> Header "api-key" Text
    :> QueryParam "limit" Int
    :> QueryParam "offset" Int
    :> QueryParam "locationType" [SL.SpecialLocationType]
    :> Get '[JSON] [SpecialLocationFull]

specialLocationListClient :: Text -> Context.City -> Maybe Text -> Maybe Int -> Maybe Int -> Maybe [SL.SpecialLocationType] -> EulerClient [SpecialLocationFull]
specialLocationListClient = client specialLocationListApi

specialLocationListApi :: Proxy SpecialLocationListAPI
specialLocationListApi = Proxy

getSpecialLocationList ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe [SL.SpecialLocationType] ->
  m (Maybe [SpecialLocationFull])
getSpecialLocationList merchant city mbLimit mbOffset mbSpecialLocationTypes = do
  let internalUrl = merchant.driverOfferBaseUrl
  let merchantId = merchant.driverOfferMerchantId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  result <- try @_ @SomeException $ EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (specialLocationListClient merchantId city (Just merchant.driverOfferApiKey) mbLimit mbOffset mbSpecialLocationTypes) "SpecialLocationList" specialLocationListApi
  case result of
    Left _ -> pure Nothing
    Right locations -> pure (Just locations)

---------------------------------------------------------------------
-- Toll Upsert
---------------------------------------------------------------------

data TollUpsertReq = TollUpsertReq
  { file :: FilePath
  }
  deriving stock (Generic, Show)

instance FromMultipart Tmp TollUpsertReq where
  fromMultipart form = do
    csvFile <- fmap fdPayload (lookupFile "file" form)
    return $ TollUpsertReq csvFile

instance ToMultipart Tmp TollUpsertReq where
  toMultipart form =
    MultipartData
      []
      [FileData "file" (T.pack form.file) "" form.file]

newtype TollUpsertResp = TollUpsertResp
  { unprocessedEntities :: [Text]
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type TollUpsertAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "city" Context.City
    :> "toll"
    :> "upsert"
    :> Header "api-key" Text
    :> MultipartForm Tmp TollUpsertReq
    :> Post '[JSON] TollUpsertResp

tollUpsertClient :: Text -> Context.City -> Maybe Text -> (LBS.ByteString, TollUpsertReq) -> EulerClient TollUpsertResp
tollUpsertClient = client tollUpsertApi

tollUpsertApi :: Proxy TollUpsertAPI
tollUpsertApi = Proxy

upsertTollsFromCsv ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  Context.City ->
  FilePath ->
  m TollUpsertResp
upsertTollsFromCsv merchant city csvFile = do
  let internalUrl = merchant.driverOfferBaseUrl
  let merchantId = merchant.driverOfferMerchantId
  let req = TollUpsertReq csvFile
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (tollUpsertClient merchantId city (Just merchant.driverOfferApiKey) ("XXX00XXX", req)) "TollUpsert" tollUpsertApi

---------------------------------------------------------------------
-- Toll List
---------------------------------------------------------------------

type TollListAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "city" Context.City
    :> "toll"
    :> "list"
    :> Header "api-key" Text
    :> QueryParam "limit" Int
    :> QueryParam "offset" Int
    :> Get '[JSON] [DM.TollAPIEntity]

tollListClient :: Text -> Context.City -> Maybe Text -> Maybe Int -> Maybe Int -> EulerClient [DM.TollAPIEntity]
tollListClient = client tollListApi

tollListApi :: Proxy TollListAPI
tollListApi = Proxy

getTollList ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  m (Maybe [DM.TollAPIEntity])
getTollList merchant city mbLimit mbOffset = do
  let internalUrl = merchant.driverOfferBaseUrl
  let merchantId = merchant.driverOfferMerchantId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  result <- try @_ @SomeException $ EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (tollListClient merchantId city (Just merchant.driverOfferApiKey) mbLimit mbOffset) "TollList" tollListApi
  case result of
    Left _ -> pure Nothing
    Right tolls -> pure (Just tolls)

---------------------------------------------------------------------
-- Geometry List
---------------------------------------------------------------------

type GeometryListAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "city" Context.City
    :> "geometry"
    :> "list"
    :> Header "api-key" Text
    :> QueryParam "limit" Int
    :> QueryParam "offset" Int
    :> QueryParam "allCities" Bool
    :> Get '[JSON] [GeometryAPIEntity]

data GeometryAPIEntity = GeometryAPIEntity
  { region :: Text,
    state :: Context.IndianState,
    city :: Context.City,
    geom :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

geometryListClient :: Text -> Context.City -> Maybe Text -> Maybe Int -> Maybe Int -> Maybe Bool -> EulerClient [GeometryAPIEntity]
geometryListClient = client geometryListApi

geometryListApi :: Proxy GeometryListAPI
geometryListApi = Proxy

getGeometryList ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Bool ->
  m (Maybe [GeometryAPIEntity])
getGeometryList merchant city mbLimit mbOffset mbAllCities = do
  let internalUrl = merchant.driverOfferBaseUrl
  let merchantId = merchant.driverOfferMerchantId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  result <- try @_ @SomeException $ EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (geometryListClient merchantId city (Just merchant.driverOfferApiKey) mbLimit mbOffset mbAllCities) "GeometryList" geometryListApi
  case result of
    Left _ -> pure Nothing
    Right geoms -> pure (Just geoms)

---------------------------------------------------------------------
-- Geometry Update
---------------------------------------------------------------------

data GeometryUpdateReq = GeometryUpdateReq
  { region :: Text,
    newGeom :: Text,
    newGeomGeoJson :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

type GeometryUpdateAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "city" Context.City
    :> "geometry"
    :> "update"
    :> Header "api-key" Text
    :> ReqBody '[JSON] GeometryUpdateReq
    :> Put '[JSON] APISuccess

geometryUpdateClient :: Text -> Context.City -> Maybe Text -> GeometryUpdateReq -> EulerClient APISuccess
geometryUpdateClient = client geometryUpdateApi

geometryUpdateApi :: Proxy GeometryUpdateAPI
geometryUpdateApi = Proxy

updateGeometry ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  Context.City ->
  Text ->
  Text ->
  Maybe Text ->
  m ()
updateGeometry merchant city region newGeom newGeomGeoJson = do
  let internalUrl = merchant.driverOfferBaseUrl
  let merchantId = merchant.driverOfferMerchantId
  let req = GeometryUpdateReq region newGeom newGeomGeoJson
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  void $ try @_ @SomeException $ EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (geometryUpdateClient merchantId city (Just merchant.driverOfferApiKey) req) "GeometryUpdate" geometryUpdateApi

data VehicleServiceTierInfo = VehicleServiceTierInfo
  { serviceTierType :: ServiceTierType,
    serviceTierName :: Text,
    vehicleIconUrl :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GetVehicleServiceTiersAPI =
  "internal"
    :> Capture "merchantId" Text
    :> Capture "merchantCity" Context.City
    :> "vehicleServiceTiers"
    :> Header "token" Text
    :> Get '[JSON] [VehicleServiceTierInfo]

getVehicleServiceTiersClient :: Text -> Context.City -> Maybe Text -> EulerClient [VehicleServiceTierInfo]
getVehicleServiceTiersClient = client getVehicleServiceTiersApi

getVehicleServiceTiersApi :: Proxy GetVehicleServiceTiersAPI
getVehicleServiceTiersApi = Proxy

getVehicleServiceTiers ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Merchant ->
  Context.City ->
  m [VehicleServiceTierInfo]
getVehicleServiceTiers merchant city = do
  let apiKey = merchant.driverOfferApiKey
  let internalUrl = merchant.driverOfferBaseUrl
  let merchantId = merchant.driverOfferMerchantId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getVehicleServiceTiersClient merchantId city (Just apiKey)) "GetVehicleServiceTiers" getVehicleServiceTiersApi

-- Ride feedback (driver platform's /internal/booking/{bookingId}/feedback). Questions, answers and targeting
-- live in driver-app; rider-app forwards the rider app's calls and runs the actions an answer triggers,
-- reporting each result back. Arguments are the merchant's driver-offer API key and URL, then the
-- driver platform's booking id.

type RideFeedbackAPI =
  "internal"
    :> "booking"
    :> Capture "bookingId" Text
    :> "feedback"
    :> ( "questions"
           :> Header "token" Text
           :> QueryParam "language" Language
           :> Get '[JSON] RideFeedback.QuestionsRes
           :<|> Header "token" Text
             :> ReqBody '[JSON] RideFeedbackAPI.SubmitRideFeedbackReq
             :> Post '[JSON] RideFeedback.SubmitFeedbackRes
           :<|> "response"
             :> Capture "responseId" Text
             :> ( "actionResults"
                    :> Header "token" Text
                    :> ReqBody '[JSON] RideFeedback.ReportActionResultsReq
                    :> Post '[JSON] APISuccess
                    :<|> "retryableActions"
                      :> Header "token" Text
                      :> Get '[JSON] RideFeedback.RetryableActionsRes
                )
       )

rideFeedbackApi :: Proxy RideFeedbackAPI
rideFeedbackApi = Proxy

rideFeedbackQuestionsClient :: Text -> Maybe Text -> Maybe Language -> EulerClient RideFeedback.QuestionsRes
rideFeedbackSubmitClient :: Text -> Maybe Text -> RideFeedbackAPI.SubmitRideFeedbackReq -> EulerClient RideFeedback.SubmitFeedbackRes
rideFeedbackActionResultsClient :: Text -> Text -> Maybe Text -> RideFeedback.ReportActionResultsReq -> EulerClient APISuccess
rideFeedbackRetryableActionsClient :: Text -> Text -> Maybe Text -> EulerClient RideFeedback.RetryableActionsRes
rideFeedbackQuestionsClient bookingId = let (q :<|> _ :<|> _) = client rideFeedbackApi bookingId in q

rideFeedbackSubmitClient bookingId = let (_ :<|> s :<|> _) = client rideFeedbackApi bookingId in s

rideFeedbackActionResultsClient bookingId responseId = let (_ :<|> _ :<|> r) = client rideFeedbackApi bookingId in let (a :<|> _) = r responseId in a

rideFeedbackRetryableActionsClient bookingId responseId = let (_ :<|> _ :<|> r) = client rideFeedbackApi bookingId in let (_ :<|> b) = r responseId in b

type RideFeedbackCallFlow m r =
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  )

callRideFeedbackApi :: (RideFeedbackCallFlow m r, FromJSON res, ToJSON res) => BaseUrl -> Text -> EulerClient res -> m res
callRideFeedbackApi internalUrl name call = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl call name rideFeedbackApi

rideFeedbackQuestions :: RideFeedbackCallFlow m r => Text -> BaseUrl -> Text -> Maybe Language -> m RideFeedback.QuestionsRes
rideFeedbackQuestions apiKey internalUrl bppBookingId language =
  callRideFeedbackApi internalUrl "RideFeedbackQuestions" (rideFeedbackQuestionsClient bppBookingId (Just apiKey) language)

rideFeedbackSubmit :: RideFeedbackCallFlow m r => Text -> BaseUrl -> Text -> RideFeedbackAPI.SubmitRideFeedbackReq -> m RideFeedback.SubmitFeedbackRes
rideFeedbackSubmit apiKey internalUrl bppBookingId req =
  callRideFeedbackApi internalUrl "RideFeedbackSubmit" (rideFeedbackSubmitClient bppBookingId (Just apiKey) req)

rideFeedbackActionResults :: RideFeedbackCallFlow m r => Text -> BaseUrl -> Text -> Text -> [RideFeedback.RideFeedbackActionResult] -> m APISuccess
rideFeedbackActionResults apiKey internalUrl bppBookingId responseId results =
  callRideFeedbackApi internalUrl "RideFeedbackActionResults" (rideFeedbackActionResultsClient bppBookingId responseId (Just apiKey) RideFeedback.ReportActionResultsReq {RideFeedback.results})

rideFeedbackRetryableActions :: RideFeedbackCallFlow m r => Text -> BaseUrl -> Text -> Text -> m RideFeedback.RetryableActionsRes
rideFeedbackRetryableActions apiKey internalUrl bppBookingId responseId =
  callRideFeedbackApi internalUrl "RideFeedbackRetryableActions" (rideFeedbackRetryableActionsClient bppBookingId responseId (Just apiKey))

data SharedCabAllocationReq = SharedCabAllocationReq
  { bookingId :: Text,
    driverId :: Text,
    seats :: Maybe Int,
    boardingCode :: Maybe Text,
    vehicleNumber :: Maybe Text,
    boardStopCode :: Maybe Text,
    etaSeconds :: Maybe Int,
    fare :: HighPrecMoney,
    -- the rest are set only for an offer the driver accepts or declines
    offerExpiresAt :: Maybe UTCTime,
    firstName :: Maybe Text,
    dropStopCode :: Maybe Text,
    boardStop :: Maybe Text,
    dropStop :: Maybe Text,
    boardStopAddress :: Maybe Text,
    dropStopAddress :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

type SharedCabAllocationFCMAPI =
  "internal"
    :> "sharedCabAllocationFCM"
    :> ReqBody '[JSON] SharedCabAllocationReq
    :> Header "token" Text
    :> Post '[JSON] APISuccess

sharedCabAllocationFCMClient :: SharedCabAllocationReq -> Maybe Text -> EulerClient APISuccess
sharedCabAllocationFCMClient = client sharedCabAllocationFCMApi

sharedCabAllocationFCMApi :: Proxy SharedCabAllocationFCMAPI
sharedCabAllocationFCMApi = Proxy

sharedCabAllocationFCM ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  SharedCabAllocationReq ->
  m APISuccess
sharedCabAllocationFCM apiKey internalUrl req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (sharedCabAllocationFCMClient req (Just apiKey)) "SharedCabAllocationFCM" sharedCabAllocationFCMApi

data SharedCabCheckInReq = SharedCabCheckInReq
  { driverId :: Text,
    routeCode :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

type SharedCabCheckInFCMAPI =
  "internal"
    :> "sharedCabCheckInFCM"
    :> ReqBody '[JSON] SharedCabCheckInReq
    :> Header "token" Text
    :> Post '[JSON] APISuccess

sharedCabCheckInFCMClient :: SharedCabCheckInReq -> Maybe Text -> EulerClient APISuccess
sharedCabCheckInFCMClient = client sharedCabCheckInFCMApi

sharedCabCheckInFCMApi :: Proxy SharedCabCheckInFCMAPI
sharedCabCheckInFCMApi = Proxy

sharedCabCheckInFCM ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  SharedCabCheckInReq ->
  m APISuccess
sharedCabCheckInFCM apiKey internalUrl req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (sharedCabCheckInFCMClient req (Just apiKey)) "SharedCabCheckInFCM" sharedCabCheckInFCMApi

data NudgeStop = NudgeStop
  { code :: Text,
    name :: Text,
    point :: LatLong
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data OnRouteCab = OnRouteCab
  { vehicleNumber :: Text,
    nextIdx :: Int
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data NudgeRoute = NudgeRoute
  { routeCode :: Text,
    routeName :: Text,
    stops :: [NudgeStop],
    ahead :: [Int],
    onRoute :: [OnRouteCab]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data NudgeTunables = NudgeTunables
  { minRiders :: Int,
    maxLookups :: Int,
    idleRadiusM :: Int,
    mergeRadiusM :: Int,
    maxOptions :: Int,
    maxIdlePerRoute :: Int,
    expiresAt :: UTCTime
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data SharedCabDemandNudgeReq = SharedCabDemandNudgeReq
  { routes :: [NudgeRoute],
    onRoutePlates :: [Text],
    tunables :: NudgeTunables
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

type SharedCabDemandNudgeAPI =
  "internal"
    :> "sharedCab"
    :> Capture "merchantId" Text
    :> "demandNudge"
    :> ReqBody '[JSON] SharedCabDemandNudgeReq
    :> Header "token" Text
    :> Post '[JSON] APISuccess

sharedCabDemandNudgeClient :: Text -> SharedCabDemandNudgeReq -> Maybe Text -> EulerClient APISuccess
sharedCabDemandNudgeClient = client sharedCabDemandNudgeApi

sharedCabDemandNudgeApi :: Proxy SharedCabDemandNudgeAPI
sharedCabDemandNudgeApi = Proxy

sharedCabDemandNudge ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  SharedCabDemandNudgeReq ->
  m APISuccess
sharedCabDemandNudge apiKey internalUrl driverMerchantId req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (sharedCabDemandNudgeClient driverMerchantId req (Just apiKey)) "SharedCabDemandNudge" sharedCabDemandNudgeApi

newtype SharedCabDriverCallNumberResp = SharedCabDriverCallNumberResp {driverNumber :: Text}
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

type SharedCabDriverCallNumberAPI =
  "internal"
    :> "sharedCab"
    :> "driver"
    :> Capture "driverId" Text
    :> "callNumber"
    :> Header "token" Text
    :> Get '[JSON] SharedCabDriverCallNumberResp

sharedCabDriverCallNumberClient :: Text -> Maybe Text -> EulerClient SharedCabDriverCallNumberResp
sharedCabDriverCallNumberClient = client sharedCabDriverCallNumberApi

sharedCabDriverCallNumberApi :: Proxy SharedCabDriverCallNumberAPI
sharedCabDriverCallNumberApi = Proxy

sharedCabDriverCallNumber ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m SharedCabDriverCallNumberResp
sharedCabDriverCallNumber apiKey internalUrl driverId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (sharedCabDriverCallNumberClient driverId (Just apiKey)) "SharedCabDriverCallNumber" sharedCabDriverCallNumberApi

-- Ride run (BAP -> BPP): a passenger left a shared ride-hailing run; the BPP marks the given stop points as done on
-- the run's ride so the driver no longer has to go there. Only points no remaining passenger uses are sent.
newtype RideRunSkipStopsReq = RideRunSkipStopsReq
  { points :: [LatLong]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

type RideRunSkipStopsAPI =
  "internal"
    :> "rideRun"
    :> Capture "rideId" Text
    :> "skipStops"
    :> Header "token" Text
    :> ReqBody '[JSON] RideRunSkipStopsReq
    :> Post '[JSON] APISuccess

rideRunSkipStopsClient :: Text -> Maybe Text -> RideRunSkipStopsReq -> EulerClient APISuccess
rideRunSkipStopsClient = client rideRunSkipStopsApi

rideRunSkipStopsApi :: Proxy RideRunSkipStopsAPI
rideRunSkipStopsApi = Proxy

rideRunSkipStops ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  RideRunSkipStopsReq ->
  m APISuccess
rideRunSkipStops apiKey internalUrl bppRideId req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (rideRunSkipStopsClient bppRideId (Just apiKey) req) "RideRunSkipStops" rideRunSkipStopsApi

-- | The corporate shuttle: a confirmed session's trips, each with its stops and times (shuttle_trip), sent to the BPP,
-- which makes them its runs (dynamic-offer-driver-app's API.Internal.CorporateShuttle).
data CorporatePlannedStop = CorporatePlannedStop
  { code :: Text,
    name :: Maybe Text,
    lat :: Double,
    lon :: Double,
    time :: Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data CorporatePlannedTrip = CorporatePlannedTrip
  { tripId :: Text,
    routeCode :: Text,
    session :: Text,
    timeSlot :: Maybe Text,
    stops :: [CorporatePlannedStop]
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data CorporatePlannedRunsReq = CorporatePlannedRunsReq
  { serviceDate :: Day,
    trips :: [CorporatePlannedTrip]
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data CorporatePlannedRunsRes = CorporatePlannedRunsRes
  { created :: Int,
    existing :: Int,
    failures :: [Text]
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type CorporatePlannedRunsAPI =
  "internal"
    :> "corporateShuttle"
    :> Capture "merchantId" Text
    :> Capture "merchantOperatingCityId" Text
    :> "plannedRuns"
    :> Header "token" Text
    :> ReqBody '[JSON] CorporatePlannedRunsReq
    :> Post '[JSON] CorporatePlannedRunsRes

corporatePlannedRunsClient :: Text -> Text -> Maybe Text -> CorporatePlannedRunsReq -> EulerClient CorporatePlannedRunsRes
corporatePlannedRunsClient = client (Proxy @CorporatePlannedRunsAPI)

corporatePlannedRuns ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  CorporatePlannedRunsReq ->
  m CorporatePlannedRunsRes
corporatePlannedRuns apiKey internalUrl driverMerchantId driverCityId req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BPP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (corporatePlannedRunsClient driverMerchantId driverCityId (Just apiKey) req) "CorporatePlannedRuns" (Proxy @CorporatePlannedRunsAPI)
