{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.CallBAPInternal where

import qualified API.Types.UI.FRFSFleetOperator as FRFSFleetOperatorAPI
import API.Types.UI.MeterRide
import qualified API.Types.UI.PickupInstructions as PickupInstructions
import qualified API.Types.UI.TicketVerify as TicketVerifyAPI
import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import BecknV2.OnDemand.Settlement (PaymentChargeDetails)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as LBS
import qualified Data.HashMap.Strict as HM
import qualified Data.Text
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.Time.Calendar (Day)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.MultimodalTicketVerify as TicketVerifyExtra
import Domain.Types.Ride as DRide
import qualified Domain.Types.ServiceTierType as DVST
import qualified Domain.Types.VehicleVariant as DVeh
import EulerHS.Types (EulerClient, client)
import qualified Kernel.External.Maps.Types as Maps
import Kernel.External.Slack.Types
import Kernel.Prelude
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error (ExternalAPICallError (..))
import Kernel.Types.Id (Id)
import Kernel.Utils.Common hiding (Error)
import Kernel.Utils.Dhall (FromDhall)
import qualified Kernel.Utils.Servant.Client as EC
import Network.HTTP.Types (Status (..))
import Servant hiding (throwError)
import Servant.Client (ClientError (..), ResponseF (..))
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.Type as SLT
import Tools.Error (BapProxyError (..))
import qualified Tools.Fields as Fields
import Tools.Metrics (CoreMetrics)

data FeedbackAnswer = FeedbackAnswer
  { questionId :: Text,
    answer :: [Text]
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

data FeedbackReq = FeedbackReq
  { rideId :: Id DRide.Ride,
    ratingValue :: Int,
    feedbackDetails :: Maybe Text,
    feedbackAnswers :: Maybe [FeedbackAnswer]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data AppBackendBapInternal = AppBackendBapInternal
  { name :: Text,
    url :: BaseUrl,
    apiKey :: Text,
    internalKey :: Text
  }
  deriving (Generic, FromDhall)

type FeedBackAPI =
  "internal"
    :> "feedback"
    :> "rateRide"
    :> Header "token" Text
    :> ReqBody '[JSON] FeedbackReq
    :> Post '[JSON] APISuccess

feedbackClient :: Maybe Text -> FeedbackReq -> EulerClient APISuccess
feedbackClient = client (Proxy @FeedBackAPI)

feedbackApi :: Proxy FeedBackAPI
feedbackApi = Proxy

feedback ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  FeedbackReq ->
  m APISuccess
feedback apiKey internalUrl request = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (feedbackClient (Just apiKey) request) "FeedBack" feedbackApi

type StopEventsAPI =
  "internal"
    :> "stopEvents"
    :> "stop"
    :> Header "token" Text
    :> ReqBody '[JSON] StopEventsReq
    :> Post '[JSON] APISuccess

data StopEventsReq = StopEventsReq
  { action :: StopAction,
    rideId :: Id DRide.Ride,
    stopOrder :: Int,
    waitingTimeStart :: UTCTime,
    waitingTimeEnd :: Maybe UTCTime
    -- stopId :: Id DRide.Stop
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data StopAction = Depart | Arrive
  deriving (Generic, ToJSON, FromJSON, ToSchema)

stopEventsClient :: Maybe Text -> StopEventsReq -> EulerClient APISuccess
stopEventsClient = client (Proxy @StopEventsAPI)

stopEventsApi :: Proxy StopEventsAPI
stopEventsApi = Proxy

stopEvents ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  StopEventsReq ->
  m APISuccess
stopEvents apiKey internalUrl request = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (stopEventsClient (Just apiKey) request) "StopEvents" stopEventsApi

-- | A passenger of a shared ride-hailing run, as the rider platform knows them (see the rider app's RideRunInternal).
-- The driver platform keeps no copy: it reads them live for the driver's ride screen.
data RideRunPassenger = RideRunPassenger
  { bookingId :: Text,
    rideId :: Text,
    personId :: Text,
    name :: Text,
    bookingStatus :: Text,
    rideStatus :: Text,
    pickupLat :: Double,
    pickupLon :: Double,
    pickupAddress :: Text,
    dropLat :: Double,
    dropLon :: Double,
    dropAddress :: Text,
    -- | All but the last 4 digits hidden: the driver sees which passenger they are calling, never the number itself.
    maskedMobileNumber :: Maybe Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type RideRunPassengersAPI =
  "internal"
    :> "rideRun"
    :> Capture "bppRideId" Text
    :> "passengers"
    :> Header "token" Text
    :> Get '[JSON] [RideRunPassenger]

rideRunPassengersClient :: Text -> Maybe Text -> EulerClient [RideRunPassenger]
rideRunPassengersClient = client (Proxy @RideRunPassengersAPI)

rideRunPassengersApi :: Proxy RideRunPassengersAPI
rideRunPassengersApi = Proxy

getRideRunPassengers ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m [RideRunPassenger]
getRideRunPassengers apiKey internalUrl bppRideId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (rideRunPassengersClient bppRideId (Just apiKey)) "GetRideRunPassengers" rideRunPassengersApi

-- | A run passenger's number (the rider app's RideRunPassengerPhone), to bridge the driver's call to them. Never sent
-- on to the driver app.
data RideRunPassengerPhone = RideRunPassengerPhone
  { mobileNumber :: Text,
    mobileCountryCode :: Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type RideRunPassengerPhoneAPI =
  "internal"
    :> "rideRun"
    :> Capture "bppRideId" Text
    :> "passenger"
    :> Capture "bookingId" Text
    :> "phone"
    :> Header "token" Text
    :> Get '[JSON] RideRunPassengerPhone

rideRunPassengerPhoneClient :: Text -> Text -> Maybe Text -> EulerClient RideRunPassengerPhone
rideRunPassengerPhoneClient = client (Proxy @RideRunPassengerPhoneAPI)

rideRunPassengerPhoneApi :: Proxy RideRunPassengerPhoneAPI
rideRunPassengerPhoneApi = Proxy

getRideRunPassengerPhone ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  m RideRunPassengerPhone
getRideRunPassengerPhone apiKey internalUrl bppRideId bookingId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (rideRunPassengerPhoneClient bppRideId bookingId (Just apiKey)) "GetRideRunPassengerPhone" rideRunPassengerPhoneApi

-- | A point of a corporate-shuttle run, as the rider app's RideRunPoint.
data CorporateRunPoint = CorporateRunPoint
  { lat :: Double,
    lon :: Double,
    address :: Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

-- | A driver was assigned to a corporate-shuttle run (see the rider app's RideRunInternal corporateShuttle/runAssigned):
-- the rider app puts the trip's employees for that date on the run's ride.
data CorporateRunAssignedReq = CorporateRunAssignedReq
  { bppBookingId :: Text,
    bppRideId :: Text,
    tripId :: Text,
    serviceDate :: Day,
    startTime :: UTCTime,
    routeCode :: Maybe Text,
    runPickup :: CorporateRunPoint,
    runDrop :: CorporateRunPoint,
    driverName :: Text,
    driverMobileNumber :: Text,
    driverMobileCountryCode :: Maybe Text,
    vehicleNumber :: Text,
    vehicleModel :: Text,
    vehicleColor :: Maybe Text,
    vehicleVariant :: Text,
    vehicleServiceTierType :: Text,
    -- where the run's driver is tracked (the ride's tracking URL): every employee's ride tracks this one driver
    trackingUrl :: Maybe Text,
    -- the ride waits for the driver to activate it at the run's pickup (UPCOMING); the ACTIVATED run event follows
    awaitingActivation :: Maybe Bool,
    -- this platform's subscriber id (the run's merchant's): the rider app keys the run's bookings to it (bpp_details)
    bppSubscriberId :: Maybe Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data CorporateRunAssignedRes = CorporateRunAssignedRes
  { bookingIds :: [Text],
    bppRideId :: Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type CorporateRunAssignedAPI =
  "internal"
    :> "corporateShuttle"
    :> "runAssigned"
    :> Header "token" Text
    :> ReqBody '[JSON] CorporateRunAssignedReq
    :> Post '[JSON] CorporateRunAssignedRes

corporateRunAssignedClient :: Maybe Text -> CorporateRunAssignedReq -> EulerClient CorporateRunAssignedRes
corporateRunAssignedClient = client (Proxy @CorporateRunAssignedAPI)

corporateRunAssignedApi :: Proxy CorporateRunAssignedAPI
corporateRunAssignedApi = Proxy

corporateRunAssigned ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  CorporateRunAssignedReq ->
  m CorporateRunAssignedRes
corporateRunAssigned apiKey internalUrl req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (corporateRunAssignedClient (Just apiKey) req) "CorporateRunAssigned" corporateRunAssignedApi

-- | Something happened to a corporate-shuttle run (see the rider app's RideRunInternal corporateShuttle/runEvent): its
-- employees' rides follow it. The event is the rider app's CorporateRunEvent constructor name.
data CorporateRunEventReq = CorporateRunEventReq
  { bppBookingId :: Text,
    bppRideId :: Maybe Text,
    event :: Text,
    stopLat :: Maybe Double,
    stopLon :: Maybe Double,
    cancelledBy :: Maybe Text,
    message :: Maybe Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type CorporateRunEventAPI =
  "internal"
    :> "corporateShuttle"
    :> "runEvent"
    :> Header "token" Text
    :> ReqBody '[JSON] CorporateRunEventReq
    :> Post '[JSON] APISuccess

corporateRunEventClient :: Maybe Text -> CorporateRunEventReq -> EulerClient APISuccess
corporateRunEventClient = client (Proxy @CorporateRunEventAPI)

corporateRunEventApi :: Proxy CorporateRunEventAPI
corporateRunEventApi = Proxy

corporateRunEvent ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  CorporateRunEventReq ->
  m APISuccess
corporateRunEvent apiKey internalUrl req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (corporateRunEventClient (Just apiKey) req) "CorporateRunEvent" corporateRunEventApi

-- | The driver confirmed who got in at a pickup of a ride run (see the rider app's RideRunInternal confirmPickup).
data ConfirmRunPickupReq = ConfirmRunPickupReq
  { boardedBookingIds :: [Text],
    noShowBookingIds :: [Text],
    -- | The stop's Location id on the ride (as in the arrived/departed stop calls). The BPP adds the boarded count
    -- to the driver's per-stop pickup count, which ranks NYOwned drivers for later runs; the BAP ignores it.
    stopId :: Maybe Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type ConfirmRunPickupAPI =
  "internal"
    :> "rideRun"
    :> Capture "bppRideId" Text
    :> "confirmPickup"
    :> Header "token" Text
    :> ReqBody '[JSON] ConfirmRunPickupReq
    :> Post '[JSON] APISuccess

confirmRunPickupClient :: Text -> Maybe Text -> ConfirmRunPickupReq -> EulerClient APISuccess
confirmRunPickupClient = client (Proxy @ConfirmRunPickupAPI)

confirmRunPickupApi :: Proxy ConfirmRunPickupAPI
confirmRunPickupApi = Proxy

confirmRunPickup ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  ConfirmRunPickupReq ->
  m APISuccess
confirmRunPickup apiKey internalUrl bppRideId req = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (confirmRunPickupClient bppRideId (Just apiKey) req) "ConfirmRunPickup" confirmRunPickupApi

data SharedRunPassenger = SharedRunPassenger
  { ticketBookingId :: Text,
    firstName :: Text,
    seats :: Int,
    boardStopCode :: Text,
    dropStopCode :: Text,
    boarded :: Bool,
    fare :: HighPrecMoney
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type SharedRunPassengersAPI =
  "internal"
    :> "sharedCab"
    :> "ride"
    :> Capture "rideId" Text
    :> "passengers"
    :> Header "token" Text
    :> Get '[JSON] [SharedRunPassenger]

sharedRunPassengersClient :: Text -> Maybe Text -> EulerClient [SharedRunPassenger]
sharedRunPassengersClient = client (Proxy @SharedRunPassengersAPI)

sharedRunPassengersApi :: Proxy SharedRunPassengersAPI
sharedRunPassengersApi = Proxy

getSharedRunPassengers ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m [SharedRunPassenger]
getSharedRunPassengers apiKey internalUrl runRideId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (sharedRunPassengersClient runRideId (Just apiKey)) "GetSharedRunPassengers" sharedRunPassengersApi

-- manually added this for BAP internal API generated by DSL in rider side. (request types is same so didn't had to create one here)
type MeterRideAddDestinationAPI =
  "internal"
    :> Capture "bppRideId" Text
    :> "addDestination"
    :> Header "token" Text
    :> ReqBody '[JSON] MeterRideAddDestinationReq
    :> Post '[JSON] APISuccess

meterRideAddDestinationClient :: Text -> Maybe Text -> MeterRideAddDestinationReq -> EulerClient APISuccess
meterRideAddDestinationClient = client (Proxy @MeterRideAddDestinationAPI)

meterRideAddDestinationAPI :: Proxy MeterRideAddDestinationAPI
meterRideAddDestinationAPI = Proxy

meterRideAddDestination ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  MeterRideAddDestinationReq ->
  m APISuccess
meterRideAddDestination apiKey internalUrl rideId request = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (meterRideAddDestinationClient rideId (Just apiKey) request) "StopEvents" meterRideAddDestinationAPI

type GetCustomerReferralInfoAPI =
  "internal"
    :> "getCustomerInfo"
    :> Header "token" Data.Text.Text
    :> ReqBody '[JSON] SendRecietRequest
    :> Get '[JSON] CustomerInfoResponse

data CustomerInfoResponse = CustomerInfoResponse
  { alreadyReferred :: Maybe Bool,
    isMultipleDeviceIdExist :: Maybe Bool
  }
  deriving (Generic, ToJSON, FromJSON)

getCustomerReferralInfoClient :: Maybe Text -> SendRecietRequest -> EulerClient CustomerInfoResponse
getCustomerReferralInfoClient = client (Proxy @GetCustomerReferralInfoAPI)

getCustomerReferralInfoAPI :: Proxy GetCustomerReferralInfoAPI
getCustomerReferralInfoAPI = Proxy

getCustomerReferralInfo ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  SendRecietRequest ->
  m CustomerInfoResponse
getCustomerReferralInfo apiKey internalUrl request = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getCustomerReferralInfoClient (Just apiKey) request) "StopEvents" getCustomerReferralInfoAPI

type GetInsuranceInfoAPI =
  "internal"
    :> "insurance"
    :> Capture "rideId" Text
    :> Header "token" Text
    :> Get '[JSON] InsuranceAPIEntity

data InsuranceAPIEntity = InsuranceAPIEntity
  { certificateUrl :: Maybe Text,
    plan :: Maybe Text,
    policyId :: Maybe Text,
    policyNumber :: Maybe Text,
    message :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

getInsuranceInfo ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m InsuranceAPIEntity
getInsuranceInfo apiKey internalUrl rideId = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getInsuranceInfoClient rideId (Just apiKey)) "GetInsuranceInfo" getInsuranceInfoAPI

getInsuranceInfoClient :: Text -> Maybe Text -> EulerClient InsuranceAPIEntity
getInsuranceInfoClient = client (Proxy @GetInsuranceInfoAPI)

getInsuranceInfoAPI :: Proxy GetInsuranceInfoAPI
getInsuranceInfoAPI = Proxy

type RideSearchExpiredAPI =
  "internal"
    :> "rideSearchExpired"
    :> Header "token" Text
    :> ReqBody '[JSON] RideSearchExpiredReq
    :> Post '[JSON] APISuccess

newtype RideSearchExpiredReq = RideSearchExpiredReq
  {transactionId :: Text}
  deriving (Generic, ToJSON, FromJSON)

rideSearchExpiredClient :: Maybe Text -> RideSearchExpiredReq -> EulerClient APISuccess
rideSearchExpiredClient = client (Proxy @RideSearchExpiredAPI)

rideSearchExpiredAPI :: Proxy RideSearchExpiredAPI
rideSearchExpiredAPI = Proxy

rideSearchExpired ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  RideSearchExpiredReq ->
  m APISuccess
rideSearchExpired apiKey internalUrl request = do
  logInfo "BPP handle rideSearchExpired callBAPInternal"
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (rideSearchExpiredClient (Just apiKey) request) "rideSearchExpired" rideSearchExpiredAPI

type GetPickupInstructionsAPI =
  "internal"
    :> Capture "rideId" Text
    :> "pickupInstructions"
    :> Header "token" Text
    :> Get '[JSON] PickupInstructions.PickupInstructionResp

getPickupInstructionsClient :: Text -> Maybe Text -> EulerClient PickupInstructions.PickupInstructionResp
getPickupInstructionsClient = client (Proxy @GetPickupInstructionsAPI)

getPickupInstructionsAPI :: Proxy GetPickupInstructionsAPI
getPickupInstructionsAPI = Proxy

getPickupInstructions ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m PickupInstructions.PickupInstructionResp
getPickupInstructions apiKey internalUrl rideId = do
  logInfo $ "CallBAPInternal: Calling BAP internal API for pickup instructions, rideId: " <> rideId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (getPickupInstructionsClient rideId (Just apiKey)) "GetPickupInstructions" getPickupInstructionsAPI

-- One-shot assignment (docs/backend/design/one-shot-assign-plan.md): the single callback that
-- replaces on_select/init/on_init/confirm/on_confirm for enabled value-add-NP BAPs.
-- Carries everything the BAP needs to create quote + booking + ride in one go.
type OneShotAssignAPI =
  "internal"
    :> "oneShotAssign"
    :> Header "token" Text
    :> ReqBody '[JSON] OneShotAssignReq
    :> Post '[JSON] APISuccess

data OneShotAssignReq = OneShotAssignReq
  { transactionId :: Text,
    bppEstimateId :: Text,
    bppQuoteId :: Text,
    bppBookingId :: Text,
    bppRideId :: Text,
    currency :: Currency,
    estimatedFare :: HighPrecMoney,
    commission :: Maybe HighPrecMoney,
    paymentCharge :: Maybe HighPrecMoney,
    paymentChargeBearer :: Maybe Text,
    paymentChargeDetails :: Maybe PaymentChargeDetails,
    fareBreakups :: [OneShotFareBreakupItem],
    quoteValidTill :: UTCTime,
    otp :: Text,
    -- | The BPP-served live-tracking URL (buildTrackingUrl). Carrying it here lets the
    -- BAP skip the Beckn track/on_track round trip, whose only effect for a
    -- value-add NP is copying this same URL onto the BAP ride.
    trackingUrl :: BaseUrl,
    driverDetails :: OneShotDriverDetails,
    vehicleDetails :: OneShotVehicleDetails,
    distanceToPickup :: Maybe Meters,
    durationToPickup :: Maybe Seconds,
    previousRideEndPos :: Maybe Maps.LatLong,
    isAlreadyFav :: Bool,
    favCount :: Maybe Int,
    isSafetyPlus :: Bool,
    isFreeRide :: Bool,
    specialLocationTag :: Maybe Text,
    isTierUpgrade :: Bool,
    assignedServiceTierName :: Maybe Text,
    billingCategory :: SLT.BillingCategory,
    oldBppBookingId :: Maybe Text,
    betterDriverAbortRadiusMeters :: Maybe Meters
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data OneShotDriverDetails = OneShotDriverDetails
  { name :: Text,
    mobileCountryCode :: Maybe Text,
    mobileNumber :: Text,
    rating :: Maybe Centesimal,
    registeredAt :: Maybe UTCTime,
    image :: Maybe Text,
    isDriverBirthDay :: Bool,
    accountId :: Maybe Text,
    -- | Driver's per-person Twilio call identity, when they have one.
    callIdentity :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data OneShotVehicleDetails = OneShotVehicleDetails
  { number :: Text,
    color :: Maybe Text,
    model :: Maybe Text,
    variant :: DVeh.VehicleVariant,
    serviceTierType :: DVST.ServiceTierType,
    serviceTierName :: Maybe Text,
    vehicleAge :: Maybe Months
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data OneShotFareBreakupItem = OneShotFareBreakupItem
  { title :: Text,
    amount :: HighPrecMoney
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

oneShotAssignClient :: Maybe Text -> OneShotAssignReq -> EulerClient APISuccess
oneShotAssignClient = client (Proxy @OneShotAssignAPI)

oneShotAssignAPI :: Proxy OneShotAssignAPI
oneShotAssignAPI = Proxy

oneShotAssign ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  OneShotAssignReq ->
  m APISuccess
oneShotAssign apiKey internalUrl request = do
  logInfo $ "CallBAPInternal: oneShotAssign for txn: " <> request.transactionId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (oneShotAssignClient (Just apiKey) request) "OneShotAssign" oneShotAssignAPI

type EKDLiveCallFeedbackAPI =
  "internal"
    :> "ekdLiveCallFeedback"
    :> Header "token" Text
    :> ReqBody '[JSON] EKDLiveCallFeedbackReq
    :> Post '[JSON] APISuccess

newtype EKDLiveCallFeedbackReq = EKDLiveCallFeedbackReq
  {rideId :: Text}
  deriving (Generic, ToJSON, FromJSON)

ekdLiveCallFeedbackClient :: Maybe Text -> EKDLiveCallFeedbackReq -> EulerClient APISuccess
ekdLiveCallFeedbackClient = client (Proxy @EKDLiveCallFeedbackAPI)

ekdLiveCallFeedbackAPI :: Proxy EKDLiveCallFeedbackAPI
ekdLiveCallFeedbackAPI = Proxy

ekdLiveCallFeedback ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  EKDLiveCallFeedbackReq ->
  m APISuccess
ekdLiveCallFeedback apiKey internalUrl request = do
  logInfo "CallBAPInternal: Calling BAP internal API for EKD live call feedback"
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (ekdLiveCallFeedbackClient (Just apiKey) request) "EKDLiveCallFeedback" ekdLiveCallFeedbackAPI

type UpdateCancellationFeeStatusAPI =
  "internal"
    :> "updateCancellationFeeStatus"
    :> Header "token" Text
    :> ReqBody '[JSON] UpdateCancellationFeeStatusReq
    :> Post '[JSON] APISuccess

newtype UpdateCancellationFeeStatusReq = UpdateCancellationFeeStatusReq
  {bppRideIds :: [Text]}
  deriving (Generic, ToJSON, FromJSON)

updateCancellationFeeStatusClient :: Maybe Text -> UpdateCancellationFeeStatusReq -> EulerClient APISuccess
updateCancellationFeeStatusClient = client (Proxy @UpdateCancellationFeeStatusAPI)

updateCancellationFeeStatusAPI :: Proxy UpdateCancellationFeeStatusAPI
updateCancellationFeeStatusAPI = Proxy

updateCancellationFeeStatus ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  UpdateCancellationFeeStatusReq ->
  m APISuccess
updateCancellationFeeStatus apiKey internalUrl request = do
  logInfo "CallBAPInternal: Calling BAP internal API for updating cancellation fee status"
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (updateCancellationFeeStatusClient (Just apiKey) request) "UpdateCancellationFeeStatus" updateCancellationFeeStatusAPI

-- Offer Discount API

type OfferDiscountAPI =
  "internal"
    :> "offerDiscount"
    :> Header "token" Text
    :> Capture "bppBookingId" Text
    :> ReqBody '[JSON] OfferDiscountReq
    :> Post '[JSON] OfferDiscountResp

data OfferDiscountReq = OfferDiscountReq
  { fareAmount :: Maybe HighPrecMoney,
    fareBreakups :: Maybe [FB.BreakupLine],
    serviceTier :: Maybe DVST.ServiceTierType,
    -- | Where the ride ended, or the drop it is moving to on an edit: a fixed price holds only for a ride that ends at the drop it was booked to.
    tripEndLocation :: Maybe Maps.LatLong
  }
  deriving (Generic, Show, ToJSON, FromJSON)

data OfferDiscountResp = OfferDiscountResp
  { discountAmount :: Maybe HighPrecMoney,
    driverMessages :: Maybe A.Value
  }
  deriving (Generic, ToJSON, FromJSON)

offerDiscountClient :: Maybe Text -> Text -> OfferDiscountReq -> EulerClient OfferDiscountResp
offerDiscountClient = client (Proxy @OfferDiscountAPI)

offerDiscountAPI :: Proxy OfferDiscountAPI
offerDiscountAPI = Proxy

getOfferDiscount ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  OfferDiscountReq ->
  m OfferDiscountResp
getOfferDiscount apiKey internalUrl bppBookingId req = do
  logInfo $ "CallBAPInternal: Getting offer discount for bppBookingId: " <> bppBookingId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (offerDiscountClient (Just apiKey) bppBookingId req) "GetOfferDiscount" offerDiscountAPI

refreshOfferDiscount ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "appBackendBapInternal" r AppBackendBapInternal,
    HasRequestId r
  ) =>
  DRB.Booking ->
  Maybe HighPrecMoney ->
  Maybe DVST.ServiceTierType ->
  DFP.FareParameters ->
  DFP.FareParameters ->
  m (Maybe HighPrecMoney)
refreshOfferDiscount booking currentDiscount mbNewServiceTier currentFareParams newFareParams =
  (.discountAmount) <$> refreshOfferDiscountWithTerms Nothing booking currentDiscount mbNewServiceTier currentFareParams newFareParams

refreshOfferDiscountWithTerms ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "appBackendBapInternal" r AppBackendBapInternal,
    HasRequestId r
  ) =>
  Maybe Maps.LatLong ->
  DRB.Booking ->
  Maybe HighPrecMoney ->
  Maybe DVST.ServiceTierType ->
  DFP.FareParameters ->
  DFP.FareParameters ->
  m OfferDiscountResp
refreshOfferDiscountWithTerms mbTripEndLocation booking currentDiscount mbNewServiceTier currentFareParams newFareParams
  | isNothing currentDiscount = pure (discountOnly Nothing)
  -- A fixed price is always re-priced: the rider side prices it on the final fare, so the two must agree even when the lines did not change.
  | not serviceTierChanged && isNothing booking.fixedPriceIncludedCharges && breakupLines currentFareParams == breakupLines newFareParams = pure (discountOnly currentDiscount)
  | otherwise = do
    appBackendBapInternal <- asks (.appBackendBapInternal)
    let reqBody =
          OfferDiscountReq
            { fareAmount = Just (FC.fareSum (withoutPaymentCharge newFareParams) Nothing),
              fareBreakups = Just (breakupLines newFareParams),
              serviceTier = if serviceTierChanged then mbNewServiceTier else Nothing,
              tripEndLocation = mbTripEndLocation
            }
    result <- withTryCatch "refreshOfferDiscount" $ getOfferDiscount appBackendBapInternal.apiKey appBackendBapInternal.url booking.id.getId reqBody
    case result of
      Right resp -> pure resp
      Left err -> do
        logError $ "Error refreshing offer discount for booking " <> booking.id.getId <> ", keeping current discount: " <> show err
        pure (discountOnly currentDiscount)
  where
    discountOnly amount = OfferDiscountResp {discountAmount = amount, driverMessages = Nothing}
    serviceTierChanged = maybe False (/= booking.vehicleServiceTier) mbNewServiceTier
    withoutPaymentCharge fp = fp {DFP.paymentProcessingFee = Nothing, DFP.paymentProcessingFeeTax = Nothing}
    breakupLines = FC.mkFareParamsBreakups True identity FB.BreakupLine . withoutPaymentCharge

-- FRFS Trip Manifest (proxy to rider-app only - needs FRFS ticket tables)

-- GET /v2/frfs/trip/{tripId}/route/{routeId}/manifest - Get passenger manifest
type FrfsTripManifestAPI =
  "internal"
    :> "frfs"
    :> "trip"
    :> Capture "tripId" Text
    :> "route"
    :> Capture "routeId" Text
    :> "manifest"
    :> Header "token" Text
    :> Get '[JSON] FRFSFleetOperatorAPI.FRFSTripPassengerManifestResp

frfsTripManifestClient :: Text -> Text -> Maybe Text -> EulerClient FRFSFleetOperatorAPI.FRFSTripPassengerManifestResp
frfsTripManifestClient = client (Proxy @FrfsTripManifestAPI)

frfsTripManifestAPI :: Proxy FrfsTripManifestAPI
frfsTripManifestAPI = Proxy

getFrfsTripManifest ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Text ->
  m FRFSFleetOperatorAPI.FRFSTripPassengerManifestResp
getFrfsTripManifest apiKey internalUrl tripId routeId = do
  logInfo $ "CallBAPInternal: Getting FRFS trip manifest for tripId: " <> tripId <> ", routeId: " <> routeId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (frfsTripManifestClient tripId routeId (Just apiKey)) "GetFrfsTripManifest" frfsTripManifestAPI

-- POST /internal/frfs/trip/{tripId}/notifyTripStarted - Notify confirmed passengers that the bus trip has started
type FrfsNotifyTripStartedAPI =
  "internal"
    :> "frfs"
    :> "trip"
    :> Capture "tripId" Text
    :> "notifyTripStarted"
    :> Header "token" Text
    :> Post '[JSON] APISuccess

frfsNotifyTripStartedClient :: Text -> Maybe Text -> EulerClient APISuccess
frfsNotifyTripStartedClient = client (Proxy @FrfsNotifyTripStartedAPI)

frfsNotifyTripStartedAPI :: Proxy FrfsNotifyTripStartedAPI
frfsNotifyTripStartedAPI = Proxy

notifyFrfsTripStarted ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m APISuccess
notifyFrfsTripStarted apiKey internalUrl tripId = do
  logInfo $ "CallBAPInternal: Notifying FRFS trip started for tripId: " <> tripId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (frfsNotifyTripStartedClient tripId (Just apiKey)) "NotifyFrfsTripStarted" frfsNotifyTripStartedAPI

type FrfsNotifyTripEndedAPI =
  "internal"
    :> "frfs"
    :> "trip"
    :> Capture "tripId" Text
    :> "notifyTripEnded"
    :> Header "token" Text
    :> Post '[JSON] APISuccess

frfsNotifyTripEndedClient :: Text -> Maybe Text -> EulerClient APISuccess
frfsNotifyTripEndedClient = client (Proxy @FrfsNotifyTripEndedAPI)

frfsNotifyTripEndedAPI :: Proxy FrfsNotifyTripEndedAPI
frfsNotifyTripEndedAPI = Proxy

notifyFrfsTripEnded ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  m APISuccess
notifyFrfsTripEnded apiKey internalUrl tripId = do
  logInfo $ "CallBAPInternal: Notifying FRFS trip ended for tripId: " <> tripId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (frfsNotifyTripEndedClient tripId (Just apiKey)) "NotifyFrfsTripEnded" frfsNotifyTripEndedAPI

-- Toll charge approval (BPP -> BAP): the BAP owns the rider, so it delivers the prompt.

type RequestTollChargeApprovalAPI =
  "internal"
    :> "tollChargeApproval"
    :> "request"
    :> Header "token" Text
    :> Capture "bppBookingId" Text
    :> ReqBody '[JSON] RequestTollChargeApprovalReq
    :> Post '[JSON] APISuccess

data RequestTollChargeApprovalReq = RequestTollChargeApprovalReq
  { bppRideId :: Text,
    tollNames :: Maybe [Text],
    amount :: HighPrecMoney,
    currency :: Currency,
    approvalTimeoutSeconds :: Int,
    requestId :: Text,
    requestedAt :: UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON)

requestTollChargeApprovalClient :: Maybe Text -> Text -> RequestTollChargeApprovalReq -> EulerClient APISuccess
requestTollChargeApprovalClient = client (Proxy @RequestTollChargeApprovalAPI)

requestTollChargeApprovalAPI :: Proxy RequestTollChargeApprovalAPI
requestTollChargeApprovalAPI = Proxy

requestTollChargeApproval ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  RequestTollChargeApprovalReq ->
  m APISuccess
requestTollChargeApproval apiKey internalUrl bppBookingId req = do
  logInfo $ "CallBAPInternal: Requesting toll charge approval for bppBookingId: " <> bppBookingId
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (requestTollChargeApprovalClient (Just apiKey) bppBookingId req) "RequestTollChargeApproval" requestTollChargeApprovalAPI

-- POST /internal/multimodal/ticket/verify - Proxy to BAP for scanned-QR ticket verification.
type PaymentChargeDetailsAPI =
  "internal"
    :> "paymentChargeDetails"
    :> Header "token" Text
    :> QueryParam' '[Required, Strict] "merchantId" Text
    :> QueryParam' '[Required, Strict] "city" Context.City
    :> QueryParam' '[Required, Strict] "paymentInstrument" Text
    :> Get '[JSON] (Maybe PaymentChargeDetails)

paymentChargeDetailsClient :: Maybe Text -> Text -> Context.City -> Text -> EulerClient (Maybe PaymentChargeDetails)
paymentChargeDetailsClient = client (Proxy @PaymentChargeDetailsAPI)

paymentChargeDetailsAPI :: Proxy PaymentChargeDetailsAPI
paymentChargeDetailsAPI = Proxy

getPaymentChargeDetails ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Context.City ->
  Text ->
  m (Maybe PaymentChargeDetails)
getPaymentChargeDetails apiKey internalUrl merchantShortId city paymentInstrument = do
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (paymentChargeDetailsClient (Just apiKey) merchantShortId city paymentInstrument) "GetPaymentChargeDetails" paymentChargeDetailsAPI

type MultimodalTicketVerifyAPI =
  "internal"
    :> "multimodal"
    :> "ticket"
    :> "verify"
    :> Header "token" Text
    :> QueryParam' '[Required, Strict] "merchantId" Text
    :> QueryParam' '[Required, Strict] "city" Context.City
    :> ReqBody '[JSON] TicketVerifyAPI.MultimodalTicketVerifyReq
    :> Post '[JSON] TicketVerifyExtra.MultimodalTicketVerifyResp

multimodalTicketVerifyClient :: Maybe Text -> Text -> Context.City -> TicketVerifyAPI.MultimodalTicketVerifyReq -> EulerClient TicketVerifyExtra.MultimodalTicketVerifyResp
multimodalTicketVerifyClient = client (Proxy @MultimodalTicketVerifyAPI)

multimodalTicketVerifyAPI :: Proxy MultimodalTicketVerifyAPI
multimodalTicketVerifyAPI = Proxy

postMultimodalTicketVerify ::
  ( MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  ) =>
  Text ->
  BaseUrl ->
  Text ->
  Context.City ->
  TicketVerifyAPI.MultimodalTicketVerifyReq ->
  m TicketVerifyExtra.MultimodalTicketVerifyResp
postMultimodalTicketVerify apiKey internalUrl merchantShortId city body = do
  logInfo $ "CallBAPInternal: Multimodal ticket verify for merchantShortId=" <> merchantShortId <> ", city=" <> show city
  internalEndPointHashMap <- asks (.internalEndPointHashMap)
  EC.callApiUnwrappingApiError (identity @Error) Nothing (Just "BAP_INTERNAL_API_ERROR") (Just internalEndPointHashMap) internalUrl (multimodalTicketVerifyClient (Just apiKey) merchantShortId city body) "MultimodalTicketVerify" multimodalTicketVerifyAPI
    `catch` \e -> case e of
      -- Passthrough rider-app's HTTP status + APIError envelope verbatim so
      -- the anna-checker client sees the real 4xx (e.g. bad ticket body → 400
      -- INVALID_REQUEST) instead of a generic 500 BAP_INTERNAL_API_ERROR.
      ExternalAPICallError _ _ (FailureResponse _ Response {responseStatusCode = Status code _, responseBody = bodyLBS}) -> do
        let httpCode = fromMaybe E500 (codeToHttpCode code)
        case A.decode bodyLBS :: Maybe APIError of
          Just APIError {errorCode, errorMessage, errorPayload} ->
            throwError $ BapProxyResponseError httpCode errorCode errorMessage errorPayload
          Nothing ->
            let bodyText = TE.decodeUtf8With TE.lenientDecode (LBS.toStrict bodyLBS)
             in throwError $ BapProxyResponseError httpCode "BAP_INTERNAL_API_ERROR" (Just bodyText) A.Null
      _ -> throwM e
