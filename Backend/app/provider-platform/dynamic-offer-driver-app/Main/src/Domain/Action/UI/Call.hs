{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Call
  ( CallRes (..),
    CallCallbackReq,
    CallAttachments (..),
    EntityType (..),
    CallCallbackRes,
    GetCustomerMobileNumberResp,
    GetDriverMobileNumberResp,
    GetCallStatusRes,
    AddOzonetelCampaignDataReq (..),
    initiateCallToCustomer,
    driverCallReq,
    buildDriverCallStatus,
    callStatusCallback,
    getCallStatus,
    directCallStatusCallback,
    getCustomerMobileNumber,
    getDriverMobileNumber,
    getCallTwillioAccessToken,
    CallTwillioAccessTokenRes (..),
    CallTwillioAccessTokenResp (..),
    toAccessTokenResp,
    getCallTwillioConnectedEntityTwiml,
    addCampaignData,
    handleCallStatus,
    getDriverPhone,
  )
where

import Data.Aeson (object, (.=))
import Data.Char (toUpper)
import qualified Data.HashMap.Strict as HMS
import Data.Map as DM
import qualified Data.Maybe as DM
import Data.OpenApi (ToSchema (..))
import qualified Data.Text as T
import qualified Data.Text.Lazy as DTL
import Data.Text.Lazy.Builder (fromString, toLazyText)
import Data.Time (timeToTimeOfDay, utctDayTime)
import Data.Time.Clock.POSIX (POSIXTime, utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Domain.Action.External.LiveEKD as LiveEKD
import qualified Domain.Action.UI.CallEvent as DCE
import qualified Domain.Action.UI.Ride.Common as RideCommon
import qualified Domain.Types.Booking as DB
import Domain.Types.CallStatus as CallStatus
import Domain.Types.CallStatus as DCallStatus
import qualified Domain.Types.CallStatus as SCS
import qualified Domain.Types.Common as DTC
import qualified Domain.Types.DeliveryPersonDetails as Fields
import qualified Domain.Types.DriverRCAssociation as Fields
import Domain.Types.EmptyDynamicParam
import qualified Domain.Types.Exophone as DExophone
import Domain.Types.External.LiveEKD as TLiveEKD
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DMSC
import Domain.Types.Person as Person
import qualified Domain.Types.Ride as SRide
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import Environment (Flow)
import qualified Environment as Fields
import qualified EulerHS.Prelude as EulerHS.Prelude
import Kernel.Beam.Functions
import qualified Kernel.External.Call as Call
import Kernel.External.Call.Exotel.Types
import Kernel.External.Call.Interface.Exotel (exotelStatusToInterfaceStatus)
import qualified Kernel.External.Call.Interface.Types as CallTypes
import qualified Kernel.External.Call.Ozonetel.Types as Ozonetel
import Kernel.External.Encryption as KE
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.Notification.FCM.Types as Fields
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto hiding (runInReplica)
import Kernel.Storage.Esqueleto.Config (EsqDBEnv)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Fields
import Kernel.Types.Beckn.Ack
import Kernel.Types.Id
import Kernel.Types.Version (DeviceType (..))
import Kernel.Utils.Common
import Kernel.Utils.IOLogging (LoggerEnv)
import Kernel.Utils.Servant.Client ()
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.SessionizerMetrics.Prometheus.Internal
import Lib.SessionizerMetrics.Types.Event
import Servant (FromHttpApiData (..))
import qualified SharedLogic.CallBAP as CallBAP
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified Storage.CachedQueries.Exophone as CQExophone
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.CallStatus as QCallStatus
import qualified Storage.Queries.DriverRCAssociation as DAQuery
import Storage.Queries.Person as PSQuery
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RiderDetails as QRD
import qualified Storage.Queries.VehicleRegistrationCertificate as RCQuery
import Text.XML as XML
import Tools.Call hiding (addCampaignData)
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Notifications hiding (priority)
import Tools.Utils (generateTwillioCallerIdentity)
import TransactionLogs.Types
import Web.JWT (Algorithm (HS256), ClaimsMap (..), JOSEHeader (..), JWTClaimsSet (..), encodeSigned, hmacSecret, numericDate, stringOrURI)

data EntityType = CUSTOMER | DRIVER
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, ToParamSchema)

data Response = Response
  { say :: Maybe String,
    dial :: Maybe Dial
  }
  deriving stock (Generic, Show)

newtype Dial = Dial
  { client :: Maybe String
  }
  deriving stock (Generic, Show)

instance FromHttpApiData EntityType where
  parseUrlPiece txt = case T.toLower txt of
    "customer" -> Right Domain.Action.UI.Call.CUSTOMER
    "driver" -> Right Domain.Action.UI.Call.DRIVER
    _ -> Left "Invalid EntityType"

newtype CallRes = CallRes
  { callId :: Id SCS.CallStatus
  }
  deriving (Generic, Eq, Show, FromJSON, ToJSON, ToSchema)

-- | Simplified request for adding Ozonetel campaign data (only name and phoneNumber from frontend)
data AddOzonetelCampaignDataReq = AddOzonetelCampaignDataReq
  { name :: Text,
    phoneNumber :: Text,
    expiryDate :: Maybe Text,
    priority :: Maybe Int,
    skill :: Maybe Text,
    agentId :: Maybe Text,
    skipNameFieldValidation :: Maybe Bool
  }
  deriving (Generic, Eq, Show, FromJSON, ToJSON, ToSchema)

type CallCallbackReq = ExotelCallCallbackReq CallAttachments

data CallAttachments = CallAttachments
  { callStatusId :: Id SCS.CallStatus,
    entityId :: Text
  }
  deriving (Generic, Eq, Show, FromJSON, ToJSON, ToSchema)

data CallStatusAPIEntity = CallStatusAPIEntity
  { callStatusId :: Id CallStatus.CallStatus,
    entityId :: Maybe Text,
    status :: CallTypes.CallStatus
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

makeCallStatusAPIEntity :: CallStatus.CallStatus -> CallStatusAPIEntity
makeCallStatusAPIEntity CallStatus.CallStatus {..} =
  CallStatusAPIEntity
    { callStatusId = id,
      ..
    }

type CallCallbackRes = AckResponse

type GetCustomerMobileNumberResp = Text

type GetDriverMobileNumberResp = Text

type GetCallStatusRes = CallStatusAPIEntity

-- | Try to initiate a call driver -> customer
-- | A driver's call to the rider of their ride; on a shared-route run, to the rider of one seat (the rider platform
-- lists the run's passengers with their numbers, Domain.Action.UI.Ride.Common.fetchSharedRunPassengers).
initiateCallToCustomer :: Id SRide.Ride -> Id DMOC.MerchantOperatingCity -> Maybe Text -> Flow CallRes
initiateCallToCustomer rideId merchantOpCityId mbSeatBookingId = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  (customerPhone, providerPhone) <- case mbSeatBookingId of
    Just seatBookingId -> do
      unless (DTC.isSharedRouteTrip booking.tripCategory) $ throwError (InvalidRequest "Only a shared-route run has seats")
      when (ride.status `notElem` [SRide.UPCOMING, SRide.NEW, SRide.INPROGRESS]) $ throwError (RideInvalidStatus ("The run is not active: " <> show ride.status))
      passengers <- RideCommon.fetchSharedRunPassengers ride.id
      passenger <- find ((== seatBookingId) . CallBAPInternal.ticketBookingId) passengers & fromMaybeM (InvalidRequest $ "Booking " <> seatBookingId <> " is not a seat of this run")
      when (CallBAPInternal.dropped passenger) $ throwError (InvalidRequest "This rider has left the run")
      mobileNumber <- passenger.mobileNumber & fromMaybeM (InvalidRequest "The rider platform gave no number for this seat")
      driverPhone <- getDriverPhone ride
      pure (fromMaybe "+91" passenger.mobileCountryCode <> mobileNumber, driverPhone)
    Nothing -> getCustomerAndDriverPhones ride booking
  callStatusId <- generateGUID
  exotelResponse <- initiateCall booking.providerId merchantOpCityId (driverCallReq providerPhone customerPhone callStatusId rideId.getId)
  logTagInfo ("RideId: " <> getId rideId) "Call initiated from driver to customer."
  when (handleCallStatus exotelResponse.callStatus == DCallStatus.Failed) $ do
    void $ CallBAP.sendPhoneCallRequestUpdateToBAP booking ride
  callStatus <- buildDriverCallStatus callStatusId rideId.getId booking.providerId booking.merchantOperatingCityId exotelResponse
  _ <- QCallStatus.create callStatus
  return $ CallRes callStatusId

-- | A driver -> rider call keyed by `entityId` (a ride id), which the status callback carries back.
driverCallReq :: Text -> Text -> Id SCS.CallStatus -> Text -> InitiateCallReq CallAttachments
driverCallReq fromPhone toPhone callStatusId entityId =
  InitiateCallReq
    { fromPhoneNum = fromPhone,
      toPhoneNum = Just toPhone,
      attachments = Attachments $ CallAttachments {callStatusId = callStatusId, entityId = entityId},
      appletId = Nothing
    }

buildDriverCallStatus :: MonadTime m => Id SCS.CallStatus -> Text -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> CallTypes.InitiateCallResp -> m SCS.CallStatus
buildDriverCallStatus callStatusId entityId merchantId merchantOpCityId exotelResponse = do
  now <- getCurrentTime
  return $
    SCS.CallStatus
      { id = callStatusId,
        callId = exotelResponse.callId,
        entityId = Just entityId,
        dtmfNumberUsed = Nothing,
        status = exotelResponse.callStatus,
        conversationDuration = 0,
        recordingUrl = Nothing,
        merchantId = Just merchantId.getId,
        merchantOperatingCityId = Just merchantOpCityId,
        callService = Just Exotel,
        callAttempt = Just (handleCallStatus exotelResponse.callStatus),
        callError = Nothing,
        createdAt = now,
        aiCallAnalyzed = Nothing
      }

getDriverMobileNumber :: (EncFlow m r, CacheFlow m r, EsqDBFlow m r, HasField "esqDBReplicaEnv" r EsqDBEnv, HasField "loggerEnv" r LoggerEnv, CallBAPConstraints m r c) => (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Text -> m CallRes
getDriverMobileNumber (driverId, merchantId, merchantOpCityId) rcNo = do
  vehicleRC <- RCQuery.findLastVehicleRCWrapper rcNo >>= fromMaybeM (RCNotFound rcNo)
  rcActiveAssociation <- DAQuery.findActiveAssociationByRC vehicleRC.id True >>= fromMaybeM ActiveRCNotFound
  callStatusId <- generateGUID
  linkedDriverNumber <- getDecryptedMobileNumberByDriverId rcActiveAssociation.driverId
  driverRequestedNumber <- getDecryptedMobileNumberByDriverId driverId
  let callReq =
        InitiateCallReq
          { fromPhoneNum = linkedDriverNumber,
            toPhoneNum = Just driverRequestedNumber,
            attachments = Attachments $ CallAttachments {callStatusId = callStatusId, entityId = vehicleRC.id.getId},
            appletId = Nothing
          }
  exotelResponse <- initiateCall merchantId merchantOpCityId callReq
  let dCallStatus = Just $ handleCallStatus exotelResponse.callStatus
  isSendFCMSuccess <- sendFCMToBAPOnFailedCallStatus exotelResponse.callStatus (Left rcActiveAssociation.driverId)
  let callAttemptStatus = if isSendFCMSuccess then Just DCallStatus.Resolved else dCallStatus
  callStatus <- buildCallStatus callStatusId exotelResponse callAttemptStatus (Just vehicleRC.id.getId) merchantOpCityId
  QCallStatus.create callStatus
  return $ CallRes callStatusId
  where
    buildCallStatus callStatusId exotelResponse callAttemptStatus rcId' merchantOpCityId' = do
      now <- getCurrentTime
      return $
        SCS.CallStatus
          { id = callStatusId,
            callId = exotelResponse.callId,
            entityId = rcId',
            dtmfNumberUsed = Nothing,
            status = exotelResponse.callStatus,
            conversationDuration = 0,
            recordingUrl = Nothing,
            merchantId = Just merchantId.getId,
            merchantOperatingCityId = Just merchantOpCityId',
            callError = Nothing,
            callService = Just Exotel,
            callAttempt = callAttemptStatus,
            createdAt = now,
            aiCallAnalyzed = Nothing
          }

getDecryptedMobileNumberByDriverId :: (EncFlow m r, CacheFlow m r, EsqDBFlow m r) => Id Person.Person -> m Text
getDecryptedMobileNumberByDriverId driverId = do
  driver <- PSQuery.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let encMobNum = driver.mobileNumber
  case encMobNum of
    Just mobNum -> decrypt mobNum
    Nothing -> throwError $ InvalidRequest "Mobile Number not found."

callStatusCallback :: (CacheFlow m r, EsqDBFlow m r, CallBAPConstraints m r c, HasFlowEnv m r '["vocalyticsCnfg" ::: TLiveEKD.VocalyticsCnfg], EventStreamFlow m r) => CallCallbackReq -> m CallCallbackRes
callStatusCallback req = do
  let callStatusId = req.customField.callStatusId
  callStatus <- QCallStatus.findById callStatusId >>= fromMaybeM CallStatusDoesNotExist
  let interfaceStatus = exotelStatusToInterfaceStatus req.status
  let dCallStatus = Just $ handleCallStatus interfaceStatus
  isSendFCMSuccess <- sendFCMToBAPOnFailedCallStatus interfaceStatus (Right callStatus.entityId)
  let callAttemptStatus = if isSendFCMSuccess then Just DCallStatus.Resolved else dCallStatus
  QCallStatus.updateCallStatus req.conversationDuration (Just req.recordingUrl) interfaceStatus callAttemptStatus callStatusId
  handleCallFeedback interfaceStatus callStatus (Just req.recordingUrl) req.callSid
  return Ack

directCallStatusCallback :: (EsqDBFlow m r, EncFlow m r, CacheFlow m r, EsqDBReplicaFlow m r, HasFlowEnv m r '["vocalyticsCnfg" ::: TLiveEKD.VocalyticsCnfg], EventStreamFlow m r, CallBAPConstraints m r c, HasFlowEnv m r '["maxNotificationShards" ::: Int]) => Text -> ExotelCallStatus -> Maybe Text -> Maybe Int -> Maybe Int -> m CallCallbackRes
directCallStatusCallback callSid dialCallStatus recordingUrl_ callDuratioExotel callDurationFallback = do
  let callDuration = callDuratioExotel EulerHS.Prelude.<|> callDurationFallback
  callStatus <- QCallStatus.findByCallSid callSid >>= fromMaybeM CallStatusDoesNotExist
  let newCallStatus = exotelStatusToInterfaceStatus dialCallStatus
  let dCallStatus = Just $ handleCallStatus newCallStatus
  isSendFCMSuccess <- sendFCMToBAPOnFailedCallStatus newCallStatus (Right callStatus.entityId)
  _ <- sendFCMToBPPOnFailedCallStatus newCallStatus (Right callStatus.entityId)
  let callAttemptStatus = if isSendFCMSuccess then Just DCallStatus.Resolved else dCallStatus
  _ <- case recordingUrl_ of
    Just recordUrl -> do
      if recordUrl == ""
        then do
          updateCallStatus callStatus.id newCallStatus Nothing callDuration callAttemptStatus
          throwError CallStatusDoesNotExist
        else do
          updateCallStatus callStatus.id newCallStatus (Just recordUrl) callDuration callAttemptStatus
    Nothing -> do
      if newCallStatus == CallTypes.COMPLETED
        then do
          updateCallStatus callStatus.id newCallStatus Nothing callDuration callAttemptStatus
          throwError CallStatusDoesNotExist
        else updateCallStatus callStatus.id newCallStatus Nothing callDuration callAttemptStatus
  DCE.sendCallDataToKafka (Just "EXOTEL") (Id <$> callStatus.entityId) (Just "ANONYMOUS_CALLER") (Just callSid) (Just (show dialCallStatus)) System Nothing
  handleCallFeedback newCallStatus callStatus recordingUrl_ callSid
  return Ack
  where
    updateCallStatus id callStatus url callDuration callAttemptStatus = QCallStatus.updateCallStatus (fromMaybe 0 callDuration) url callStatus callAttemptStatus id

getCustomerMobileNumber :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, EncFlow m r, EventStreamFlow m r) => Text -> Text -> Text -> Maybe Text -> ExotelCallStatus -> Text -> m GetCustomerMobileNumberResp
getCustomerMobileNumber callSid callFrom_ callTo_ dtmfNumber_ callStatus to_ = do
  id' <- generateGUID
  let callFrom = dropFirstZero callFrom_
      callTo = dropFirstZero callTo_
      to = dropFirstZero to_

  mobileNumberHash <- getDbHash callFrom
  byTo <- CQExophone.findAllByPhone to
  allCandidates <- case byTo of
    [] -> CQExophone.findAllByPhone callTo
    _ -> pure byTo
  let callCandidates = [e | e <- allCandidates, e.exophoneType `elem` [DExophone.CALL_RIDE, DExophone.CALL_DELIVERY_RECEIVER, DExophone.CALL_DELIVERY_SENDER]]
  tentativeExophone <- case callCandidates of
    (x : _) -> pure x
    [] -> throwError (ExophoneDoesNotExist callTo)

  (driver, dtmfNumberUsed) <-
    runInReplica (QPerson.findByMobileNumberAndMerchantAndRole "+91" mobileNumberHash tentativeExophone.merchantId Person.DRIVER) >>= \case
      Just entity -> return (entity, Nothing)
      Nothing -> do
        number <- maybe (throwError (PersonWithPhoneNotFound $ show dtmfNumber_)) pure dtmfNumber_
        let dtmfNumber = dropFirstZero $ removeQuotes number
        dtmfMobileHash <- getDbHash dtmfNumber
        person <-
          runInReplica (QPerson.findByMobileNumberAndMerchantAndRole "+91" dtmfMobileHash tentativeExophone.merchantId Person.DRIVER)
            >>= maybe (throwError (PersonWithPhoneNotFound dtmfNumber)) pure
        return (person, Just dtmfNumber)

  activeRide <- runInReplica (QRide.getLatestActiveByDriverId driver.id) >>= fromMaybeM (RideForDriverNotFound $ getId driver.id)
  let exophone = fromMaybe tentativeExophone (find (\e -> e.merchantOperatingCityId == activeRide.merchantOperatingCityId) callCandidates)
  ensureCallStatusExists id' callSid activeRide.id callStatus dtmfNumberUsed activeRide.merchantOperatingCityId

  activeBooking <-
    runInReplica (QRB.findById activeRide.bookingId)
      >>= maybe (throwCallError id' (BookingNotFound $ getId activeRide.bookingId) (Just exophone.merchantId.getId) (Just exophone.callService)) pure

  riderId <- case exophone.exophoneType of
    DExophone.CALL_DELIVERY_SENDER -> (activeBooking.senderDetails <&> (.id)) & fromMaybeM (BookingFieldNotPresent "senderDetails")
    DExophone.CALL_DELIVERY_RECEIVER -> (activeBooking.receiverDetails <&> (.id)) & fromMaybeM (BookingFieldNotPresent "receiverDetails")
    _ -> activeBooking.riderId & fromMaybeM (BookingFieldNotPresent "riderId")
  riderDetails <-
    runInReplica (QRD.findById riderId)
      >>= maybe (throwCallError id' (RiderDetailsNotFound riderId.getId) (Just exophone.merchantId.getId) (Just exophone.callService)) pure

  requestorPhone <- decrypt riderDetails.mobileNumber
  QCallStatus.updateCallStatusInformation dtmfNumberUsed (Just exophone.merchantId.getId) (Just exophone.callService) id'
  DCE.sendCallDataToKafka (Just "EXOTEL") (Just activeRide.id) (Just "ANONYMOUS_CALLER") (Just callSid) Nothing System (Just to)

  return requestorPhone
  where
    ensureCallStatusExists id' callId rideId callStatus' dtmfNumberUsed merchantOperatingCityId' =
      QCallStatus.findOneByEntityId (Just $ getId rideId) >>= \case
        Just cs ->
          QCallStatus.findByCallSid callId >>= \case
            Just _ -> pure ()
            Nothing -> QCallStatus.updateCallStatusCallId callId cs.id
        Nothing -> do
          now <- getCurrentTime
          let callStatusObj =
                SCS.CallStatus
                  { id = id',
                    callId = callId,
                    entityId = Just $ getId rideId,
                    dtmfNumberUsed = dtmfNumberUsed,
                    status = exotelStatusToInterfaceStatus callStatus',
                    conversationDuration = 0,
                    recordingUrl = Nothing,
                    merchantId = Nothing,
                    merchantOperatingCityId = Just merchantOperatingCityId',
                    callService = Nothing,
                    callError = Nothing,
                    callAttempt = Just DCallStatus.Pending,
                    createdAt = now,
                    aiCallAnalyzed = Nothing
                  }
          void $ QCallStatus.create callStatusObj

    dropFirstZero = T.dropWhile (== '0')
    removeQuotes = T.replace "\"" ""

throwCallError ::
  ( HasCallStack,
    MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    IsBaseException e
  ) =>
  Id DCallStatus.CallStatus ->
  e ->
  Maybe Text ->
  Maybe CallService ->
  m a
throwCallError callStatusId err merchantId callService = do
  QCallStatus.updateCallError (Just (show err)) callService merchantId callStatusId
  throwError err

getCallStatus :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id SCS.CallStatus -> m GetCallStatusRes
getCallStatus callStatusId = do
  runInReplica $ QCallStatus.findById callStatusId >>= fromMaybeM CallStatusDoesNotExist <&> makeCallStatusAPIEntity

-- | Get customer's mobile phone
getCustomerPhone :: (EncFlow m r, MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DB.Booking -> m Text
getCustomerPhone booking = do
  riderId <-
    booking.riderId
      & fromMaybeM (BookingFieldNotPresent "riderId")
  riderDetails <- runInReplica $ QRD.findById riderId >>= fromMaybeM (RiderDetailsNotFound riderId.getId)
  decMobNum <- decrypt riderDetails.mobileNumber
  return $ riderDetails.mobileCountryCode <> decMobNum

-- | Get driver's mobile phone
getDriverPhone :: (EncFlow m r, MonadFlow m, CacheFlow m r, EsqDBFlow m r) => SRide.Ride -> m Text
getDriverPhone ride = do
  driver <- runInReplica $ QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  decMobNum <- mapM decrypt driver.mobileNumber
  let phonenum = (<>) <$> driver.mobileCountryCode <*> decMobNum
  phonenum & fromMaybeM (InternalError "Driver has no phone number.")

-- | Returns phones pair or throws an error
getCustomerAndDriverPhones :: (EncFlow m r, MonadFlow m, CacheFlow m r, EsqDBFlow m r) => SRide.Ride -> DB.Booking -> m (Text, Text)
getCustomerAndDriverPhones ride booking = do
  customerPhone <- getCustomerPhone booking
  driverPhone <- getDriverPhone ride
  return (customerPhone, driverPhone)

handleCallStatus :: CallTypes.CallStatus -> DCallStatus.CallAttemptStatus
handleCallStatus status
  | status `elem` failedCallStatuses = DCallStatus.Failed
  | status `elem` ignoredCallStatuses = DCallStatus.Resolved
  | status `elem` successCallStatuses = DCallStatus.Resolved
  | otherwise = DCallStatus.Pending
  where
    failedCallStatuses = [CallTypes.INVALID_STATUS, CallTypes.NOT_CONNECTED, CallTypes.FAILED]
    ignoredCallStatuses = [CallTypes.BUSY, CallTypes.NO_ANSWER, CallTypes.MISSED, CallTypes.CANCELED, CallTypes.QUEUED]
    successCallStatuses = [CallTypes.COMPLETED, CallTypes.RINGING, CallTypes.IN_PROGRESS, CallTypes.CONNECTED]

sendFCMToBAPOnFailedCallStatus ::
  CallBAPConstraints m r c =>
  CallTypes.CallStatus ->
  Either (Id Person.Person) (Maybe Text) ->
  m Bool
sendFCMToBAPOnFailedCallStatus callStatus idInfo = do
  if isFailureStatus callStatus
    then do
      deploymentVersion <- asks (.version)
      (ride, booking) <- case idInfo of
        Left driverId -> do
          ride <- runInReplica $ QRide.getLatestActiveByDriverId driverId >>= fromMaybeM (RideForDriverNotFound $ getId driverId)
          booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
          return (ride, booking)
        Right maybeEntityId -> do
          rideId <- fromMaybeM (CallStatusFieldNotPresent "rideId") maybeEntityId
          ride <- runInReplica $ QRide.findById (Id rideId) >>= fromMaybeM (RideNotFound rideId)
          booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
          return (ride, booking)
      fork "updating in prometheus" $ incrementCounter (getId booking.merchantOperatingCityId) "call_attempt" deploymentVersion.getDeploymentVersion
      void $ CallBAP.sendPhoneCallRequestUpdateToBAP booking ride
      return True
    else return False
  where
    isFailureStatus :: CallTypes.CallStatus -> Bool
    isFailureStatus status = status `elem` [CallTypes.INVALID_STATUS, CallTypes.NOT_CONNECTED, CallTypes.FAILED]

type CallBAPConstraints m r c =
  ( EncFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    SchedulerFlow r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    EsqDBReplicaFlow m r,
    HasField "esqDBReplicaEnv" r EsqDBEnv,
    EventStreamFlow m r,
    Hedis.HedisLTSFlowEnv r
  )

data CallTwillioAccessTokenRes = CallTwillioAccessTokenRes
  { token :: Text,
    previousCallPushToken :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | What the access-token API sends: the bare token string, as before, when the app sends no
-- callPushToken (so older apps keep working); the object when it does.
data CallTwillioAccessTokenResp
  = TokenOnly Text
  | TokenWithPushToken CallTwillioAccessTokenRes

instance ToJSON CallTwillioAccessTokenResp where
  toJSON (TokenOnly accessToken) = toJSON accessToken
  toJSON (TokenWithPushToken res) = toJSON res

instance ToSchema CallTwillioAccessTokenResp where
  declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy CallTwillioAccessTokenRes)

toAccessTokenResp :: Maybe Text -> CallTwillioAccessTokenRes -> CallTwillioAccessTokenResp
toAccessTokenResp mbCallPushToken res =
  if isJust mbCallPushToken then TokenWithPushToken res else TokenOnly res.token

-- | Twilio access token. With a ride id: that ride's party, as before. Without one: the verified
-- caller's own per-person identity, for registering outside a ride (app open, logout). Without a
-- ride id it also saves the push token of the phone asking and returns the one saved before it, if
-- that was another phone, so the app removes that phone from Twilio before registering.
getCallTwillioAccessToken ::
  ( Maybe (Id SRide.Ride) ->
    Maybe (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
    Maybe Text ->
    EntityType ->
    DeviceType ->
    Flow CallTwillioAccessTokenRes
  )
getCallTwillioAccessToken mbRideId mbCaller mbCallPushToken entity deviceType = case mbRideId of
  Just rideId -> do
    ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
    booking <- QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
    entityId <- case entity of
      Domain.Action.UI.Call.CUSTOMER ->
        return booking.transactionId
      Domain.Action.UI.Call.DRIVER ->
        return $ if isJust booking.riderCallIdentity then generateTwillioCallerIdentity ride.driverId else ride.id.getId
    accessToken <- getAccessToken entityId ride.merchantOperatingCityId
    pure CallTwillioAccessTokenRes {token = accessToken, previousCallPushToken = Nothing}
  Nothing -> do
    (personId, _, cityId) <- mbCaller & fromMaybeM (InvalidRequest "token is required when bppRideId is not given")
    unless (entity == Domain.Action.UI.Call.DRIVER) $ throwError (InvalidRequest "Only the DRIVER token can be issued without bppRideId")
    person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
    accessToken <- getAccessToken (generateTwillioCallerIdentity personId) cityId
    previousPushToken <- syncCallPushToken person mbCallPushToken
    pure CallTwillioAccessTokenRes {token = accessToken, previousCallPushToken = previousPushToken}
  where
    getAccessToken id cityId = do
      twillioCallConfig :: TwillioCallCfg <- getCfg cityId
      createJWT id twillioCallConfig deviceType
    getCfg cityId = do
      merchantServConfig <- getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = cityId.getId, merchantId = Nothing, serviceName = Just (DMSC.CallService Call.TwillioCall)}) Nothing >>= fromMaybeM (MerchantServiceConfigNotFound cityId.getId "Call" "TwillioCall")
      case merchantServConfig.serviceConfig of
        DMSC.CallServiceConfig config ->
          case config of
            TwillioCallConfig cfg -> return cfg
            _ -> throwError $ InternalError "Twillio configs not foung"
        _ -> throwError $ InternalError "Twillio configs not foung"

-- | Saves the Twilio push token of the driver's phone and returns the one saved before it when it
-- differs. Nothing is saved or returned when the app sends no token (older apps, or an iOS VoIP
-- token that is not ready yet). If saving fails it logs and returns Nothing, so the phone still gets
-- its access token and registers; only the removal of the previous phone is skipped this time.
syncCallPushToken :: Person.Person -> Maybe Text -> Flow (Maybe Text)
syncCallPushToken person mbPushToken = case mbPushToken of
  Just pushToken
    | not (T.null pushToken) && person.callPushToken /= Just pushToken -> do
      result <- withTryCatch "syncCallPushToken" $ QPerson.updateCallPushToken (Just pushToken) person.id
      case result of
        Right () -> pure person.callPushToken
        Left err -> do
          logError $ "Could not save the call push token, registering without removing the previous phone: " <> show err
          pure Nothing
  _ -> pure Nothing

getCallTwillioConnectedEntityTwiml ::
  ( Id SRide.Ride ->
    EntityType ->
    Flow Text
  )
getCallTwillioConnectedEntityTwiml rideId entity = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  let say = Just "Please wait while we are making the call"
  dial <- case entity of
    Domain.Action.UI.Call.CUSTOMER -> do
      let dial = Dial (Just (T.unpack ride.id.getId))
      return $ Just dial
    Domain.Action.UI.Call.DRIVER -> do
      booking <- QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
      let dial = Dial (Just (T.unpack (fromMaybe booking.transactionId booking.riderCallIdentity)))
      return $ Just dial
  let twimlResp = responseToXML (Response say dial)
  logDebug $ DTL.toStrict $ renderText def twimlResp
  return $ DTL.toStrict $ renderText def twimlResp

createJWT :: Text -> TwillioCallCfg -> DeviceType -> Flow Text
createJWT id cfg deviceType = do
  decApiKey <- decrypt cfg.apiKey
  decApiKeySecret <- decrypt cfg.apiKeySecret
  let applicationSid = cfg.applicationSid
      accountSid = cfg.accountSid
      pushCredentialSid = if deviceType == IOS then cfg.pushCredentialSidIos else cfg.pushCredentialSidAndroid
  now <- getCurrentTime
  let grants =
        object
          [ "identity" .= id,
            "voice"
              .= object
                [ "incoming" .= object ["allow" .= True],
                  "outgoing" .= object ["application_sid" .= (applicationSid :: Text)],
                  "push_credential_sid" .= (pushCredentialSid :: Text)
                ]
          ]
  let jtiText = decApiKey <> "-" <> posixTimeToText (utcTimeToPOSIXSeconds now)
  let claims =
        JWTClaimsSet
          { iss = stringOrURI decApiKey,
            sub = stringOrURI accountSid,
            iat = numericDate $ utcTimeToPOSIXSeconds now,
            exp = numericDate $ utcTimeToPOSIXSeconds $ addUTCTime (secondsToNominalDiffTime 1800) now,
            jti = stringOrURI jtiText,
            unregisteredClaims = ClaimsMap (DM.fromList [("grants", grants)]),
            aud = Nothing,
            nbf = Nothing
          }
  let header =
        JOSEHeader
          { typ = Just "JWT",
            alg = Just HS256,
            cty = Just "twilio-fpa;v=1",
            kid = Nothing
          }
  let key = hmacSecret decApiKeySecret
  let jwt = encodeSigned key header claims
  return jwt
  where
    posixTimeToText = DTL.toStrict . toLazyText . Data.Text.Lazy.Builder.fromString . show . (round :: POSIXTime -> Int)

capitalizeText :: T.Text -> T.Text
capitalizeText txt =
  case T.uncons txt of
    Nothing -> txt
    Just (x, xs) -> T.cons (toUpper x) xs

mkElement :: T.Text -> Maybe String -> Maybe XML.Node
mkElement tagName = fmap (\tval -> NodeElement $ XML.Element (Name (capitalizeText tagName) Nothing Nothing) mempty [NodeContent (T.pack tval)])

-- Function to convert a Dial data type to XML elements
dialToXML :: Dial -> XML.Element
dialToXML Dial {..} = XML.Element (Name "Dial" Nothing Nothing) mempty elements
  where
    elements =
      catMaybes
        [ mkElement "client" client
        ]

-- Function to convert a Response data type to an XML Document
responseToXML :: Response -> Document
responseToXML Response {..} =
  Document (Prologue [] Nothing []) root []
  where
    elements =
      catMaybes
        [ mkElement "say" say,
          NodeElement <$> fmap dialToXML dial
        ]
    root = XML.Element (Name "Response" Nothing Nothing) mempty elements

handleCallFeedback :: (CacheFlow m r, EsqDBFlow m r, CallBAPConstraints m r c, HasFlowEnv m r '["vocalyticsCnfg" ::: TLiveEKD.VocalyticsCnfg], EventStreamFlow m r) => CallTypes.CallStatus -> CallStatus.CallStatus -> Maybe Text -> Text -> m ()
handleCallFeedback callStatus callStatusObj mbRecordingUrl callSid = do
  case (callStatusObj.merchantOperatingCityId, mbRecordingUrl, callStatus) of
    (Just merchantOpCityId, Just recordingUrl, CallTypes.COMPLETED) -> do
      when (callStatusObj.aiCallAnalyzed /= Just True && recordingUrl /= "") $ do
        transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
        when (transporterConfig.liveEKD == Just True) $ do
          void $ LiveEKD.liveEKDProdLoop recordingUrl callSid "driver"
          QCallStatus.updateAiCallAnalyzed (Just True) callStatusObj.callId
    (_, _, _) -> return ()

sendFCMToBPPOnFailedCallStatus ::
  ( CallBAPConstraints m r c,
    HasFlowEnv m r '["maxNotificationShards" ::: Int]
  ) =>
  CallTypes.CallStatus ->
  Either (Id Person.Person) (Maybe Text) ->
  m ()
sendFCMToBPPOnFailedCallStatus callStatus idInfo = do
  if isOneOfFailingStatus callStatus || isOneOfIgnoredCallStatus callStatus
    then do
      (ride, booking) <- case idInfo of
        Left driverId -> do
          ride <- runInReplica $ QRide.getLatestActiveByDriverId driverId >>= fromMaybeM (RideForDriverNotFound $ getId driverId)
          booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
          return (ride, booking)
        Right maybeEntityId -> do
          rideId <- fromMaybeM (CallStatusFieldNotPresent "rideId") maybeEntityId
          ride <- runInReplica $ QRide.findById (Id rideId) >>= fromMaybeM (RideNotFound rideId)
          booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
          return (ride, booking)
      when (DM.isNothing booking.exotelDeclinedCallStatusReceivingTime) $ do
        driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
        notification <- setNotificationData booking.merchantOperatingCityId ride.driverId driver.deviceToken
        runWithServiceConfigForProviders booking.merchantOperatingCityId driver.clientId driver.clientDevice notification EulerHS.Prelude.id (clearDeviceToken ride.driverId)
        QRB.updateExotelCallDeclinedTime booking.id
    else return ()
  where
    isOneOfFailingStatus :: CallTypes.CallStatus -> Bool
    isOneOfFailingStatus status = status `elem` [CallTypes.NOT_CONNECTED, CallTypes.FAILED]

    isOneOfIgnoredCallStatus :: CallTypes.CallStatus -> Bool
    isOneOfIgnoredCallStatus status = status `elem` [CallTypes.BUSY, CallTypes.NO_ANSWER, CallTypes.MISSED, CallTypes.CANCELED, CallTypes.QUEUED]

    setNotificationData merchantOpCityId driverId deviceToken = do
      let notificationData =
            Notification.NotificationReq
              { category = Notification.EXOTEL_CALL_UNREACHABLE,
                subCategory = Nothing,
                showNotification = Notification.DO_NOT_SHOW,
                messagePriority = Just Notification.HIGH,
                entity = Notification.Entity Notification.Product merchantOpCityId.getId (),
                dynamicParams = EmptyDynamicParam,
                body = "",
                title = "",
                auth = Notification.Auth driverId.getId ((.getFCMRecipientToken) <$> deviceToken) Nothing,
                ttl = Nothing,
                sound = Nothing,
                overlayNotificationData = Nothing
              }
      return notificationData

-- | Add campaign data to Ozonetel
addCampaignData ::
  ( EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    CoreMetrics m,
    MonadFlow m,
    MonadReader r m
  ) =>
  AddOzonetelCampaignDataReq ->
  Id DMOC.MerchantOperatingCity ->
  m Ozonetel.OzonetelAddCampaignDataResp
addCampaignData req merchantOpCityId = do
  -- Get Ozonetel config from merchant service config
  merchantServConfig <- getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DMSC.CallService Call.Ozonetel)}) Nothing >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "Call" "Ozonetel")
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  localNow <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  let currentLocalTimeOfDay = timeToTimeOfDay $ utctDayTime localNow
  case merchantServConfig.serviceConfig of
    DMSC.CallServiceConfig config ->
      case config of
        Call.OzonetelConfig ozonetelCfg -> do
          let selectedCampaignName = chooseCampaignName ozonetelCfg currentLocalTimeOfDay
              buildingRequest = buildRequest req ozonetelCfg selectedCampaignName
          logInfo $ "Adding campaign data to Ozonetel: " <> show buildingRequest
          Call.addCampaignData (Call.OzonetelConfig ozonetelCfg) buildingRequest
        _ -> throwError $ InternalError "Ozonetel config not found"
    _ -> throwError $ InternalError "Call service config not found"
  where
    chooseCampaignName ozonetelCfg currentLocalTimeOfDay =
      case (ozonetelCfg.sosCampaignName, ozonetelCfg.fromTime >>= parseCampaignTime, ozonetelCfg.toTime >>= parseCampaignTime) of
        (Just sosCampaignName, Just fromCampaignTime, Just toCampaignTime)
          | isWithinCampaignWindow currentLocalTimeOfDay fromCampaignTime toCampaignTime ->
            sosCampaignName
        _ -> ozonetelCfg.campaignName

    isWithinCampaignWindow :: TimeOfDay -> TimeOfDay -> TimeOfDay -> Bool
    isWithinCampaignWindow currentTime fromCampaignTime toCampaignTime
      -- Window wraps to next day (e.g. 12:00 to 11:59:59)
      | fromCampaignTime > toCampaignTime = currentTime >= fromCampaignTime || currentTime <= toCampaignTime
      | otherwise = currentTime >= fromCampaignTime && currentTime <= toCampaignTime

    parseCampaignTime :: Text -> Maybe TimeOfDay
    parseCampaignTime valueText =
      let parseWith format = parseTimeM True defaultTimeLocale format (T.unpack valueText)
       in case parseWith "%H:%M:%S" of
            Just t -> Just t
            Nothing -> parseWith "%H:%M"

    buildRequest campaignReq ozonetelCfg selectedCampaignName =
      Ozonetel.OzonetelAddCampaignDataReq
        { campaignName = selectedCampaignName,
          userName = ozonetelCfg.userName,
          checkDuplicate = ozonetelCfg.checkDuplicate,
          action = ozonetelCfg.action,
          phoneNumber = campaignReq.phoneNumber,
          name = campaignReq.name,
          expiryDate = campaignReq.expiryDate,
          priority = campaignReq.priority,
          skill = campaignReq.skill,
          agentId = campaignReq.agentId,
          skipNameFieldValidation = campaignReq.skipNameFieldValidation
        }
