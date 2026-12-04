module Domain.Action.UI.Sos where

-- Domain.Types.Sos removed - using Safety.Domain.Types.Sos everywhere

-- Keep for mockSosKey only

import API.Types.UI.Sos
import AWS.S3 as S3
import Control.Applicative
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Foldable as Foldable
import qualified Data.HashMap.Strict as HM
import qualified Data.List as List
import Data.Text as T hiding (map)
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format
import qualified Domain.Action.UI.Call as DUCall
import qualified Domain.Action.UI.FollowRide as DFR
import qualified Domain.Action.UI.PersonDefaultEmergencyNumber as DPDEN
import qualified Domain.Action.UI.Profile as DP
import qualified Domain.Types.CallStatus as DCall
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified Domain.Types.Person as Person
import qualified Domain.Types.PersonDisability as Fields
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RiderConfig as DRC
import Domain.Types.TranslationKeys (RiderPushKey (..))
import Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude (withFile)
import EulerHS.Types (base64Encode)
import GHC.IO.Handle (hFileSize)
import GHC.IO.IOMode (IOMode (..))
import qualified IssueManagement.Common as IC
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.Queries.MediaFile as MFQuery
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.IncidentReport as IncidentReport
import Kernel.External.IncidentReport.Interface.Types as IncidentReportTypes
import qualified Kernel.External.Maps.Types as Maps
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.SOS as PoliceSOS
import qualified Kernel.External.SOS.ERSS.Auth as ERSSAuth
import qualified Kernel.External.SOS.ERSS.Config as Fields
import qualified Kernel.External.SOS.Interface.Types as SOSInterface
import qualified Kernel.External.SOS.Types as SOS
import Kernel.External.Ticket.Interface.Types as Ticket
import Kernel.Prelude
import Kernel.ServantMultipart
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Safety.Domain.Action.UI.Sos as SafetySos
import qualified Safety.Domain.Types.Common as SafetyCommon
import qualified Safety.Domain.Types.PersonDefaultEmergencyNumber as Fields
import qualified Safety.Domain.Types.SafetySettings as Fields
import qualified Safety.Domain.Types.Sos as SafetyDSos
import qualified Safety.Storage.CachedQueries.Sos as SafetyCQSos
import qualified Safety.Storage.Queries.PersonDefaultEmergencyNumber as QPDEN
import qualified Safety.Storage.Queries.SafetySettingsExtra as QSafetyExtra
import qualified Safety.Storage.Queries.Sos as SafetyQSos
import SharedLogic.DriverNumber (getDriverMobileNumber)
import qualified SharedLogic.External.LocationTrackingService.Flow as LTS
import qualified SharedLogic.External.LocationTrackingService.Types as LTSTypes
import SharedLogic.JobScheduler
import qualified SharedLogic.MessageBuilder as MessageBuilder
import SharedLogic.Person as SLP
import SharedLogic.PersonDefaultEmergencyNumber as SPDEN
import qualified SharedLogic.Ride as SRide
import SharedLogic.Scheduler.Jobs.CallPoliceApi
import SharedLogic.Scheduler.Jobs.SafetyCSAlert as SIVR
import SharedLogic.SosLocationTracking as SOSLocation
import Storage.Beam.IssueManagement ()
import Storage.Beam.SchedulerJob ()
import Storage.Beam.Sos ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Sos as CQSos
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.CallStatus as QCallStatus
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonDisability as PDisability
import qualified Storage.Queries.Ride as QRide
import qualified Tools.Call as Call
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Ticket as Ticket

data SOSVideoUploadReq = SOSVideoUploadReq
  { payload :: FilePath,
    fileType :: S3.FileType,
    fileExtension :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance FromMultipart Tmp SOSVideoUploadReq where
  fromMultipart form = do
    fileData <- lookupFile "payload" form
    let mimeType = fdFileCType fileData
    let file = fdPayload fileData
    let fileExtension = getFileExtension mimeType
    fileType <- validateContentType mimeType
    return $ SOSVideoUploadReq file fileType fileExtension
    where
      validateContentType = \case
        "video/mp4" -> Right S3.Video
        "audio/wave" -> Right S3.Audio
        "audio/mpeg" -> Right S3.Audio
        "audio/mp4" -> Right S3.Audio
        _ -> Left "Unsupported file format"

      getFileExtension :: Text -> Text
      getFileExtension = T.takeWhileEnd (/= '/')

instance ToMultipart Tmp SOSVideoUploadReq where
  toMultipart sosVideoUploadReq =
    MultipartData
      []
      [FileData (show sosVideoUploadReq.fileType) "" (show sosVideoUploadReq.fileType) (sosVideoUploadReq.payload)]

newtype AddSosVideoRes = AddSosVideoRes
  { fileUrl :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ExternalStatusEntry = ExternalStatusEntry
  { status :: Text,
    idErss :: Text,
    lastUpdatedTime :: Maybe Integer
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

getSosGetDetails :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Id DRide.Ride -> Flow SosDetailsRes
getSosGetDetails (mbPersonId, _) rideId_ = do
  personId_ <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId_ >>= fromMaybeM (PersonDoesNotExist personId_.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  mbSosDetails <- SafetyCQSos.findByRideId (cast rideId_) |<|>| SafetySos.findSosByRideId (cast rideId_)
  case mbSosDetails of
    Nothing -> do
      mockSos :: Maybe SafetyDSos.SosMockDrill <- Redis.safeGet $ CQSos.mockSosKey personId_
      case mockSos of
        Nothing -> return SosDetailsRes {sos = Nothing, externalSOSConfig = riderConfig.externalSOSConfig}
        Just mSos -> do
          now <- getCurrentTime
          return SosDetailsRes {sos = Just $ buildMockSos mSos now, externalSOSConfig = riderConfig.externalSOSConfig}
    Just sosDetails -> do
      unless (personId_ == cast sosDetails.personId) $ throwError $ InvalidRequest "PersonId not same"
      return SosDetailsRes {sos = Just sosDetails, externalSOSConfig = riderConfig.externalSOSConfig}
  where
    buildMockSos :: SafetyDSos.SosMockDrill -> UTCTime -> SafetyDSos.Sos
    buildMockSos mockSos now =
      SafetyDSos.Sos
        { flow = SafetyDSos.SafetyFlow,
          id = Id "mock-sos",
          personId = cast mockSos.personId,
          rideId = Just (cast rideId_),
          status = mockSos.status,
          ticketId = Nothing,
          requesterId = Nothing,
          mediaFiles = [],
          merchantId = Nothing,
          merchantOperatingCityId = Nothing,
          trackingExpiresAt = Nothing,
          sosState = Nothing,
          entityType = Nothing,
          externalReferenceId = Nothing,
          externalReferenceStatus = Nothing,
          externalStatusHistory = Nothing,
          createdAt = now,
          updatedAt = now
        }

postSosCreate :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> SosReq -> Flow SosRes
postSosCreate (mbPersonId, _merchantId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  Redis.del $ CQSos.mockSosKey personId
  safetySettings <- QSafetyExtra.findSafetySettingsWithFallback (cast personId) (QSafetyExtra.getDefaultSafetySettings (cast personId) (Just $ SLP.riderPersonToSafetySettingsPersonDefaults person))
  riderConfig <- getConfig (RiderConfigDimensions person.merchantOperatingCityId.getId) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  -- Check if we already have an external reference ID in the DB for this Ride
  mbExistingSos <- case req.rideId of
    Just rId -> do
      mbCached <- SafetyCQSos.findByRideId (cast rId)
      case mbCached of
        Just s -> pure (Just s)
        Nothing -> SafetySos.findSosByRideId (cast rId)
    Nothing -> pure Nothing
  let existingExternalRef = mbExistingSos >>= (.externalReferenceId)

  -- Prepare ride info for triggers
  mbRide <- case req.rideId of
    Just rId -> do
      ride <- QRide.findById rId >>= fromMaybeM (RideDoesNotExist rId.getId)
      -- Only the rider, or one of their emergency contacts (the follow-ride screen raises SOS
      -- for the followed ride), may raise SOS on a ride; anyone else sees it as missing.
      booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
      unless (booking.riderId == personId) $ do
        emergencyContacts <- runInReplica $ QPDEN.findAllByPersonId (cast booking.riderId)
        unless (Foldable.any (\ec -> ec.contactPersonId == Just (cast personId)) emergencyContacts) $
          throwError (RideDoesNotExist rId.getId)
      pure (Just ride)
    Nothing -> pure Nothing
  mbRideFlowConfig <- case mbRide of
    Just ride ->
      pure $ Just (ride, riderConfig)
    Nothing -> pure Nothing

  (mbExternalReferenceId, mbTrigTicketId, mbSosId, mbSosServiceConfig, externalApiCalledStatus) <- dispatchSosTriggers req.triggerApiList existingExternalRef person riderConfig req personId mbRideFlowConfig
  (sosId, mbFinalTicketId, trackLink, mbRideEndTime) <- case (mbRideFlowConfig, mbSosId) of
    (Just (ride, riderConfig'), Just sId) -> do
      let trackLink' = buildSosTrackUrl riderConfig (Just ride.id.getId) sId
      let localRideEndTime = addUTCTime (secondsToNominalDiffTime riderConfig'.timeDiffFromUtc) <$> ride.rideEndTime
      return (sId, mbTrigTicketId, trackLink', localRideEndTime)
    (Just (ride, riderConfig'), Nothing) -> do
      let localRideEndTime = addUTCTime (secondsToNominalDiffTime riderConfig'.timeDiffFromUtc) <$> ride.rideEndTime
      (sosId', ticketId') <- createTicketForNewSos person ride riderConfig' person.merchantId person.merchantOperatingCityId mbExternalReferenceId req False
      let trackLink' = buildSosTrackUrl riderConfig (Just ride.id.getId) sosId'
      return (sosId', ticketId', trackLink', localRideEndTime)
    (Nothing, _) -> do
      now <- getCurrentTime
      let eightHoursInSeconds :: Int = 8 * 60 * 60
      let trackingExpiresAt = addUTCTime (fromIntegral eightHoursInSeconds) now

      -- Create non-ride SOS using shared-services function
      sosDetails <- SafetySos.createNonRideSos (cast personId) (Just (cast person.merchantId)) (Just (cast person.merchantOperatingCityId)) (Just trackingExpiresAt) mbExternalReferenceId req.flow SafetyDSos.SosActive

      whenJust req.customerLocation $ \location -> do
        SOSLocation.updateSosRiderLocation sosDetails.id location Nothing (Just trackingExpiresAt)
        SOSLocation.recordSosTrailPoint sosDetails location Nothing (Just trackingExpiresAt)
      mbNonRideTicketId <-
        if riderConfig.enableSupportForSafety
          && ( case req.triggerApiList of
                 Nothing -> True
                 Just triggers -> List.null triggers || List.elem KAPTURE triggers || List.elem SUPPORT_TICKET triggers
             )
          && isNothing mbTrigTicketId
          && isNothing sosDetails.ticketId
          then createNonRideSupportTicket "createTicket:sosTrigger:nonRide" req.flow person (cast sosDetails.id) riderConfig
          else pure Nothing
      let finalTicketId = mbTrigTicketId <|> mbNonRideTicketId <|> sosDetails.ticketId
      whenJust finalTicketId $ \tId -> void $ SafetySos.updateSosTicketId sosDetails (Just tId)
      let finalTrackLink = buildSosTrackUrl riderConfig Nothing sosDetails.id
      return (sosDetails.id, finalTicketId, finalTrackLink, Nothing)
  -- Register SOS entity with LTS, optionally bundling ERSS broadcaster config.
  do
    mbBroadcasterConfig <- case (mbExternalReferenceId, mbSosServiceConfig) of
      (Just refId, Just (SOSInterface.ERSSConfig erssCfg)) -> do
        mbMobile <- getPersonMobileNo (cast personId)
        case mbMobile of
          Just mobileNo -> do
            erssToken <- ERSSAuth.getERSSToken erssCfg
            selfBaseUrl <- asks (.selfBaseUrl)
            locationTrackingServiceKey <- asks (.locationTrackingServiceKey)
            let nyReauthUrl = showBaseUrl selfBaseUrl <> "/internal/sos/erss-reauth"
                tokenExpiresAt = round (utcTimeToPOSIXSeconds erssToken.accessExpiresAt) :: Int
            pure . Just $
              LTSTypes.SosErssConfigReq
                { externalReferenceId = refId,
                  baseUrl = showBaseUrl erssCfg.baseUrl,
                  accessToken = erssToken.accessToken,
                  tokenExpiresAt = tokenExpiresAt,
                  nyReauthUrl = nyReauthUrl,
                  nyApiKey = locationTrackingServiceKey,
                  merchantOperatingCityId = person.merchantOperatingCityId.getId,
                  pollingIntervalSecs = maybe 60 (.getSeconds) (riderConfig.externalSOSConfig >>= (.tracePollingIntervalSeconds)),
                  timeDiffSecs = riderConfig.timeDiffFromUtc.getSeconds,
                  expiresAt = Nothing,
                  provider =
                    LTSTypes.SosTraceProvider
                      { providerKind = LTSTypes.ERSS,
                        authId = erssCfg.authId,
                        authCode = erssCfg.authCode,
                        mobileNo = mobileNo,
                        traceUrlSuffix = "/public/api/sos/trace" -- To be moved to merchant_service_config
                      }
                }
          Nothing -> pure Nothing
      _ -> pure Nothing
    fork "ltsSosEntityUpsert" $
      LTS.entityUpsertForSos sosId.getId personId.getId person.merchantId.getId mbBroadcasterConfig
  fork "postSosCreate:notifyEmergencyContacts" $ do
    buildSmsReq <-
      MessageBuilder.buildSOSAlertMessage person.merchantOperatingCityId $
        MessageBuilder.BuildSOSAlertMessageReq
          { userName = SLP.getName person,
            rideLink = trackLink,
            rideEndTime = T.pack . formatTime defaultTimeLocale "%e-%-m-%Y %-I:%M%P" <$> mbRideEndTime,
            isRideEnded = fromMaybe False req.isRideEnded
          }
    case req.rideId of
      Just _ -> do
        when (triggerShareRideAndNotifyContacts safetySettings) $ do
          emergencyContacts <- DP.getDefaultEmergencyNumbers (personId, person.merchantId)
          when (req.isRideEnded /= Just True) $ do
            void $ QPDEN.updateShareRideForAll (cast personId) True
            enableFollowRideInSos emergencyContacts.defaultEmergencyNumbers
          let sosType = if req.isRideEnded == Just True then Notification.POST_RIDE_SOS_ALERT else Notification.SOS_TRIGGERED
          when shouldNotifyContacts $ SPDEN.notifyEmergencyContactsWithKey person RiderPush_Safety_SosAlert sosType [("userName", SLP.getName person)] (Just buildSmsReq) True emergencyContacts.defaultEmergencyNumbers Nothing
      Nothing -> do
        emergencyContacts <- DP.getDefaultEmergencyNumbers (personId, person.merchantId)
        SPDEN.notifyEmergencyContactsWithKey person RiderPush_Safety_SosAlert Notification.SOS_TRIGGERED [("userName", SLP.getName person)] (Just buildSmsReq) True emergencyContacts.defaultEmergencyNumbers (Just sosId)
  return $
    SosRes
      { sosId = sosId,
        externalSOSSuccess = externalApiCalledStatus,
        ticketId = mbFinalTicketId,
        kaptureTicketId = mbFinalTicketId -- DEPRECATED: mirrors ticketId for backward compat; remove once frontend stable
      }
  where
    triggerShareRideAndNotifyContacts safetySettings = (fromMaybe safetySettings.notifySosWithEmergencyContacts req.notifyAllContacts) && req.flow == SafetyDSos.SafetyFlow

    dispatchSosTriggers :: Maybe [TriggerApi] -> Maybe Text -> Person.Person -> DRC.RiderConfig -> SosReq -> Id Person.Person -> Maybe (DRide.Ride, DRC.RiderConfig) -> Flow (Maybe Text, Maybe Text, Maybe (Id SafetyDSos.Sos), Maybe SOSInterface.SOSServiceConfig, Maybe Bool)
    dispatchSosTriggers triggerApiList existingExternalReferenceId riderPerson riderPlatformConfig sosRequest riderPersonId mbRideFlowConfig = do
      let triggerList = if List.null (fromMaybe [] triggerApiList) then [SUPPORT_TICKET] else fromMaybe [] triggerApiList
      Foldable.foldlM (processTrigger riderPlatformConfig) (existingExternalReferenceId, Nothing, Nothing, Nothing, Nothing) triggerList
      where
        processTrigger :: DRC.RiderConfig -> (Maybe Text, Maybe Text, Maybe (Id SafetyDSos.Sos), Maybe SOSInterface.SOSServiceConfig, Maybe Bool) -> TriggerApi -> Flow (Maybe Text, Maybe Text, Maybe (Id SafetyDSos.Sos), Maybe SOSInterface.SOSServiceConfig, Maybe Bool)
        processTrigger riderPlatformConfig' (externalReferenceId, mbTicketId, dbSosId, sosServiceConfig, externalApiStatus) trigger = do
          let createSupportTicket = do
                (finalDbSosId, finalTicketId) <- case mbRideFlowConfig of
                  Just (ride, riderConfig') -> do
                    (sId, tId) <- createTicketForNewSos riderPerson ride riderConfig' riderPerson.merchantId riderPerson.merchantOperatingCityId externalReferenceId sosRequest True
                    pure (Just sId, tId)
                  _ -> pure (dbSosId, mbTicketId)
                pure (externalReferenceId, finalTicketId <|> mbTicketId, finalDbSosId <|> dbSosId, sosServiceConfig, externalApiStatus)
          case trigger of
            POLICE -> do
              (finalExternalReferenceId, finalSosServiceConfig, finalExternalApiStatus) <- case (externalReferenceId, riderPlatformConfig'.externalSOSConfig) of
                (Just existing, _) -> pure (Just existing, Nothing, Just True)
                (Nothing, Just sosConfig)
                  | sosConfig.triggerSource == DRC.FRONTEND -> do
                    (trackingId, specificConfig) <- handleExternalSOS riderPerson sosConfig sosRequest riderPersonId riderPlatformConfig'
                    pure (trackingId, specificConfig, Just True)
                _ -> pure (externalReferenceId, sosServiceConfig, externalApiStatus)
              pure (finalExternalReferenceId, mbTicketId, dbSosId, finalSosServiceConfig <|> sosServiceConfig, finalExternalApiStatus)
            -- KAPTURE kept for backward compatibility; SUPPORT_TICKET is the canonical name.
            SUPPORT_TICKET -> createSupportTicket
            KAPTURE -> createSupportTicket
    shouldNotifyContacts = bool True (req.sendPNOnPostRideSOS == Just True) (req.isRideEnded == Just True)

enableFollowRideInSos :: [DPDEN.PersonDefaultEmergencyNumberAPIEntity] -> Flow ()
enableFollowRideInSos emergencyContacts = do
  mapM_
    ( \contact -> do
        case contact.contactPersonId of
          Nothing -> pure ()
          Just id -> do
            contactPersonEntity <- QP.findById id >>= fromMaybeM (PersonDoesNotExist id.getId)
            DFR.updateFollowDetails contactPersonEntity contact
    )
    emergencyContacts

createTicketForNewSos :: Person.Person -> DRide.Ride -> DRC.RiderConfig -> Id Merchant.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe Text -> SosReq -> Bool -> Flow (Id SafetyDSos.Sos, Maybe Text)
createTicketForNewSos person ride riderConfig merchantId merchantOperatingCityId mbExternalReferenceId req shouldCreateKaptureTicket = do
  -- Check if SOS exists using shared-services cached query
  mbExistingSos <- SafetyCQSos.findByRideId (cast ride.id)

  case mbExistingSos of
    Just existingSos -> do
      -- Reactivate existing SOS using shared-services function
      result <- SafetySos.createRideBasedSos (cast person.id) (cast ride.id) (cast merchantOperatingCityId) (cast merchantId) req.flow (Just existingSos) existingSos.ticketId mbExternalReferenceId
      void $ callUpdateTicket person result.sosDetails $ Just "SOS Re-Activated"
      return (cast result.sosId, existingSos.ticketId)
    Nothing -> do
      mbSosTicketReq <-
        if riderConfig.enableSupportForSafety && shouldCreateKaptureTicket
          then do
            phoneNumber <- mapM decrypt person.mobileNumber
            let rideMocId = fromMaybe merchantOperatingCityId ride.merchantOperatingCityId
            (merchantShortId, rideCityCode) <- fetchDashboardLinkContext person.merchantId rideMocId
            rideInfo <- SIVR.buildRideInfo ride person phoneNumber
            let kaptureQueue = fromMaybe riderConfig.kaptureConfig.queue riderConfig.kaptureConfig.sosQueue
                mediaLinks =
                  buildDashboardMediaUrls
                    riderConfig.dashboardMediaFileUrlPattern
                    (Just ride.id.getId)
                    Nothing
                    merchantShortId
                    rideCityCode
            return . Just $ SIVR.mkTicket person phoneNumber mediaLinks (Just rideInfo) req.flow riderConfig.kaptureConfig.disposition kaptureQueue
          else return Nothing

      -- Create new SOS using shared-services function
      result <- SafetySos.createRideBasedSos (cast person.id) (cast ride.id) (cast merchantOperatingCityId) (cast merchantId) req.flow Nothing Nothing mbExternalReferenceId
      QRide.updateSosId (Just $ cast result.sosId) ride.id
      case (result.wasReactivated, result.sosDetails.ticketId, mbSosTicketReq) of
        (True, Just existingTicketId, _) -> return (cast result.sosId, Just existingTicketId)
        (_, _, Nothing) -> return (cast result.sosId, Nothing)
        (_, _, Just sosTicketReq) -> do
          ticketResponse <- withTryCatch "createTicket:sosTrigger" (createSosTicket person.merchantId person.merchantOperatingCityId result.sosId.getId sosTicketReq)
          case ticketResponse of
            Right ticketResponse' -> do
              void $ SafetySos.updateSosTicketId result.sosDetails (Just ticketResponse'.ticketId)
              whenJust ticketResponse'.requesterId $ \rid ->
                SafetyQSos.updateRequesterId (Just rid) (cast result.sosId)
              return (cast result.sosId, Just ticketResponse'.ticketId)
            Left _ -> return (cast result.sosId, Nothing)

createNonRideSupportTicket :: Text -> SafetyDSos.SosType -> Person.Person -> Id SafetyDSos.Sos -> DRC.RiderConfig -> Flow (Maybe Text)
createNonRideSupportTicket logTag flow person sosId' riderConfig = do
  logInfo $ logTag <> ": creating non-ride ticket for sosId=" <> sosId'.getId <> " personId=" <> person.id.getId
  phoneNumber <- mapM decrypt person.mobileNumber
  (merchantShortId, cityCode) <- fetchDashboardLinkContext person.merchantId person.merchantOperatingCityId
  let dashboardSosUrl =
        buildDashboardMediaUrls
          riderConfig.dashboardMediaFileUrlPattern
          Nothing
          (Just sosId'.getId)
          merchantShortId
          cityCode
      kaptureQueue = fromMaybe riderConfig.kaptureConfig.queue riderConfig.kaptureConfig.sosQueue
  ticketResponse <-
    withTryCatch logTag $
      Ticket.createSosTicket person.merchantId person.merchantOperatingCityId sosId'.getId $
        SIVR.mkTicket person phoneNumber dashboardSosUrl Nothing flow riderConfig.kaptureConfig.disposition kaptureQueue
  case ticketResponse of
    Right resp -> do
      logInfo $ logTag <> ": ticket created successfully ticketId=" <> resp.ticketId
      whenJust resp.requesterId $ \rid ->
        SafetyQSos.updateRequesterId (Just rid) sosId'
      pure $ Just resp.ticketId
    Left err -> do
      logError $ logTag <> ": ticket creation failed err=" <> show err
      pure Nothing

postSosStatus :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Id SafetyDSos.Sos -> SosUpdateReq -> Flow APISuccess.APISuccess
postSosStatus (mbPersonId, _) sosId req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- Call shared-services function (handles SOS DB update and caching)
  let safetyPersonId = cast @Person.Person @SafetyCommon.Person personId
  updatedSos <- SafetySos.updateSosStatusWithCache sosId req.status safetyPersonId

  void $ callUpdateTicket person updatedSos req.comment
  pure APISuccess.Success

postSosMarkRideAsSafe :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Id SafetyDSos.Sos -> MarkAsSafeReq -> Flow APISuccess.APISuccess
postSosMarkRideAsSafe (mbPersonId, merchantId) sosId MarkAsSafeReq {..} = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  emergencyContacts <- DP.getDefaultEmergencyNumbers (personId, merchantId)
  let contactsToNotify =
        case contacts of
          Nothing -> emergencyContacts.defaultEmergencyNumbers
          Just contactsList ->
            if List.null contactsList
              then []
              else List.filter (\ec -> List.elem ec.mobileNumber contactsList) emergencyContacts.defaultEmergencyNumbers

  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)

  case isMock of
    Just True -> do
      mockSos :: Maybe SafetyDSos.SosMockDrill <- Redis.safeGet $ CQSos.mockSosKey personId
      case mockSos of
        Nothing -> pure ()
        Just _ -> do
          Redis.setExp (CQSos.mockSosKey personId) (SafetyDSos.SosMockDrill {personId = cast personId, status = SafetyDSos.MockResolved}) 13400
      SPDEN.notifyEmergencyContactsWithKey person RiderPush_Safety_SosResolvedSafe Notification.SOS_RESOLVED [("userName", SLP.getName person)] Nothing False emergencyContacts.defaultEmergencyNumbers Nothing
      return APISuccess.Success
    _ -> do
      -- Call shared-services function (handles SOS DB, safetySettings DB, and Redis caching)
      let safetyPersonId = cast @Person.Person @SafetyCommon.Person personId
      result <- SafetySos.markSosAsSafe sosId safetyPersonId isEndLiveTracking isRideEnded

      -- Rider-app operations: Ticket update, location clearing, notifications
      void $ callUpdateTicket person result.updatedSos $ Just "Mark Ride as Safe"

      -- Clear SOS location if needed (rider-app specific)
      when result.shouldStopTracking $ do
        SOSLocation.clearSosRiderLocation sosId

      -- Notify emergency contacts (rider-app)
      when result.shouldNotifyContacts $ do
        let mbSosIdForNotification = if result.isRideBased then Nothing else Just sosId
        SPDEN.notifyEmergencyContactsWithKey person (resolvedPushKey result.notificationKey) Notification.SOS_RESOLVED [("userName", SLP.getName person)] Nothing False contactsToNotify mbSosIdForNotification

      pure APISuccess.Success
  where
    resolvedPushKey = \case
      SafetySos.SosResolvedSafe -> RiderPush_Safety_SosResolvedSafe
      SafetySos.LiveTrackingStopped -> RiderPush_Safety_LiveTrackingStopped

postSosCreateMockSos :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> MockSosReq -> Flow APISuccess.APISuccess
postSosCreateMockSos (mbPersonId, _) MockSosReq {..} = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  emergencyContacts <- DP.getDefaultEmergencyNumbers (personId, person.merchantId)
  safetySettings <- QSafetyExtra.findSafetySettingsWithFallback (cast personId) (QSafetyExtra.getDefaultSafetySettings (cast personId) (Just $ SLP.riderPersonToSafetySettingsPersonDefaults person))
  case startDrill of
    Just True -> do
      SPDEN.notifyEmergencyContacts person RiderPush_Safety_MockDrillStarting (templateVariables person) (notificationTitle, notificationBody person True) Notification.SOS_MOCK_DRILL_NOTIFY Nothing False emergencyContacts.defaultEmergencyNumbers Nothing
      when (fromMaybe False onRide) $ do
        void $ QPDEN.updateShareRideForAll (cast personId) True
        enableFollowRideInSos emergencyContacts.defaultEmergencyNumbers
    _ -> do
      unless (fromMaybe False safetySettings.hasCompletedMockSafetyDrill) $ SafetySos.updateMockSafetyDrillStatus (Just True) (cast personId)
      when (fromMaybe False onRide) $ do
        let mockEntity = SafetyDSos.SosMockDrill {personId = cast personId, status = SafetyDSos.MockPending}
        Redis.setExp (CQSos.mockSosKey personId) mockEntity 13400
      SPDEN.notifyEmergencyContacts person RiderPush_Safety_MockDrill (templateVariables person) (notificationTitle, notificationBody person False) Notification.SOS_MOCK_DRILL Nothing False emergencyContacts.defaultEmergencyNumbers Nothing
  pure APISuccess.Success
  where
    templateVariables person_ = [("userName", SLP.getName person_)]
    notificationBody person_ isStartDrill =
      SLP.getName person_
        <> if isStartDrill
          then " is going to start a test safety drill with you. Tap to follow the test ride. This is a practice exercise, and not a real ride."
          else " has initiated a test safety drill with you. This is a practice exercise, not a real emergency situation..."
    notificationTitle = "Test Safety Drill Alert"

uploadMedia :: Id SafetyDSos.Sos -> Id Person.Person -> SOSVideoUploadReq -> Flow AddSosVideoRes
uploadMedia sosId personId SOSVideoUploadReq {..} = do
  sosDetails <- runInReplica $ SafetySos.findSosById sosId >>= fromMaybeM (SosIdDoesNotExist sosId.getId)
  person <- runInReplica $ QP.findById personId >>= fromMaybeM (PersonNotFound (getId personId))
  merchantConfig <- CQM.findById (person.merchantId) >>= fromMaybeM (MerchantNotFound person.merchantId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  fileSize <- L.runIO $ withFile payload ReadMode hFileSize
  when (fileSize > fromIntegral riderConfig.videoFileSizeUpperLimit) $
    throwError $ FileSizeExceededError (show fileSize)
  mediaFile <- L.runIO $ base64Encode <$> BS.readFile payload
  filePath <- createFilePath "/sos/" ("sos-" <> getId sosId) fileType fileExtension
  mediaFileId <- generateGUID
  now <- getCurrentTime
  let fileUrl =
        merchantConfig.mediaFileUrlPattern
          & T.replace "<DOMAIN>" "sos"
          & T.replace "<FILE_PATH>" filePath
      fileEntity =
        DMF.MediaFile
          { id = mediaFileId,
            _type = fileType,
            url = fileUrl,
            s3FilePath = Just filePath,
            status = Just DMF.COMPLETED,
            fileHash = Nothing,
            name = Nothing,
            size = Nothing,
            createdAt = now,
            updatedAt = Just now
          }
  result <- withTryCatch "S3:put:uploadSosMedia" $ S3.put (T.unpack filePath) mediaFile
  case result of
    Left err -> throwError $ InternalError ("S3 Upload Failed: " <> show err)
    Right _ -> do
      MFQuery.create fileEntity
      let currentMediaFiles = sosDetails.mediaFiles
          updatedMediaFiles = currentMediaFiles <> [mediaFileId]
      void $ SafetySos.updateSosMediaFiles updatedMediaFiles sosId
      phoneNumber <- mapM decrypt person.mobileNumber
      let kaptureQueue = fromMaybe riderConfig.kaptureConfig.queue riderConfig.kaptureConfig.sosQueue
      when riderConfig.enableSupportForSafety $ do
        when (SafetySos.isRideBasedSos sosDetails.entityType) $ do
          rideId <- sosDetails.rideId & fromMaybeM (RideDoesNotExist "Ride ID not found")
          ride <- QRide.findById (cast rideId) >>= fromMaybeM (RideDoesNotExist (getId rideId))
          let rideMocId = fromMaybe person.merchantOperatingCityId ride.merchantOperatingCityId
          rideMoc <- CQMOC.findById rideMocId >>= fromMaybeM (MerchantOperatingCityNotFound rideMocId.getId)
          rideInfo <- SIVR.buildRideInfo ride person phoneNumber
          let merchantShortId = merchantConfig.shortId.getShortId
              rideCityCode =
                case A.toJSON rideMoc.city of
                  A.String code -> code
                  _ -> show rideMoc.city
              mediaLinks =
                buildDashboardMediaUrls
                  riderConfig.dashboardMediaFileUrlPattern
                  Nothing
                  (Just sosId.getId)
                  merchantShortId
                  rideCityCode
          case sosDetails.ticketId of
            Just ticketId -> do
              void $
                withTryCatch "updateSosTicket:sendSosTracking" $
                  withShortRetry $
                    Ticket.updateSosTicket (person.merchantId) person.merchantOperatingCityId sosId.getId Ticket.UpdateTicketReq {comment = "Audio recording/shared media uploaded.", ticketId = ticketId, status = Ticket.Pending, rideDescription = Nothing, issueDetails = Just Ticket.UpdateIssueDetails {mediaFiles = Just mediaLinks, issueDescription = Nothing, issueId = Nothing, subCategory = Nothing, vehicleCategory = Nothing, category = Nothing}, requesterId = sosDetails.requesterId, ticketContext = Just Ticket.SOSAlert, name = Nothing, phoneNo = Nothing, xyneChannelId = Nothing, xyneExternalId = Nothing}
            Nothing -> do
              -- Fallback: create a separate ticket only when SOS has no ticketId (e.g. ticket creation failed earlier)
              void $
                withTryCatch "createSosTicket:sendSosTracking" $
                  withShortRetry $
                    createSosTicket
                      person.merchantId
                      person.merchantOperatingCityId
                      sosId.getId
                      (mkTicket person phoneNumber mediaLinks (Just rideInfo) SafetyDSos.AudioRecording (riderConfig.kaptureConfig.disposition) kaptureQueue)
      whenJust riderConfig.externalSOSConfig $ \sosConfig -> do
        when sosConfig.mediaRequired $ do
          -- Skip if no external reference ID (police SOS not created yet)
          whenJust sosDetails.externalReferenceId $ \_ -> do
            -- Skip if no phone number available
            whenJust phoneNumber $ \phoneNo -> do
              let sosServiceType = flowToSOSService sosConfig.flow
              merchantSvcCfg <-
                getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId, merchantId = person.merchantId.getId, serviceName = Just (DMSC.SOSService sosServiceType)}) Nothing
                  >>= fromMaybeM (MerchantServiceConfigNotFound person.merchantOperatingCityId.getId "SOS" (show sosServiceType))
              case merchantSvcCfg.serviceConfig of
                DMSC.SOSServiceConfig specificConfig -> do
                  let fileName = "sos-" <> getId sosId <> "." <> fileExtension
                  uploadMediaRes <- PoliceSOS.uploadMedia specificConfig phoneNo fileName payload
                  if uploadMediaRes.success
                    then logInfo $ "PoliceSOS:uploadMedia success; sosId=" <> getId sosId <> ", fileName=" <> fileName
                    else logError $ "PoliceSOS:uploadMedia failure; sosId=" <> getId sosId <> ", fileName=" <> fileName <> ", errorMessage=" <> show uploadMediaRes.errorMessage
                _ -> pure ()
      return $ AddSosVideoRes {fileUrl = fileUrl}

callUpdateTicket :: Person.Person -> SafetyDSos.Sos -> Maybe Text -> Flow APISuccess.APISuccess
callUpdateTicket person sosDetails mbComment = do
  case sosDetails.ticketId of
    Just ticketId -> do
      fork "update ticket request" $
        void $ Ticket.updateSosTicket (person.merchantId) person.merchantOperatingCityId sosDetails.id.getId Ticket.UpdateTicketReq {comment = fromMaybe "" mbComment, ticketId = ticketId, status = Ticket.Pending, rideDescription = Nothing, issueDetails = Nothing, requesterId = sosDetails.requesterId, ticketContext = Just Ticket.SOSAlert, name = Nothing, phoneNo = Nothing, xyneChannelId = Nothing, xyneExternalId = Nothing}
      pure APISuccess.Success
    Nothing -> pure APISuccess.Success

sosStatusToTicketStatus :: SafetyDSos.SosStatus -> Ticket.TicketStatus
sosStatusToTicketStatus SafetyDSos.Resolved = Ticket.Solved
sosStatusToTicketStatus SafetyDSos.NotResolved = Ticket.Pending
sosStatusToTicketStatus SafetyDSos.Pending = Ticket.Pending
sosStatusToTicketStatus SafetyDSos.MockPending = Ticket.Pending
sosStatusToTicketStatus SafetyDSos.MockResolved = Ticket.Solved

getSosIvrOutcome :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Flow APISuccess.APISuccess
getSosIvrOutcome mbCallFrom mbCallSid mbCallStatus mbDigitPressed = do
  logDebug $ "IVR response from Exotel: " <> show mbCallSid <> ", " <> show mbDigitPressed <> ", " <> show mbCallStatus <> ", " <> show mbCallFrom
  when (isNothing mbCallSid) $
    throwError CallSidNullError
  let callSid = fromMaybe "" mbCallSid
      validStatus = fromMaybe Call.INVALID_STATUS $ (A.decode . A.encode) =<< mbCallStatus
  callRecord <- QCallStatus.findByCallId callSid
  case callRecord of
    Just res -> processCallRecord callSid mbDigitPressed validStatus res
    Nothing -> throwError $ CallRecordNotFoundError callSid
  pure APISuccess.Success
  where
    processCallRecord :: Text -> Maybe Text -> Call.CallStatus -> DCall.CallStatus -> Flow ()
    processCallRecord callSid mbdigitPressed validStatus res = do
      let digitPressed = fromMaybe "1" $ T.replace "\"" "" <$> mbdigitPressed
      QCallStatus.updateCustomerIvrResponse callSid (Just digitPressed) validStatus
      logDebug $ "digitPressed : " <> digitPressed
      case res.rideId of
        Just rideId -> do
          if digitPressed /= "1"
            then handleEmergencyCall rideId
            else do
              logDebug $ "In exotel response customer pressed : " <> show digitPressed <> " and marking ride as safe."
              void $ QRide.updateSafetyJourneyStatus rideId DRide.Safe
        Nothing -> throwError $ RideIdEmptyInCallRecord callSid

    handleEmergencyCall :: Id DRide.Ride -> Flow ()
    handleEmergencyCall rideId = do
      ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
      booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
      void $ postSosCallPolice (Just booking.riderId, booking.merchantId) (CallPoliceAPI {rideId = rideId})

postSosCallPolice :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> CallPoliceAPI -> Flow APISuccess.APISuccess
postSosCallPolice (mbPersonId, merchantId) CallPoliceAPI {..} = do
  logDebug "User didn't pressed 1 on exotel call"
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  -- Only the rider may report an incident on their ride; anyone else sees it as missing.
  unless (booking.riderId == personId) $ throwError (RideDoesNotExist rideId.getId)
  let merchantOpCityId = booking.merchantOperatingCityId
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOpCityId.getId)
  if riderConfig.incidentReportSupport
    then do
      coordinates <- fetchLatLong ride merchantId
      token <- getTokenofJMService merchantId merchantOpCityId
      incidentReportHandler person merchantId merchantOpCityId ride.id token coordinates riderConfig
      void $ QRide.updateSafetyJourneyStatus rideId DRide.PoliceMonitoring
    else do
      logDebug $ "Incident Report Support is not enabled for this merchant so creating ticket for rideID : " <> show ride.id
      SIVR.createSafetyTicket person ride
  return APISuccess.Success

incidentReportHandler :: Person.Person -> Id Merchant.Merchant -> Id DMOC.MerchantOperatingCity -> Id DRide.Ride -> Text -> Maps.LatLong -> DRC.RiderConfig -> Flow ()
incidentReportHandler person merchantId merchantOpCityId rideId token coordinates riderConfig = do
  logDebug "Initiating Incident Report Police Call"
  merchantIRSvcCfg <- getServiceConfig merchantId merchantOpCityId (DMSC.IncidentReportService ERSS)
  contactNo <- fmap (fromMaybe "0000000000") $ traverse decrypt person.mobileNumber
  res <-
    IncidentReport.reportIncident
      merchantIRSvcCfg
      IncidentReportTypes.IncidentReportReq
        { latitude = coordinates.lat,
          longitude = coordinates.lon,
          mpin = "",
          contactNo = contactNo,
          token = token
        }
  logDebug $ "Incident Report API Response: " <> show res
  scheduleIncidentFollowUp res
  where
    scheduleIncidentFollowUp :: IncidentReportRes -> Flow ()
    scheduleIncidentFollowUp res = do
      let scheduleAfter = max 2 riderConfig.policeTriggerDelay
          callPoliceAPIJobData = CallPoliceApiJobData {rideId, personId = person.id, jmCode = res.incidentData.jmCode}
      logDebug $ "Scheduling safety alert police call after : " <> show scheduleAfter
      Redis.withCrossAppRedis $ Redis.setExp (mkRideCallPoliceAPIKey rideId) (1 :: Int) riderConfig.hardLimitForSafetyJobs
      createJobIn @_ @'CallPoliceApi (Just merchantId) (Just merchantOpCityId) scheduleAfter callPoliceAPIJobData
      pure ()

sendUnattendedSosTicketAlert :: Text -> Flow ()
sendUnattendedSosTicketAlert ticketId = do
  unattendedSosRedisKey :: Maybe Bool <- Redis.safeGet mkUnattendedSosAlertKey
  case unattendedSosRedisKey of
    Just _value -> do
      logTagInfo "Unattended SOS Ticket Alert" ("Alert discarded for Ticket ID: " <> ticketId)
      return ()
    Nothing -> do
      Redis.setExp mkUnattendedSosAlertKey True 60
      sos <- SafetySos.findSosByTicketId (Just ticketId) >>= fromMaybeM (InvalidRequest $ "SOS with ticketId-" <> ticketId <> " does not exist.")
      merchantOpCityId <-
        maybe
          ( ( QP.findById (cast sos.personId)
                >>= fromMaybeM (PersonNotFound (getId sos.personId))
            )
              <&> (.merchantOperatingCityId)
          )
          (return . cast)
          sos.merchantOperatingCityId
      merchantOperatingCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOpCityId.getId)
      let maybeAppId = (HM.lookup DRC.UnattendedTicketAppletID . DRC.exotelMap) =<< riderConfig.exotelAppIdMapping
      mapM_ (sendAlert merchantOperatingCity sos maybeAppId) (fromMaybe [] riderConfig.cxAgentDetails)
  where
    sendAlert :: DMOC.MerchantOperatingCity -> SafetyDSos.Sos -> Maybe Text -> IC.CxAgentDetails -> Flow ()
    sendAlert merchantOpCity sos maybeAppId cxAgentDetails =
      when (SafetySos.isRideBasedSos sos.entityType) $ do
        fork ("Sending unattended sos ticket alert to agentDetails - " <> show cxAgentDetails) $ do
          callStatusId <- generateGUID
          rideId <- sos.rideId & fromMaybeM (RideDoesNotExist "Ride ID not found")
          let callReq =
                Call.InitiateCallReq
                  { fromPhoneNum = cxAgentDetails.agentMobileNumber,
                    toPhoneNum = Nothing,
                    attachments = Call.Attachments $ DUCall.CallAttachments {callStatusId = callStatusId, rideId = Just $ cast @SafetyCommon.Ride @DRide.Ride rideId},
                    appletId = maybeAppId
                  }
          exotelResponse <- Call.initiateCall merchantOpCity.merchantId merchantOpCity.id callReq
          callStatus <- buildCallStatus callStatusId exotelResponse sos merchantOpCity.id
          QCallStatus.create callStatus

    buildCallStatus :: Id DCall.CallStatus -> Call.InitiateCallResp -> SafetyDSos.Sos -> Id DMOC.MerchantOperatingCity -> Flow DCall.CallStatus
    buildCallStatus callStatusId exotelResponse sos merchantOpCityId = do
      now <- getCurrentTime
      return $
        DCall.CallStatus
          { id = callStatusId,
            callId = exotelResponse.callId,
            rideId = cast <$> sos.rideId,
            dtmfNumberUsed = Nothing,
            status = exotelResponse.callStatus,
            callAttempt = Nothing,
            conversationDuration = 0,
            recordingUrl = Nothing,
            merchantId = (cast <$> sos.merchantId) <&> (.getId),
            merchantOperatingCityId = Just merchantOpCityId,
            callService = Just Call.Exotel,
            callError = Nothing,
            createdAt = now,
            updatedAt = now,
            customerIvrResponse = Nothing
          }

    mkUnattendedSosAlertKey :: Text
    mkUnattendedSosAlertKey = "Unattended:SOS:Alert:TicketId-" <> ticketId

postSosUpdateLocation :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Id SafetyDSos.Sos -> SosLocationUpdateReq -> Flow APISuccess.APISuccess
postSosUpdateLocation (mbPersonId, _) sosId req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  sosDetails <- runInReplica $ SafetySos.findSosById sosId >>= fromMaybeM (SosIdDoesNotExist sosId.getId)
  unless (personId == cast sosDetails.personId) $ throwError $ InvalidRequest "PersonId not same"
  unless (sosDetails.status == SafetyDSos.Pending) $ throwError $ InvalidRequest "Can only update location for pending SOS"

  let location = Maps.LatLong {lat = req.lat, lon = req.lon}
  SOSLocation.updateSosRiderLocation sosId location req.accuracy sosDetails.trackingExpiresAt
  SOSLocation.recordSosTrailPoint sosDetails location req.accuracy sosDetails.trackingExpiresAt

  fork "sendExternalSOSTrace" $ sendExternalSOSTrace sosDetails req
  pure APISuccess.Success

type ExternalSOSTraceCache = (Integer, Bool, Maybe SOSInterface.SOSServiceConfig)

sendExternalSOSTrace :: SafetyDSos.Sos -> SosLocationUpdateReq -> Flow ()
sendExternalSOSTrace sosDetails req = do
  let sosId = sosDetails.id
  (pollingIntervalSec, timeDiff) <- getExternalSOSTracePollingConfig (cast <$> sosDetails.merchantOperatingCityId)
  cached :: Maybe ExternalSOSTraceCache <- Redis.safeGet (mkExternalSOSTraceKey sosId)
  now <- getCurrentTime
  let nowSec = round $ utcTimeToPOSIXSeconds now
      ttl = 3600 :: Int -- TODO: Remove this once we have a proper config for ttl as per govt requirements
      -- case sosDetails.trackingExpiresAt of
      --   Just exp' -> max 60 (round (diffUTCTime exp' now))
      --   Nothing -> 3600 :: Int
  case cached of
    Just (_, False, _) -> pure ()
    Just (_, True, Nothing) -> pure ()
    Just (lastTraceSec, True, Just specificConfig) ->
      when (nowSec - lastTraceSec >= fromIntegral pollingIntervalSec) $
        whenJust sosDetails.externalReferenceId $ \trackingId -> do
          mbMobile <- getPersonMobileNo (cast sosDetails.personId)
          whenJust mbMobile $ \mobileNo -> do
            callSOSTraceAPI trackingId specificConfig mobileNo req timeDiff
            Redis.setExp (mkExternalSOSTraceKey sosId) (nowSec, True, Just specificConfig) ttl
    Nothing -> do
      mbConfig <- resolveExternalSOSTraceConfig sosDetails
      let shouldCall = isJust mbConfig
      Redis.setExp (mkExternalSOSTraceKey sosId) (nowSec, shouldCall, mbConfig) ttl
      whenJust mbConfig $ \specificConfig ->
        whenJust sosDetails.externalReferenceId $ \trackingId -> do
          mbMobile <- getPersonMobileNo (cast sosDetails.personId)
          whenJust mbMobile $ \mobileNo ->
            callSOSTraceAPI trackingId specificConfig mobileNo req timeDiff

getExternalSOSTracePollingConfig :: Maybe (Id DMOC.MerchantOperatingCity) -> Flow (Int, Seconds)
getExternalSOSTracePollingConfig = \case
  Nothing -> pure (defaultExternalSOSTracePollingIntervalSec, defaultTimeDiff)
  Just merchantOpCityId -> do
    mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
    case mbRiderConfig of
      Nothing -> pure (defaultExternalSOSTracePollingIntervalSec, defaultTimeDiff)
      Just rc ->
        let interval = maybe defaultExternalSOSTracePollingIntervalSec (.getSeconds) (rc.externalSOSConfig >>= (.tracePollingIntervalSeconds))
         in pure (interval, rc.timeDiffFromUtc)
  where
    defaultExternalSOSTracePollingIntervalSec = 60
    defaultTimeDiff = 19800 -- IST: 5h 30m

resolveExternalSOSTraceConfig :: SafetyDSos.Sos -> Flow (Maybe SOSInterface.SOSServiceConfig)
resolveExternalSOSTraceConfig sosDetails = do
  case (sosDetails.externalReferenceId, sosDetails.merchantId, sosDetails.merchantOperatingCityId) of
    (Just _, Just merchantId, Just merchantOpCityId) -> do
      let merchantOpCityId' = cast merchantOpCityId :: Id DMOC.MerchantOperatingCity
      mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCityId'.getId}) Nothing
      case mbRiderConfig >>= (.externalSOSConfig) of
        Just sosConfig | sosConfig.latLonRequired -> do
          let sosServiceType = flowToSOSService sosConfig.flow
          mbMerchantSvcCfg <- getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId'.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.SOSService sosServiceType)}) Nothing
          pure $ case mbMerchantSvcCfg of
            Just cfg -> case cfg.serviceConfig of
              DMSC.SOSServiceConfig specificConfig -> Just specificConfig
              _ -> Nothing
            Nothing -> Nothing
        _ -> pure Nothing
    _ -> pure Nothing

getPersonMobileNo :: Id Person.Person -> Flow (Maybe Text)
getPersonMobileNo personId =
  runInReplica $
    QP.findById personId >>= \mbPerson ->
      maybe (pure Nothing) (\p -> mapM decrypt p.mobileNumber) mbPerson

callSOSTraceAPI :: Text -> SOSInterface.SOSServiceConfig -> Text -> SosLocationUpdateReq -> Seconds -> Flow ()
callSOSTraceAPI trackingId specificConfig mobileNo req timeDiff = do
  now <- getCurrentTime
  let localNow = addUTCTime (secondsToNominalDiffTime timeDiff) now
  let dateTimeStr = T.pack $ formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" localNow
      traceReq =
        SOSInterface.SOSTraceReq
          { SOSInterface.trackingId = trackingId,
            SOSInterface.mobileNo = mobileNo,
            SOSInterface.dateTime = dateTimeStr,
            SOSInterface.latitude = req.lat,
            SOSInterface.longitude = req.lon,
            SOSInterface.speed = Nothing,
            SOSInterface.gpsAccuracy = req.accuracy
          }
  traceRes <- PoliceSOS.sendSOSTrace specificConfig traceReq
  unless traceRes.success $
    throwError $ InternalError (fromMaybe "SOS Trace failed" traceRes.errorMessage)

mkExternalSOSTraceKey :: Id SafetyDSos.Sos -> Text
mkExternalSOSTraceKey sosId = "SOS:ExternalTrace:" <> sosId.getId

getSosTracking :: Id SafetyDSos.Sos -> Flow SosTrackingRes
getSosTracking sosId = do
  sosTrackingRateLimitOptions <- asks (.sosTrackingRateLimitOptions)
  checkSlidingWindowLimitWithOptions (sosTrackingHitsCountKey sosId) sosTrackingRateLimitOptions

  sosDetails <- runInReplica $ SafetySos.findSosById sosId >>= fromMaybeM (SosIdDoesNotExist sosId.getId)
  unless (sosDetails.flow == SafetyDSos.SafetyFlow && sosDetails.entityType == Just SafetyDSos.NonRide) $
    throwError $ InvalidRequest "Invalid SOS for tracking"

  now <- getCurrentTime
  let isTrackingActive =
        sosDetails.status == SafetyDSos.Pending && case sosDetails.trackingExpiresAt of
          Just expiry -> expiry > now
          Nothing -> False

  currentLocation <-
    if isTrackingActive
      then SOSLocation.getSosRiderLocation sosId
      else return Nothing

  return $
    SosTrackingRes
      { currentLocation = convertToApiLocation <$> currentLocation,
        sosState = sosDetails.sosState,
        status = sosDetails.status
      }
  where
    convertToApiLocation :: SOSLocation.SosLocationData -> SosLocationRes
    convertToApiLocation loc =
      SosLocationRes
        { lat = loc.lat,
          lon = loc.lon,
          accuracy = loc.accuracy
        }

getSosTrail :: Id SafetyDSos.Sos -> Maybe UTCTime -> Flow SosTrailRes
getSosTrail sosId mbSince = do
  sosTrackingRateLimitOptions <- asks (.sosTrackingRateLimitOptions)
  checkSlidingWindowLimitWithOptions (sosTrailHitsCountKey sosId) sosTrackingRateLimitOptions

  sosDetails <- runInReplica $ SafetySos.findSosById sosId >>= fromMaybeM (SosIdDoesNotExist sosId.getId)
  unless (sosDetails.flow == SafetyDSos.SafetyFlow && sosDetails.entityType == Just SafetyDSos.NonRide) $
    throwError $ InvalidRequest "Invalid SOS for tracking"

  now <- getCurrentTime
  let isTrackingActive =
        sosDetails.status == SafetyDSos.Pending && case sosDetails.trackingExpiresAt of
          Just expiry -> expiry > now
          Nothing -> False

  trail <-
    if isTrackingActive
      then SOSLocation.getSosTrailPoints sosId mbSince
      else return []

  return $
    SosTrailRes
      { points = convertToTrailPoint <$> trail,
        sosState = sosDetails.sosState,
        status = sosDetails.status
      }
  where
    convertToTrailPoint :: SOSLocation.SosLocationData -> SosTrailPoint
    convertToTrailPoint loc =
      SosTrailPoint
        { lat = loc.lat,
          lon = loc.lon,
          accuracy = loc.accuracy,
          timestamp = loc.timestamp
        }

getSosTrackingDetails :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Id SafetyDSos.Sos -> Flow SosTrackingDetailsRes
getSosTrackingDetails (mbPersonId, _) sosId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  sosDetails <- runInReplica $ SafetySos.findSosById sosId >>= fromMaybeM (SosIdDoesNotExist sosId.getId)
  unless (sosDetails.flow == SafetyDSos.SafetyFlow && sosDetails.entityType == Just SafetyDSos.NonRide) $
    throwError $ InvalidRequest "Invalid SOS for tracking"
  unless (sosDetails.status == SafetyDSos.Pending) $
    throwError $ InvalidRequest "Location sharing has expired"

  let isSosCreator = personId == cast sosDetails.personId
  isEmergencyContact <-
    if isSosCreator
      then return True
      else do
        emergencyContacts <- runInReplica $ QPDEN.findAllByPersonId (cast sosDetails.personId)
        return $ Foldable.any (\ec -> ec.contactPersonId == Just (cast personId)) emergencyContacts
  unless isEmergencyContact $
    throwError $ InvalidRequest "Access denied"

  person <- QP.findById (cast sosDetails.personId) >>= fromMaybeM (PersonDoesNotExist (getId sosDetails.personId))
  phoneNumber <- mapM decrypt person.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")

  return $
    SosTrackingDetailsRes
      { personName = SLP.getName person,
        mobileNumber = phoneNumber
      }

sosTrackingHitsCountKey :: Id SafetyDSos.Sos -> Text
sosTrackingHitsCountKey sosId = "SosTrackingHits:" <> sosId.getId <> ":hitsCount"

sosTrailHitsCountKey :: Id SafetyDSos.Sos -> Text
sosTrailHitsCountKey sosId = "SosTrailHits:" <> sosId.getId <> ":hitsCount"

erssStatusUpdateHitsCountKey :: Text
erssStatusUpdateHitsCountKey = "ErssStatusUpdateHits:hitsCount"

postSosStartTracking :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> StartTrackingReq -> Flow StartTrackingRes
postSosStartTracking (mbPersonId, merchantId) StartTrackingReq {..} = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)

  when (durationInMinutes < 1 || durationInMinutes > 1440) $
    throwError $ InvalidRequest "Duration must be between 1 and 1440 minutes (24 hours)"

  now <- getCurrentTime
  let durationSeconds = durationInMinutes * 60
  let expiryTimeStamp = addUTCTime (fromIntegral durationSeconds) now

  -- Call shared-services function (handles SOS DB operations)
  let safetyPersonId = cast @Person.Person @SafetyCommon.Person personId
      mbSafetySosId = cast <$> sosId
  finalSosId <- SafetySos.startSosTracking mbSafetySosId safetyPersonId (Just (cast person.merchantId)) (Just (cast person.merchantOperatingCityId)) expiryTimeStamp externalReferenceId SafetyDSos.SafetyFlow -- Handle location updates (rider-app specific)
  whenJust customerLocation $ \location -> do
    SOSLocation.updateSosRiderLocation (cast finalSosId) location Nothing (Just expiryTimeStamp)
  -- An existing session may have a new end time, with or without a new location
  SOSLocation.refreshSosTrailExpiry (cast finalSosId) expiryTimeStamp
  whenJust customerLocation $ \location -> do
    -- The record decides whether it gets a trail; a failed read must not fail the request
    withTryCatch "startTracking:findSosForTrail" (SafetySos.findSosById (cast finalSosId)) >>= \case
      Right (Just sosDetails) -> SOSLocation.recordSosTrailPoint sosDetails location Nothing (Just expiryTimeStamp)
      Right Nothing -> logError $ "SOS trail: no SOS record for sosId=" <> finalSosId.getId
      Left err -> logError $ "SOS trail: could not read sosId=" <> finalSosId.getId <> ": " <> show err

  -- Build tracking URL (rider-app specific)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  let trackLink = buildSosTrackUrl riderConfig Nothing (cast finalSosId)

  emergencyContacts <- DP.getDefaultEmergencyNumbers (personId, merchantId)
  let contactsToNotify =
        if List.null contacts
          then []
          else List.filter (\ec -> List.elem ec.mobileNumber contacts) emergencyContacts.defaultEmergencyNumbers

  when (not (List.null contacts) && List.null contactsToNotify) $
    throwError $ InvalidRequest "No valid emergency contacts found"

  when (not (List.null contactsToNotify)) $ do
    fork "Notifying emergency contacts about live tracking start" $ do
      let formattedExpiryTime = T.pack . formatTime defaultTimeLocale "%I:%M %p" $ expiryTimeStamp
      SPDEN.notifyEmergencyContactsWithKey person RiderPush_Safety_LiveTrackingStarted Notification.SHARE_RIDE [("userName", SLP.getName person), ("expiryTime", formattedExpiryTime)] Nothing False contactsToNotify (Just (cast finalSosId))

  return $
    StartTrackingRes
      { sosId = cast finalSosId,
        trackingUrl = trackLink
      }

postSosUpdateState :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Id SafetyDSos.Sos -> UpdateStateReq -> Flow APISuccess.APISuccess
postSosUpdateState (mbPersonId, _) sosId UpdateStateReq {..} = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- Fetch SOS to check current state (for case statement and early return check)
  sosDetails <- runInReplica $ SafetySos.findSosById sosId >>= fromMaybeM (SosIdDoesNotExist sosId.getId)

  if sosDetails.sosState == Just sosState
    then pure APISuccess.Success
    else do
      emergencyContacts <- DP.getDefaultEmergencyNumbers (personId, person.merchantId)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
      let trackLink = buildSosTrackUrl riderConfig (sosDetails.rideId <&> (.getId)) sosId
      let safetyPersonId = cast @Person.Person @SafetyCommon.Person personId

      -- Call shared-services function (handles validation, state transition, and expiry calculation)
      updatedSos <- case (sosDetails.sosState, sosState) of
        (Just SafetyDSos.LiveTracking, SafetyDSos.SosActive) -> do
          -- Create Kapture ticket if not already present and support for safety is enabled
          mbNewTicketId <-
            if riderConfig.enableSupportForSafety && isNothing sosDetails.ticketId
              then createNonRideSupportTicket "createTicket:sosUpdateState" sosDetails.flow person sosId riderConfig
              else pure Nothing

          -- Single DB write: state + ticketId + expiry together
          result <- SafetySos.updateSosStateWithAutoExpiry safetyPersonId sosDetails sosState mbNewTicketId

          -- Get the calculated expiry time from the updated SOS
          let newExpiryTime = result.trackingExpiresAt
          whenJust newExpiryTime $ SOSLocation.refreshSosTrailExpiry sosId

          mbCurrentLocation <- SOSLocation.getSosRiderLocation sosId
          whenJust mbCurrentLocation $ \locationData -> do
            let location = Maps.LatLong {lat = locationData.lat, lon = locationData.lon}
            whenJust newExpiryTime $ \expiry ->
              SOSLocation.updateSosRiderLocation sosId location locationData.accuracy (Just expiry)

          fork "postSosUpdateState:notifyEmergencyContacts" $ do
            buildSmsReq <-
              MessageBuilder.buildSOSAlertMessage person.merchantOperatingCityId $
                MessageBuilder.BuildSOSAlertMessageReq
                  { userName = SLP.getName person,
                    rideLink = trackLink,
                    rideEndTime = Nothing,
                    isRideEnded = False
                  }
            SPDEN.notifyEmergencyContactsWithKey person RiderPush_Safety_SosAlert Notification.SOS_TRIGGERED [("userName", SLP.getName person)] (Just buildSmsReq) True emergencyContacts.defaultEmergencyNumbers (Just sosId)
          return result
        (Just SafetyDSos.SosActive, SafetyDSos.LiveTracking) -> do
          result <- SafetySos.updateSosStateWithAutoExpiry safetyPersonId sosDetails sosState Nothing
          SPDEN.notifyEmergencyContactsWithKey person RiderPush_Safety_SosResolved Notification.SOS_RESOLVED [("userName", SLP.getName person)] Nothing False emergencyContacts.defaultEmergencyNumbers (Just sosId)
          return result
        _ -> do
          result <- SafetySos.updateSosStateWithAutoExpiry safetyPersonId sosDetails sosState Nothing
          return result

      -- Only update ticket if it already existed before this request.
      -- If the ticket was just created in this request (LiveTracking → SosActive),
      -- skip the update to avoid a redundant comment on a brand-new ticket.
      whenJust sosDetails.ticketId $ \_ticketId -> do
        void $ callUpdateTicket person updatedSos $ Just "SOS State Updated"

      pure APISuccess.Success

postSosUpdateToRide :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Id SafetyDSos.Sos -> UpdateToRideReq -> Flow APISuccess.APISuccess
postSosUpdateToRide (mbPersonId, merchantId) sosId UpdateToRideReq {..} = do
  -- Validate person
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- Validate SOS exists and belongs to person
  sosDetails <- runInReplica $ SafetySos.findSosById sosId >>= fromMaybeM (SosIdDoesNotExist sosId.getId)
  unless (personId == cast sosDetails.personId) $ throwError $ InvalidRequest "PersonId not same"
  unless (sosDetails.entityType == Just SafetyDSos.NonRide) $ throwError $ InvalidRequest "Can only update non-ride SOS to ride"
  -- Validate rideId exists and belongs to person
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  unless (personId == booking.riderId) $ throwError $ InvalidRequest "Ride does not belong to this person"
  -- Update SOS from NonRide to Ride and link ride table
  void $ SafetySos.updateSosFromNonRideToRide sosDetails (cast @DRide.Ride @SafetyCommon.Ride rideId)
  QRide.updateSosId (Just $ cast sosId) ride.id

  -- Same steps as creating a new ride SOS: Kapture ticket, tracking link, notify emergency contacts
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  let trackLink = buildSosTrackUrl riderConfig (Just ride.id.getId) sosId

  when riderConfig.enableSupportForSafety $ do
    phoneNumber <- mapM decrypt person.mobileNumber
    let rideMocId = fromMaybe person.merchantOperatingCityId ride.merchantOperatingCityId
    (merchantShortId, rideCityCode) <- fetchDashboardLinkContext person.merchantId rideMocId
    rideInfo <- SIVR.buildRideInfo ride person phoneNumber
    let kaptureQueue = fromMaybe riderConfig.kaptureConfig.queue riderConfig.kaptureConfig.sosQueue
        dashboardRideInfoUrl =
          buildDashboardMediaUrls
            riderConfig.dashboardMediaFileUrlPattern
            (Just ride.id.getId)
            (Just sosId.getId)
            merchantShortId
            rideCityCode
        mediaLinks = [trackLink] <> dashboardRideInfoUrl
    case sosDetails.ticketId of
      Just existingTicketId ->
        -- Existing ticket from non-ride SOS: update with ride info, no new notifications
        void $
          withTryCatch "updateSosTicket:sosUpdateToRide" $
            Ticket.updateSosTicket person.merchantId person.merchantOperatingCityId sosId.getId $
              Ticket.UpdateTicketReq {comment = "SOS converted from non-ride to ride", ticketId = existingTicketId, status = Ticket.Pending, rideDescription = Just rideInfo, issueDetails = Nothing, requesterId = sosDetails.requesterId, ticketContext = Just Ticket.SOSAlert, name = Nothing, phoneNo = Nothing, xyneChannelId = Nothing, xyneExternalId = Nothing}
      Nothing -> do
        -- No existing ticket: create fresh ticket and notify emergency contacts
        ticketResponse <-
          withTryCatch "createSosTicket:sosUpdateToRide" $
            Ticket.createSosTicket person.merchantId person.merchantOperatingCityId sosId.getId $
              SIVR.mkTicket person phoneNumber mediaLinks (Just rideInfo) SafetyDSos.SafetyFlow riderConfig.kaptureConfig.disposition kaptureQueue
        whenJust (either (const Nothing) (Just . (.ticketId)) ticketResponse) $ \newTicketId ->
          void $ SafetySos.updateSosTicketId sosDetails (Just newTicketId)
        safetySettings <- QSafetyExtra.findSafetySettingsWithFallback (cast personId) (QSafetyExtra.getDefaultSafetySettings (cast personId) (Just $ SLP.riderPersonToSafetySettingsPersonDefaults person))
        when safetySettings.notifySosWithEmergencyContacts $ do
          fork "postSosUpdateToRide:notifyEmergencyContacts" $ do
            buildSmsReq <-
              MessageBuilder.buildSOSAlertMessage person.merchantOperatingCityId $
                MessageBuilder.BuildSOSAlertMessageReq
                  { userName = SLP.getName person,
                    rideLink = trackLink,
                    rideEndTime = T.pack . formatTime defaultTimeLocale "%e-%-m-%Y %-I:%M%P" <$> ride.rideEndTime,
                    isRideEnded = False
                  }
            emergencyContacts <- DP.getDefaultEmergencyNumbers (personId, merchantId)
            void $ QPDEN.updateShareRideForAll (cast personId) True
            enableFollowRideInSos emergencyContacts.defaultEmergencyNumbers
            SPDEN.notifyEmergencyContactsWithKey person RiderPush_Safety_SosAlert Notification.SOS_TRIGGERED [("userName", SLP.getName person)] (Just buildSmsReq) True emergencyContacts.defaultEmergencyNumbers Nothing

  pure APISuccess.Success

handleExternalSOS :: Person.Person -> DRC.ExternalSOSConfig -> SosReq -> Id Person.Person -> DRC.RiderConfig -> Flow (Maybe Text, Maybe SOSInterface.SOSServiceConfig)
handleExternalSOS person sosConfig req personId riderConfig = do
  let sosServiceType = flowToSOSService sosConfig.flow
  mbMerchantSvcCfg <- getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId, merchantId = person.merchantId.getId, serviceName = Just (DMSC.SOSService sosServiceType)}) Nothing
  case mbMerchantSvcCfg of
    Nothing -> do
      logError $ "handleExternalSOS: MerchantServiceConfig not found for SOS service " <> show sosServiceType
      return (Nothing, Nothing)
    Just merchantSvcCfg -> case merchantSvcCfg.serviceConfig of
      DMSC.SOSServiceConfig specificConfig -> do
        mbRide <- maybe (pure Nothing) (\rideId -> QRide.findById rideId) req.rideId
        emergencyContacts <- DP.getDefaultEmergencyNumbers (personId, person.merchantId)
        merchantOpCity <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
        externalSOSDetails <- buildExternalSOSDetails req person sosConfig specificConfig mbRide emergencyContacts.defaultEmergencyNumbers merchantOpCity riderConfig Nothing Nothing
        initialRes <- PoliceSOS.sendInitialSOS specificConfig externalSOSDetails
        if initialRes.success
          then return (initialRes.trackingId, Just specificConfig)
          else do
            logError $ "handleExternalSOS: External SOS call failed: " <> fromMaybe "Unknown error" initialRes.errorMessage
            return (Nothing, Nothing)
      _ -> do
        logError "handleExternalSOS: Invalid SOS Service Config for provider"
        return (Nothing, Nothing)

buildExternalSOSDetails ::
  SosReq ->
  Person.Person ->
  DRC.ExternalSOSConfig ->
  SOSInterface.SOSServiceConfig ->
  Maybe DRide.Ride ->
  [DPDEN.PersonDefaultEmergencyNumberAPIEntity] ->
  DMOC.MerchantOperatingCity ->
  DRC.RiderConfig ->
  Maybe Text ->
  Maybe (Id SafetyDSos.Sos) ->
  Flow SOSInterface.InitialSOSReq
buildExternalSOSDetails req person sosConfig _serviceConfig mbRide emergencyContacts merchantOpCity riderConfig mbComments mbSosId = do
  now <- getCurrentTime
  mobileNo <- fmap (fromMaybe "0000000000") $ traverse decrypt person.mobileNumber
  mbDriverContactNo <- join <$> mapM getDriverMobileNumber mbRide
  emailText <- traverse decrypt person.email
  imeiText <- traverse decrypt person.imeiNumber
  customerDisability <- runInReplica $ PDisability.findByPersonId person.id
  (lat, lon) <- resolveLocation req.customerLocation person mbRide
  let localNow = addUTCTime (secondsToNominalDiffTime riderConfig.timeDiffFromUtc) now
  let dateTimeStr = T.pack $ formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" localNow
  let trackLink = (mbRide >>= (.trackingUrl) <&> showBaseUrl) <|> (mbSosId <&> \sosId -> buildSosTrackUrl riderConfig (mbRide <&> (.id.getId)) sosId)
  let (ec1Name, ec1Phone, ec2Name, ec2Phone) = case emergencyContacts of
        (c1 : c2 : _) -> (Just c1.name, Just c1.mobileNumber, Just c2.name, Just c2.mobileNumber)
        (c1 : _) -> (Just c1.name, Just c1.mobileNumber, Nothing, Nothing)
        _ -> (Nothing, Nothing, Nothing, Nothing)
  let dobStr = T.pack . formatTime defaultTimeLocale "%Y-%m-%d" <$> person.dateOfBirth
  let specialNeedsText =
        customerDisability <&> \d ->
          case d.description of
            Just desc -> d.tag <> " - " <> desc
            Nothing -> d.tag
  return $
    SOSInterface.InitialSOSReq
      { sosId = Nothing,
        dateTime = dateTimeStr,
        latitude = lat,
        longitude = lon,
        speed = Nothing,
        mobileNo = mobileNo,
        imeiNo = imeiText,
        gpsProvider = Nothing,
        senderName = person.firstName,
        address = Nothing,
        gpsAccuracy = Nothing,
        stateCode = sosConfig.stateCode,
        silentCommunication = Nothing,
        specialNeeds = mbComments <|> specialNeedsText,
        dob = dobStr,
        gender = Just $ T.pack $ show person.gender,
        attachmentFileName = Nothing,
        driverName = (.driverName) <$> mbRide,
        driverContactNo = mbDriverContactNo,
        vehicleNo = (.vehicleNumber) <$> mbRide,
        vehicleModel = (.vehicleModel) <$> mbRide,
        vehicleColor = mbRide >>= (.vehicleColor),
        vehicleType = (T.pack . show . (.vehicleVariant)) <$> mbRide,
        vehicleMake = Nothing,
        vehicleAppearanceNotes = Nothing,
        vehicleLat = Nothing,
        vehicleLon = Nothing,
        vehicleLocationUrl = trackLink,
        videoPath = Nothing,
        emergencyContact1Name = ec1Name,
        emergencyContact1Phone = ec1Phone,
        emergencyContact2Name = ec2Name,
        emergencyContact2Phone = ec2Phone,
        city = Just $ T.pack $ show merchantOpCity.city,
        emergencyMessage = Just "SOS Emergency",
        email = emailText,
        vendorName = Just merchantOpCity.merchantShortId.getShortId,
        deviceType = Nothing
      }

resolveLocation :: Maybe Maps.LatLong -> Person.Person -> Maybe DRide.Ride -> Flow (Double, Double)
resolveLocation mbCustomerLoc person mbRide =
  case mbCustomerLoc of
    Just loc -> pure (loc.lat, loc.lon)
    Nothing -> case (person.latestLat, person.latestLon) of
      (Just pLat, Just pLon) -> pure (pLat, pLon)
      _ -> do
        mbDriverLoc <- case mbRide of
          Just ride -> do
            resp <- withTryCatch "getDriverLoc:buildExternalSOSDetails" $ SRide.getDriverLoc ride.id
            case resp of
              Right driverLoc -> pure $ Just (driverLoc.lat, driverLoc.lon)
              Left err -> do
                logError $ "Driver location fetch failed, falling back to ride fromLocation: " <> show err
                pure Nothing
          Nothing -> pure Nothing
        case mbDriverLoc of
          Just (dLat, dLon) -> pure (dLat, dLon)
          Nothing -> pure $ maybe (0.0, 0.0) (\ride -> (ride.fromLocation.lat, ride.fromLocation.lon)) mbRide

buildDashboardMediaUrls :: Maybe Text -> Maybe Text -> Maybe Text -> Text -> Text -> [Text]
buildDashboardMediaUrls mbPattern mbRideId mbSosId merchantShortId cityCode =
  case (mbPattern, mbRideId, mbSosId) of
    (Just patternS, Just rideId, _) ->
      maybeToList $
        mkValidatedDashboardMediaUrl $
          patternS
            & T.replace "<RIDES_OR_SOS>" "rides"
            & T.replace "<ID>" rideId
            & T.replace "<RIDE_ID>" rideId
            & T.replace "<MERCHANT_SHORT_ID>" merchantShortId
            & T.replace "<CITY_CODE>" cityCode
    (Just patternS, Nothing, Just sosId) ->
      maybeToList $
        mkValidatedDashboardMediaUrl $
          patternS
            & T.replace "<RIDES_OR_SOS>" "sos"
            & T.replace "<ID>" sosId
            & T.replace "<RIDE_ID>" sosId
            & T.replace "<MERCHANT_SHORT_ID>" merchantShortId
            & T.replace "<CITY_CODE>" cityCode
    _ -> []

mkValidatedDashboardMediaUrl :: Text -> Maybe Text
mkValidatedDashboardMediaUrl url
  | T.null (T.strip url) = Nothing
  | List.any (`T.isInfixOf` url) unresolvedPlaceholders = Nothing
  | otherwise = Just url
  where
    unresolvedPlaceholders =
      [ "<FILE_PATH>",
        "<RIDES_OR_SOS>",
        "<ID>",
        "<RIDE_ID>",
        "<MERCHANT_SHORT_ID>",
        "<CITY_CODE>"
      ]

fetchDashboardLinkContext :: Id Merchant.Merchant -> Id DMOC.MerchantOperatingCity -> Flow (Text, Text)
fetchDashboardLinkContext merchantId merchantOperatingCityId = do
  merchantConfig <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  merchantOperatingCity <- CQMOC.findById merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOperatingCityId.getId)
  let cityCode =
        case A.toJSON merchantOperatingCity.city of
          A.String code -> code
          _ -> show merchantOperatingCity.city
  pure (merchantConfig.shortId.getShortId, cityCode)

extractStateCode :: SOSInterface.SOSServiceConfig -> Maybe Text
extractStateCode (SOSInterface.ERSSConfig cfg) = cfg.stateCode
extractStateCode _ = Nothing

flowToSOSService :: DRC.ExternalSOSFlow -> SOS.SOSService
flowToSOSService DRC.ERSS = SOS.ERSS
flowToSOSService DRC.GJ112 = SOS.GJ112
flowToSOSService DRC.Trinity = SOS.Trinity

postSosErssStatusUpdate :: API.Types.UI.Sos.ErssStatusUpdateReq -> Flow API.Types.UI.Sos.ErssStatusUpdateRes
postSosErssStatusUpdate req = do
  erssStatusUpdateRateLimitOptions <- asks (.erssStatusUpdateRateLimitOptions)
  checkSlidingWindowLimitWithOptions erssStatusUpdateHitsCountKey erssStatusUpdateRateLimitOptions
  mbSosDetails <- SafetyQSos.findByExternalReferenceId (Just req.idErss)
  case mbSosDetails of
    Nothing ->
      pure $
        API.Types.UI.Sos.ErssStatusUpdateRes
          { resultCode = "OPERATION_FAILURE",
            resultString = Nothing,
            errorMsg = Just $ "No SOS found for tracking ID: " <> req.idErss,
            message = Nothing,
            payLoad = Nothing
          }
    Just sosDetails -> postSosErssStatusUpdateInternal req sosDetails

postSosErssStatusUpdateInternal :: API.Types.UI.Sos.ErssStatusUpdateReq -> SafetyDSos.Sos -> Flow API.Types.UI.Sos.ErssStatusUpdateRes
postSosErssStatusUpdateInternal req sosDetails = do
  let previousStatus = sosDetails.externalReferenceStatus
      newStatus = req.currentStatus
      newEntry = ExternalStatusEntry {status = newStatus, idErss = req.idErss, lastUpdatedTime = req.lastUpdatedTime}
      existingHistory = maybe [] (\h -> fromMaybe [] (A.decode (LBS.fromStrict $ TE.encodeUtf8 h))) sosDetails.externalStatusHistory :: [ExternalStatusEntry]
      updatedHistory = existingHistory <> [newEntry]
      updatedHistoryJson = Just $ TE.decodeUtf8 $ LBS.toStrict $ A.encode updatedHistory

  SafetyQSos.updateExternalReferenceStatus (Just newStatus) updatedHistoryJson sosDetails.id

  logInfo $ "ERSS status update received for SOS " <> sosDetails.id.getId <> ": " <> fromMaybe "none" previousStatus <> " -> " <> newStatus

  pure $
    API.Types.UI.Sos.ErssStatusUpdateRes
      { resultCode = "OPERATION_SUCCESS",
        resultString = Just "Status update received successfully",
        errorMsg = Nothing,
        message = Nothing,
        payLoad = Nothing
      }

getSosGetDetailsByPerson :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> SafetyDSos.SosStatus -> Flow SosDetailsRes
getSosGetDetailsByPerson (mbPersonId, _) sosStatus = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  mbSos <- SafetyQSos.findByPersonIdAndStatus (cast personId) sosStatus
  return SosDetailsRes {sos = mbSos, externalSOSConfig = Nothing}

-- | Build SOS tracking URL based on riderConfig.
-- If sosTrackingLink is configured: replace {#vp#} with "sosTracking" and append sosId.
-- If not configured: replace {#vp#} with "shareRide" in trackingShortUrlPattern, then append rideId (ride) or sosId (non-ride).
buildSosTrackUrl :: DRC.RiderConfig -> Maybe Text -> Id SafetyDSos.Sos -> Text
buildSosTrackUrl riderConfig mbRideId sosId =
  case riderConfig.sosTrackingLink of
    Just sosLink -> T.replace "{#vp#}" "sosTracking" sosLink <> sosId.getId
    Nothing -> T.replace "{#vp#}" "shareRide" riderConfig.trackingShortUrlPattern <> fromMaybe "" mbRideId
