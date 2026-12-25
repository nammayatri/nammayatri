module Domain.Action.UI.Sos
  ( getSosGetDetails,
    postSosCreate,
    postSosMarkRideAsSafe,
    uploadMedia,
    getSosRideDetails,
    getSosRideRoute,
    SOSVideoUploadReq (..),
    AddSosVideoRes (..),
  )
where

import qualified API.Types.UI.Sos
import qualified API.Types.UI.Sos as APISos
import qualified AWS.S3 as S3
import qualified Data.ByteString as BS
import qualified Data.List as List
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import Data.Time.Format (defaultTimeLocale, formatTime)
import qualified Domain.Action.UI.Route as DRoute
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person as Person
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideDetails as DRideDetails
import Domain.Types.TranslationKeys (DriverPushKey (..))
import qualified Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id)
import EulerHS.Types (base64Encode)
import GHC.IO.Handle (hFileSize)
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.Queries.MediaFile as MFQuery
import Kernel.Beam.Functions (runInReplica)
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Maps as Maps
import qualified Kernel.External.Notification as Notification
import Kernel.External.Ticket.Interface.Types as Ticket
import Kernel.Prelude (ToSchema, showBaseUrl)
import qualified Kernel.Prelude
import Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Safety.Domain.Action.UI.Sos as SafetySos
import qualified Safety.Domain.Types.Common as SafetyCommon
import qualified Safety.Domain.Types.SafetySettings as Fields
import qualified Safety.Domain.Types.Sos
import qualified Safety.Domain.Types.Sos as SafetyDSos
import qualified Safety.Storage.CachedQueries.Sos as SafetyCQSos
import qualified Safety.Storage.Queries.SafetySettingsExtra as QSafetyExtra
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified SharedLogic.PersonDefaultEmergencyNumber as SPDEN
import Storage.Beam.IssueManagement ()
import Storage.Beam.Sos ()
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRideDetails
import qualified Storage.Queries.RiderDetails as QRiderDetails
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify
import qualified Tools.Ticket as TicketTools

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

getSosGetDetails ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Types.Id.Id DRide.Ride ->
    Environment.Flow API.Types.UI.Sos.SosDetailsRes
  )
getSosGetDetails (mbPersonId, _, _) rideId_ = do
  personId_ <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  ride <- QRide.findById rideId_ >>= fromMaybeM (RideDoesNotExist rideId_.getId)
  unless (personId_ == ride.driverId) $ throwError $ InvalidRequest "Ride does not belong to this person"
  cached <- SafetyCQSos.findByRideId (cast rideId_)
  mbSosDetails <- case cached of
    Just x -> return (Just x)
    Nothing -> SafetySos.findSosByRideId (cast rideId_)
  case mbSosDetails of
    Nothing -> return APISos.SosDetailsRes {sos = Nothing}
    Just sosDetails -> do
      unless (personId_ == cast sosDetails.personId) $ throwError $ InvalidRequest "PersonId not same"
      return APISos.SosDetailsRes {sos = Just sosDetails}

-- Tracking URL: use transporterConfig pattern when present (parity with rider), else fallback
buildDriverSosTrackLink :: Maybe Text -> ShortId DRide.Ride -> Text
buildDriverSosTrackLink mbPattern rideId =
  case mbPattern of
    Nothing -> "https://nammayatri.in/p/?vp=shareRide&rideId=" <> rideId.getShortId
    Just urlPattern -> Notify.buildTemplate [("vp", "shareRide")] urlPattern <> rideId.getShortId

driverGetName :: Person.Person -> Text
driverGetName person = person.firstName <> " " <> fromMaybe "" person.lastName

buildRideInfo :: DRide.Ride -> DBooking.Booking -> DRideDetails.RideDetails -> Person.Person -> Maybe Text -> Maybe Text -> Ticket.RideInfo
buildRideInfo ride booking rideDetails person driverPhoneNumber customerPhoneNumber =
  Ticket.RideInfo
    { rideShortId = ride.shortId.getShortId,
      rideCity = show person.merchantOperatingCityId,
      customerName = booking.riderName,
      customerPhoneNo = customerPhoneNumber,
      driverName = Just $ driverGetName person,
      driverPhoneNo = driverPhoneNumber,
      vehicleNo = rideDetails.vehicleNumber,
      vehicleCategory = show <$> ride.vehicleVariant,
      vehicleServiceTier = ride.vehicleServiceTierName,
      status = show ride.status,
      rideType = Nothing,
      rideCreatedAt = ride.createdAt,
      pickupLocation = castLocation ride.fromLocation,
      dropLocation = castLocation <$> ride.toLocation,
      fare = Nothing
    }
  where
    castLocation loc =
      Ticket.Location
        { lat = loc.lat,
          lon = loc.lon,
          street = loc.address.street,
          city = loc.address.city,
          state = loc.address.state,
          country = loc.address.country,
          building = loc.address.building,
          areaCode = loc.address.areaCode,
          area = loc.address.area
        }

-- | The issue id sent with every ticket call for a ride's SOS. Xyne rejects a ticket without one, and
-- uses it to keep the SOS, its updates and its recordings in one ticket. It comes from the ride because
-- the ticket is created before the SOS is saved, and a ride reuses its SOS.
sosTicketIssueId :: Id ride -> Text
sosTicketIssueId rideId = "sos-" <> rideId.getId

sosUpdateIssueDetails :: Maybe [Text] -> Id ride -> Ticket.UpdateIssueDetails
sosUpdateIssueDetails mediaLinks rideId =
  Ticket.UpdateIssueDetails
    { issueId = Just $ sosTicketIssueId rideId,
      mediaFiles = mediaLinks,
      category = Just "Code Red",
      issueDescription = Nothing,
      subCategory = Nothing,
      vehicleCategory = Nothing
    }

mkTicket :: Person.Person -> Id DRide.Ride -> Maybe Text -> [Text] -> Ticket.RideInfo -> SafetyDSos.SosType -> Text -> Text -> Ticket.CreateTicketReq
mkTicket person rideId phoneNumber mediaLinks info flow disposition queue =
  Ticket.CreateTicketReq
    { category = "Code Red",
      subCategory = Just "SOS Alert (follow-back)",
      issueId = Just $ sosTicketIssueId rideId,
      issueDescription = sosIssueDescription flow,
      mediaFiles = Just mediaLinks,
      name = Just $ driverGetName person,
      phoneNo = phoneNumber,
      personId = person.id.getId,
      classification = Ticket.DRIVER,
      rideDescription = Just info,
      disposition = disposition,
      queue = queue,
      becknIssueId = Nothing,
      ticketContext = Just Ticket.SOSAlert,
      xyneChannelId = Nothing,
      xyneTicketBody = Nothing,
      xyneSenderName = Nothing,
      xyneExternalId = Nothing,
      xyneBotLabel = Nothing,
      xyneCustomerRating = Nothing,
      xyneAirportType = Nothing,
      xyneFormFields = Nothing,
      xyneAssignedToEmail = Nothing
    }
  where
    sosIssueDescription = \case
      SafetyDSos.Police -> "112 called"
      SafetyDSos.AudioRecording -> "Audio recording shared."
      SafetyDSos.CustomerCare -> "Customer care called."
      _ -> "SOS activated (driver)"

createTicketForNewSos :: Person.Person -> DRide.Ride -> DBooking.Booking -> Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> Id Domain.Types.Merchant.Merchant -> Bool -> Text -> Text -> Text -> API.Types.UI.Sos.SosReq -> Environment.Flow (Id SafetyDSos.Sos)
createTicketForNewSos person ride booking _merchantOperatingCityId _merchantId enableSupportForSafety kaptureDisposition kaptureQueue trackLink req = do
  cached <- SafetyCQSos.findByRideId (cast ride.id)
  mbExistingSos <- case cached of
    Just x -> pure (Just x)
    Nothing -> SafetySos.findSosByRideId (cast ride.id)
  case mbExistingSos of
    Just existingSos -> do
      logDebug $ "createTicketForNewSos: reactivating SOS, rideId=" <> ride.id.getId <> ", personId=" <> person.id.getId <> ", existingSosId=" <> existingSos.id.getId
      result <- SafetySos.createRideBasedSos (cast person.id) (cast ride.id) (cast _merchantOperatingCityId) (cast _merchantId) req.flow (Just existingSos) existingSos.ticketId Nothing
      QRide.updateSosId (Just $ cast result.sosId) ride.id
      logDebug $ "createTicketForNewSos: createRideBasedSos (reactivate) returned, sosId=" <> result.sosId.getId
      void $ callUpdateTicket person result.sosDetails $ Just "SOS Re-Activated"
      return (cast result.sosId)
    Nothing -> do
      driverPhoneNumber <- mapM decrypt person.mobileNumber
      rideDetails <- QRideDetails.findById ride.id >>= fromMaybeM (InvalidRequest $ "RideDetailsNotFound: " <> ride.id.getId)
      customerPhoneNumber <- case booking.riderId of
        Nothing -> pure Nothing
        Just riderDetailsId -> do
          riderDetails <- QRiderDetails.findById riderDetailsId >>= fromMaybeM (RiderDetailsNotFound riderDetailsId.getId)
          mobileNumber <- decrypt riderDetails.mobileNumber
          pure $ Just (riderDetails.mobileCountryCode <> mobileNumber)
      let rideInfo = buildRideInfo ride booking rideDetails person driverPhoneNumber customerPhoneNumber
      ticketId <- do
        if enableSupportForSafety
          then do
            ticketResponse <-
              withTryCatch "createTicket:sosTrigger" $
                TicketTools.createTicket person.merchantId person.merchantOperatingCityId $
                  mkTicket person ride.id driverPhoneNumber [trackLink] rideInfo req.flow kaptureDisposition kaptureQueue
            case ticketResponse of
              Right ticketResponse' -> return (Just ticketResponse'.ticketId)
              Left err -> do
                logError $ "createTicket:sosTrigger failed for ride " <> ride.id.getId <> " / person " <> person.id.getId <> ": " <> T.pack (show err)
                return Nothing
          else return Nothing
      logDebug $ "createTicketForNewSos: creating new SOS, rideId=" <> ride.id.getId <> ", personId=" <> person.id.getId
      result <- SafetySos.createRideBasedSos (cast person.id) (cast ride.id) (cast _merchantOperatingCityId) (cast _merchantId) req.flow Nothing ticketId Nothing
      logDebug $ "createTicketForNewSos: createRideBasedSos (new) returned, sosId=" <> result.sosId.getId
      return (cast result.sosId)

callUpdateTicket :: Person.Person -> SafetyDSos.Sos -> Maybe Text -> Environment.Flow Kernel.Types.APISuccess.APISuccess
callUpdateTicket person sosDetails mbComment = do
  case sosDetails.ticketId of
    Just ticketId -> do
      fork "update ticket request" $
        void $
          TicketTools.updateTicket
            person.merchantId
            person.merchantOperatingCityId
            Ticket.UpdateTicketReq {comment = fromMaybe "" mbComment, ticketId = ticketId, status = Ticket.Pending, rideDescription = Nothing, issueDetails = sosUpdateIssueDetails Nothing <$> sosDetails.rideId, requesterId = Nothing, ticketContext = Just Ticket.SOSAlert, name = Nothing, phoneNo = Nothing, xyneChannelId = Nothing, xyneExternalId = Nothing}
      pure Kernel.Types.APISuccess.Success
    Nothing -> pure Kernel.Types.APISuccess.Success

postSosCreate ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    API.Types.UI.Sos.SosReq ->
    Environment.Flow API.Types.UI.Sos.SosRes
  )
postSosCreate (mbPersonId, _merchantId, _merchantOperatingCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  safetySettings <- QSafetyExtra.findSafetySettingsWithFallback (cast personId) (QSafetyExtra.getDefaultSafetySettings (cast personId) Nothing)
  rideId <- req.rideId & fromMaybeM (RideDoesNotExist "Ride Id is required")
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  unless (personId == ride.driverId) $ throwError $ InvalidRequest "Ride does not belong to this person"
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
  let enableSupportForSafety = fromMaybe False transporterConfig.enableSupportForSafety
      kaptureDisposition = transporterConfig.kaptureDisposition
      kaptureQueue = transporterConfig.kaptureQueue
      trackLink = buildDriverSosTrackLink transporterConfig.trackingShortUrlPattern ride.shortId
  sosId <- createTicketForNewSos person ride booking _merchantOperatingCityId _merchantId enableSupportForSafety kaptureDisposition kaptureQueue trackLink req
  buildSmsReq <-
    MessageBuilder.buildSOSAlertMessage person.merchantOperatingCityId $
      MessageBuilder.BuildSOSAlertMessageReq
        { userName = driverGetName person,
          rideLink = trackLink,
          rideEndTime = fmap (T.pack . formatTime defaultTimeLocale "%e-%-m-%Y %-I:%M%P") (ride.tripEndTime :: Maybe UTCTime),
          isRideEnded = fromMaybe False req.isRideEnded
        }
  emergencyContacts <- SPDEN.getDriverDefaultEmergencyNumbers personId
  when (triggerShareRideAndNotifyContacts safetySettings) $
    fork "sendSmsToEmergencyContacts" $
      SPDEN.sendSmsToAllEmergencyContacts "SOS" person buildSmsReq emergencyContacts
  return $ APISos.SosRes {sosId = sosId}
  where
    triggerShareRideAndNotifyContacts safetySettings = (fromMaybe safetySettings.notifySosWithEmergencyContacts req.notifyAllContacts) && req.flow == SafetyDSos.SafetyFlow

postSosMarkRideAsSafe ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
    API.Types.UI.Sos.MarkAsSafeReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postSosMarkRideAsSafe (mbPersonId, _merchantId, _) sosId API.Types.UI.Sos.MarkAsSafeReq {..} = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  void $ QSafetyExtra.findSafetySettingsWithFallback (cast personId) (QSafetyExtra.getDefaultSafetySettings (cast personId) Nothing)
  emergencyContacts <- SPDEN.getDriverDefaultEmergencyNumbers personId
  let contactsToNotify =
        case contacts of
          Nothing -> emergencyContacts
          Just contactsList ->
            if List.null contactsList
              then []
              else List.filter (\ec -> ec.mobileNumber `List.elem` contactsList) emergencyContacts
  let safetyPersonId = cast @Person.Person @SafetyCommon.Person personId
  result <- SafetySos.markSosAsSafe sosId safetyPersonId isEndLiveTracking isRideEnded
  void $ callUpdateTicket person result.updatedSos $ Just "Mark Ride as Safe"
  when result.shouldNotifyContacts $
    SPDEN.notifyEmergencyContactsWithKey "SOS" person (resolvedPushKey result.notificationKey) Notification.SOS_RESOLVED [("userName", driverGetName person)] Nothing False contactsToNotify Nothing
  pure Kernel.Types.APISuccess.Success
  where
    resolvedPushKey = \case
      SafetySos.SosResolvedSafe -> DriverPush_Safety_SosResolvedSafe
      SafetySos.LiveTrackingStopped -> DriverPush_Safety_LiveTrackingStopped

uploadMedia :: Id SafetyDSos.Sos -> Id Person.Person -> SOSVideoUploadReq -> Environment.Flow AddSosVideoRes
uploadMedia sosId personId SOSVideoUploadReq {..} = do
  sosDetails <- runInReplica $ SafetySos.findSosById sosId >>= fromMaybeM (SosIdDoesNotExist sosId.getId)
  person <- runInReplica $ QP.findById personId >>= fromMaybeM (PersonNotFound (getId personId))
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
  fileSize <- L.runIO $ withFile payload ReadMode hFileSize
  when (fileSize > fromIntegral transporterConfig.mediaFileSizeUpperLimit) $
    throwError $ FileSizeExceededError (show fileSize)
  mediaFile <- L.runIO $ base64Encode <$> BS.readFile payload
  filePath <- S3.createFilePath "/sos/" ("sos-" <> getId sosId) fileType fileExtension
  mediaFileId <- generateGUID
  now <- getCurrentTime
  let fileUrl =
        transporterConfig.mediaFileUrlPattern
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
    Left err -> do
      logError $ "S3:put:uploadSosMedia failed, filePath=" <> filePath <> ", error=" <> T.pack (show err)
      throwError $ InternalError "S3 Upload Failed"
    Right _ -> do
      MFQuery.create fileEntity
      let currentMediaFiles = sosDetails.mediaFiles
          updatedMediaFiles = currentMediaFiles <> [mediaFileId]
      void $ SafetySos.updateSosMediaFiles updatedMediaFiles sosId
      -- Create/update Kapture ticket with media link when support for safety is enabled (parity with rider)
      let enableSupportForSafety = fromMaybe False transporterConfig.enableSupportForSafety
          dashboardFileUrl =
            maybe
              []
              ( \urlPattern ->
                  [ urlPattern
                      & T.replace "<FILE_PATH>" filePath
                  ]
              )
              transporterConfig.dashboardMediaFileUrlPattern
      when enableSupportForSafety $ do
        when (SafetySos.isRideBasedSos sosDetails.entityType) $ do
          rideId <- sosDetails.rideId & fromMaybeM (RideDoesNotExist "Ride ID not found")
          ride <- QRide.findById (cast rideId) >>= fromMaybeM (RideDoesNotExist (getId rideId))
          booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
          driverPhoneNumber <- mapM decrypt person.mobileNumber
          rideDetails <- runInReplica $ QRideDetails.findById ride.id >>= fromMaybeM (InvalidRequest $ "RideDetailsNotFound: " <> ride.id.getId)
          customerPhoneNumber <- case booking.riderId of
            Nothing -> pure Nothing
            Just riderDetailsId -> do
              riderDetails <- runInReplica $ QRiderDetails.findById riderDetailsId >>= fromMaybeM (RiderDetailsNotFound riderDetailsId.getId)
              mobileNumber <- decrypt riderDetails.mobileNumber
              pure $ Just (riderDetails.mobileCountryCode <> mobileNumber)
          let rideInfo = buildRideInfo ride booking rideDetails person driverPhoneNumber customerPhoneNumber
              trackLink = buildDriverSosTrackLink transporterConfig.trackingShortUrlPattern ride.shortId
              mediaLinks = [trackLink] <> dashboardFileUrl
          case sosDetails.ticketId of
            Just ticketId -> do
              void $
                withTryCatch "updateTicket:sendSosTracking" $
                  withShortRetry $
                    TicketTools.updateTicket person.merchantId person.merchantOperatingCityId Ticket.UpdateTicketReq {comment = "Audio recording/shared media uploaded.", ticketId = ticketId, status = Ticket.Pending, rideDescription = Nothing, issueDetails = Just $ sosUpdateIssueDetails (Just mediaLinks) ride.id, requesterId = Nothing, ticketContext = Just Ticket.SOSAlert, name = Nothing, phoneNo = Nothing, xyneChannelId = Nothing, xyneExternalId = Nothing}
            Nothing -> do
              -- Fallback: create a separate ticket only when SOS has no ticketId (e.g. ticket creation failed earlier)
              void $
                withTryCatch "createTicket:sendSosTracking" $
                  withShortRetry $
                    TicketTools.createTicket person.merchantId person.merchantOperatingCityId $
                      mkTicket person ride.id driverPhoneNumber mediaLinks rideInfo SafetyDSos.AudioRecording transporterConfig.kaptureDisposition transporterConfig.kaptureQueue
      return $ AddSosVideoRes {fileUrl = fileUrl}

getSosRideDetails :: (Kernel.Types.Id.ShortId DRide.Ride -> Environment.Flow API.Types.UI.Sos.RideDetailsForDriverRes)
getSosRideDetails rideShortId = do
  checkSlidingWindowLimitWithOptions ("SosRideDetails:rateLimit:" <> rideShortId.getShortId) (APIRateLimitOptions {limit = 20, limitResetTimeInSec = 60})
  ride <- QRide.findByShortId rideShortId >>= fromMaybeM (RideDoesNotExist rideShortId.getShortId)
  rideDetails <- QRideDetails.findById ride.id >>= fromMaybeM (InvalidRequest $ "RideDetailsNotFound: " <> ride.id.getId)
  return
    APISos.RideDetailsForDriverRes
      { trackingUrl = showBaseUrl ride.trackingUrl,
        driverName = rideDetails.driverName,
        tripStartPos = ride.tripStartPos,
        tripEndPos = ride.tripEndPos,
        vehicleNumber = rideDetails.vehicleNumber,
        vehicleVariant = rideDetails.vehicleVariant,
        vehicleModel = rideDetails.vehicleModel,
        vehicleColor = rideDetails.vehicleColor,
        rideStatus = Just ride.status,
        pickupLocation = Just $ mkSosRideLocation ride.fromLocation,
        dropLocation = mkSosRideLocation <$> ride.toLocation
      }

mkSosRideLocation :: DLoc.Location -> APISos.SosRideLocation
mkSosRideLocation loc =
  APISos.SosRideLocation
    { lat = loc.lat,
      lon = loc.lon,
      address = mkReadableAddress loc.address
    }

mkReadableAddress :: DLoc.LocationAddress -> Maybe Text
mkReadableAddress addr =
  nonBlank addr.fullAddress
    <|> nonBlank (Just . T.intercalate ", " $ mapMaybe nonBlank [addr.door, addr.building, addr.street, addr.area, addr.city, addr.state, addr.country])
  where
    nonBlank = \case
      Just t | not (T.null (T.strip t)) -> Just t
      _ -> Nothing

getSosRideRoute :: Kernel.Types.Id.ShortId DRide.Ride -> Double -> Double -> Environment.Flow Maps.GetRoutesResp
getSosRideRoute rideShortId currLat currLon = do
  checkSlidingWindowLimitWithOptions ("SosRideRoute:rateLimit:" <> rideShortId.getShortId) (APIRateLimitOptions {limit = 30, limitResetTimeInSec = 60})
  ride <- runInReplica (QRide.findByShortId rideShortId) >>= fromMaybeM (RideDoesNotExist rideShortId.getShortId)
  (getRoutes, target) <- case ride.status of
    DRide.NEW -> pure (DRoute.getPickupRoutes, ride.fromLocation)
    DRide.INPROGRESS -> (DRoute.getTripRoutes,) <$> fromMaybeM (InvalidRequest "Drop location does not exist for this ride") ride.toLocation
    _ -> throwError (RideInvalidStatus $ show ride.status)
  merchantId <- case ride.merchantId of
    Just mId -> pure mId
    Nothing -> (.providerId) <$> (runInReplica (QBooking.findById ride.bookingId) >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId))
  getRoutes (ride.driverId, merchantId, ride.merchantOperatingCityId) (Just ride.id.getId) $
    Maps.GetRoutesReq
      { waypoints = Maps.LatLong currLat currLon NE.:| [Maps.LatLong target.lat target.lon],
        mode = Just Maps.CAR,
        calcPoints = True
      }
