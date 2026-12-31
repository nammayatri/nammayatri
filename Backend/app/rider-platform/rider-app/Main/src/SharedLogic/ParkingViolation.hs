-- | Parking violations are approval_request rows: requestType VehicleViolationAlert, requestee = the parking place,
-- entity = the normalized plate. Raised by place staff (dashboard) or citizens (rider app), approved or rejected on the dashboard.
module SharedLogic.ParkingViolation
  ( RaiseReq (..),
    prepare,
    create,
    citizenPlace,
    checkCitizenLimits,
    list,
    getOfPlace,
    decide,
    initialStatus,
    uploadMedia,
    mediaOfPlace,
    fetchPhotos,
    toView,
    withTowings,
    withTowing,
    toSummary,
    RiderViolation (..),
    violationsOfRider,
    violationOfRider,
  )
where

import qualified API.Types.Dashboard.AppManagement.Tickets as API
import qualified AWS.S3 as S3
import qualified DashboardAlert.Domain.Types.DashboardAlert as DDA
import qualified DashboardAlert.Storage.Queries.DashboardAlert as QDA
import qualified Data.List as L
import qualified Data.Text as T
import qualified Domain.Action.UI.TicketService as TicketService
import qualified Domain.Types.Alert.AlertEntityType as DAET
import qualified Domain.Types.Alert.AlertRequestData as DARD
import qualified Domain.Types.Alert.AlertRequestStatus as DARS
import qualified Domain.Types.Alert.AlertRequestType as DART
import Domain.Types.Alert.VehicleViolation (VehicleViolationType (..), ViolationSource (..))
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.TicketBooking as DTB
import qualified Domain.Types.TicketBookingService as DTBS
import qualified Domain.Types.TicketPlace as DTP
import qualified Domain.Types.TicketService as DTS
import Domain.Types.TranslationKeys (RiderPushKey (..))
import Environment
import qualified IssueManagement.Common.UI.Issue as IssueCommon
import qualified IssueManagement.Domain.Action.UI.Issue as IssueAction
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.Queries.MediaFile as QMediaFile
import Kernel.External.Maps.Types (LatLong)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import qualified Kernel.Types.Price as Price
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.ParkingNotification as PN
import Storage.Beam.DashboardAlert ()
import Storage.Beam.IssueManagement ()
import Storage.Beam.VehicleRecovery ()
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.ParkingViolation as QPV
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.TicketBookingExtra as QTBE
import qualified Storage.Queries.TicketBookingService as QTBS
import qualified Storage.Queries.TicketBookingServiceExtra as QTBSE
import qualified Storage.Queries.TicketPlace as QTicketPlace
import qualified Storage.Queries.TicketService as QTicketService
import qualified Storage.Queries.VehicleRecoveryExtra as QVRE
import Tools.Error
import qualified VehicleRecovery.Domain.Types.VehicleRecovery as DVR

data RaiseReq = RaiseReq
  { serviceId :: Maybe (Id DTS.TicketService),
    vehicleNumber :: Text,
    violationType :: VehicleViolationType,
    vehicleType :: Maybe Text,
    mediaFileIds :: [Id DMF.MediaFile],
    location :: Maybe LatLong,
    source :: ViolationSource,
    reporterId :: Text,
    reporterType :: DDA.RequestorType
  }

-- | Validates a report and builds its row; a paid stay covering the vehicle now does not block it, it is flagged.
prepare :: Id DM.Merchant -> DTP.TicketPlace -> RaiseReq -> Flow DDA.DashboardAlert
prepare merchantId place req = do
  unless (place.placeType == DTP.Parking) $ throwError $ InvalidRequest "Violations are raised only at parking places"
  zone <- forM req.serviceId $ \sid -> do
    service <- QTicketService.findById sid >>= fromMaybeM (TicketServiceNotFound sid.getId)
    unless (service.placesId == place.id.getId) $ throwError $ InvalidRequest "Service not found in this place"
    pure service
  let plate = TicketService.normalizePlate req.vehicleNumber
  when (T.null plate) $ throwError $ InvalidRequest "vehicleNumber is required"
  when (length req.mediaFileIds > 3) $ throwError $ InvalidRequest "At most 3 photos"
  forM_ req.mediaFileIds $ \mediaId -> do
    mediaFile <- QMediaFile.findById mediaId >>= fromMaybeM (InvalidRequest "Photo not found")
    unless (maybe False (mediaOfPlace place.id) mediaFile.s3FilePath) $ throwError $ InvalidRequest "Photo not found"
  now <- getCurrentTime
  zoneIds <- map (.id) <$> QTicketService.getTicketServicesByPlaceId place.id.getId
  -- bookings store the plate as typed (upper-cased, trimmed), so look up both spellings
  paidRows <- concat <$> mapM QTBS.findPaidTimeWindowByVehicleNumber (L.nub [T.toUpper (T.strip req.vehicleNumber), plate])
  let covering (r :: DTBS.TicketBookingService) = r.ticketServiceId `elem` zoneIds && maybe False (<= now) r.startTime && maybe False (> now) r.expiryDate
      mbPaid = find covering paidRows
  parkingConfig <- cityParkingConfig place
  violationId <- generateGUID
  pure
    DDA.DashboardAlert
      { id = violationId,
        requestorId = Id req.reporterId,
        requestorType = req.reporterType,
        requesteeId = Id place.id.getId,
        requesteeType = DDA.TicketPlace,
        requestType = DART.VehicleViolationAlert,
        requestData =
          DARD.VehicleViolation
            DARD.VehicleViolationData
              { ticketServiceId = (.getId) <$> req.serviceId,
                violationType = req.violationType,
                fineAmount = violationFine parkingConfig req.violationType,
                currency = INR,
                location = req.location,
                mediaFileIds = (.getId) <$> req.mediaFileIds,
                source = req.source,
                ticketBookingServiceId = (\r -> (fromMaybe r.id r.parentBookingServiceId).getId) <$> mbPaid,
                stayPaid = isJust mbPaid,
                vehicleType = req.vehicleType
              },
        entityId = Just plate,
        entityType = Just DAET.VehiclePlateEntity,
        title = show req.violationType <> " · " <> plate,
        body = place.name <> maybe "" ((" · " <>) . (.service)) zone,
        status = initialStatus req.violationType,
        reason = Nothing,
        createdAt = now,
        updatedAt = now,
        merchantId = cast merchantId,
        merchantOperatingCityId = cast place.merchantOperatingCityId
      }

-- | Saves a violation. A warning is in force at once, so the riders of its plate hear of it now.
create :: DDA.DashboardAlert -> Flow ()
create alert = do
  QDA.create alert
  when (alert.status == DARS.ACCEPTED) $ notifyStep alert RiderPush_Parking_Warned

-- | Tells the riders of a violation's plate about one of its steps.
notifyStep :: DDA.DashboardAlert -> RiderPushKey -> Flow ()
notifyStep alert key = case (alert.requestData, alert.entityId) of
  (DARD.VehicleViolation d, Just plate) ->
    PN.notifyPlateRiders (cast alert.merchantOperatingCityId) plate alert.id.getId key [("placeName", alert.body), ("amount", Price.highPrecMoneyToText d.fineAmount)]
  _ -> pure ()

cityParkingConfig :: DTP.TicketPlace -> Flow (Maybe DRC.ParkingConfig)
cityParkingConfig place =
  (\(config :: DRC.RiderConfig) -> config.parkingConfig) <$> (getConfig (RiderConfigDimensions {merchantOperatingCityId = place.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist place.merchantOperatingCityId.getId))

-- | rider_config.parkingConfig.violationFines, e.g. {"clamping": 200, "towing": 1000}; a missing type and Warning are 0.
violationFine :: Maybe DRC.ParkingConfig -> VehicleViolationType -> HighPrecMoney
violationFine mbCfg violationType =
  fromMaybe 0 $ do
    fines <- mbCfg >>= (.violationFines)
    case violationType of
      Warning -> Nothing
      Clamping -> fines.clamping
      Towing -> fines.towing

-- | A live parking place of the rider's city.
citizenPlace :: Id DP.Person -> Id DTP.TicketPlace -> Flow DTP.TicketPlace
citizenPlace personId placeId = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  place <- QTicketPlace.findById placeId >>= fromMaybeM (TicketPlaceNotFound placeId.getId)
  unless (place.merchantOperatingCityId == person.merchantOperatingCityId && place.placeType == DTP.Parking && place.status == DTP.Active) $
    throwError $ TicketPlaceNotFound placeId.getId
  pure place

-- | Per reporter per hour and per day, and one report per plate per place within the cooldown
-- (rider_config.parkingConfig.citizenReportLimits: perHour 5, perDay 20, plateCooldownSeconds 3600 by default).
checkCitizenLimits :: Id DP.Person -> DTP.TicketPlace -> Text -> Flow ()
checkCitizenLimits personId place vehicleNumber = do
  parkingConfig <- cityParkingConfig place
  let limits = parkingConfig >>= (.citizenReportLimits)
      limitOf field def = fromMaybe def (limits >>= field)
      key = ("ParkingViolationReport:" <>)
  checkSlidingWindowLimitWithOptions (key "hour:" <> personId.getId) APIRateLimitOptions {limit = limitOf (.perHour) 5, limitResetTimeInSec = 3600}
  checkSlidingWindowLimitWithOptions (key "day:" <> personId.getId) APIRateLimitOptions {limit = limitOf (.perDay) 20, limitResetTimeInSec = 86400}
  -- a plain expiring key: the sliding window drops a single hit at the next frame, so limit 1 would reopen within seconds
  let cooldown = limitOf (.plateCooldownSeconds) 3600
  fresh <- Redis.setNxExpire (key "plate:" <> place.id.getId <> ":" <> TicketService.normalizePlate vehicleNumber) cooldown True
  unless fresh $ throwError $ HitsLimitError cooldown

list ::
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id DTP.TicketPlace) ->
  Maybe DARS.AlertRequestStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe (Id DTS.TicketService) ->
  Maybe Text ->
  Maybe VehicleViolationType ->
  Maybe Int ->
  Maybe Int ->
  Flow [API.ParkingViolation]
list cityId mbPlaceId mbStatus mbFrom mbTo mbServiceId mbVehicleNumber mbType mbLimit mbOffset = do
  let limit = max 1 . min 100 $ fromMaybe 50 mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
      plate = mfilter (not . T.null) $ TicketService.normalizePlate <$> mbVehicleNumber
      -- shortcut: zone and type live in request_data (text), so with those filters the matching rows are paged in memory; add columns if volumes grow.
      inMemory = isJust mbServiceId || isJust mbType
      keep v = maybe True ((== v.serviceId) . Just) mbServiceId && maybe True (== v.violationType) mbType
  rows <- QPV.findViolations cityId.getId ((.getId) <$> mbPlaceId) mbStatus mbFrom mbTo plate (guard (not inMemory) $> limit) (guard (not inMemory) $> offset)
  let views = mapMaybe toView rows
  withTowings $ if inMemory then take limit . drop offset $ filter keep views else views

getOfPlace :: DTP.TicketPlace -> Id DDA.DashboardAlert -> Flow DDA.DashboardAlert
getOfPlace place violationId = do
  alert <- QDA.findByPrimaryKey violationId >>= fromMaybeM (InvalidRequest "Violation not found")
  unless (alert.requesteeId.getId == place.id.getId && alert.requestType == DART.VehicleViolationAlert) $ throwError $ InvalidRequest "Violation not found"
  pure alert

-- | Approve (ACCEPTED) or reject (REJECTED, with a reason) a violation still awaiting approval.
decide :: DTP.TicketPlace -> Id DDA.DashboardAlert -> DARS.AlertRequestStatus -> Maybe Text -> Flow ()
decide place violationId status reason =
  Redis.whenWithLockRedisAndReturnValue
    ("ParkingViolationDecide:" <> violationId.getId)
    10
    ( do
        alert <- getOfPlace place violationId
        unless (alert.status == DARS.AWAITING_APPROVAL) $ throwError $ InvalidRequest "This violation is already decided"
        QDA.updateStatusWithReason status reason alert.id
        when (status == DARS.ACCEPTED) $ notifyStep alert RiderPush_Parking_FineApproved
    )
    >>= either (const $ throwError $ InvalidRequest "This violation is being decided") pure

-- | A warning only notifies, so it needs no approval; a fine (clamping, towing) waits for one.
initialStatus :: VehicleViolationType -> DARS.AlertRequestStatus
initialStatus Warning = DARS.ACCEPTED
initialStatus _ = DARS.AWAITING_APPROVAL

mediaDomain :: Text
mediaDomain = "parking-violation"

mediaOfPlace :: Id DTP.TicketPlace -> Text -> Bool
mediaOfPlace placeId path = (mediaDomain <> "/" <> placeId.getId <> "/") `T.isInfixOf` path && not (".." `T.isInfixOf` path)

uploadMedia :: DM.Merchant -> DTP.TicketPlace -> IssueCommon.IssueMediaUploadReq -> Flow IssueCommon.IssueMediaUploadRes
uploadMedia merchant place req = do
  (mbUploaded, _) <- IssueAction.mediaUploadToS3WithFallback merchant.mediaFileSizeUpperLimit merchant.mediaFileUrlPattern req mediaDomain place.id.getId
  mbUploaded & fromMaybeM (InvalidRequest "Photo upload failed")

-- | Base64 content of the violation's photos, uploaded for this place; a photo that can't be read is left out.
fetchPhotos :: Id DTP.TicketPlace -> [Id DMF.MediaFile] -> Flow [Text]
fetchPhotos placeId mediaIds = fmap catMaybes . forM mediaIds $ \mediaId -> do
  mbPath <- (>>= (.s3FilePath)) <$> QMediaFile.findById mediaId
  case mfilter (mediaOfPlace placeId) mbPath of
    Nothing -> pure Nothing
    Just path ->
      withTryCatch "ParkingViolation:fetchPhoto" (S3.get (T.unpack path))
        >>= either (\err -> logError ("Parking violation photo " <> mediaId.getId <> ": " <> show err) $> Nothing) (pure . Just)

toView :: DDA.DashboardAlert -> Maybe API.ParkingViolation
toView alert = case alert.requestData of
  DARD.VehicleViolation d ->
    Just
      API.ParkingViolation
        { id = alert.id,
          placeId = Id alert.requesteeId.getId,
          serviceId = Id <$> d.ticketServiceId,
          vehicleNumber = fromMaybe "" alert.entityId,
          violationType = d.violationType,
          vehicleType = d.vehicleType,
          fineAmount = d.fineAmount,
          currency = d.currency,
          mediaFileIds = Id <$> d.mediaFileIds,
          photos = Nothing,
          location = d.location,
          source = d.source,
          stayPaid = d.stayPaid,
          paidBookingServiceId = Id <$> d.ticketBookingServiceId,
          status = alert.status,
          reason = alert.reason,
          reportedBy = alert.requestorId.getId,
          reporterType = alert.requestorType,
          createdAt = alert.createdAt,
          updatedAt = alert.updatedAt,
          recovery = Nothing -- filled in by withTowings
        }
  _ -> Nothing

-- | Fills in the towing or clamping each approved fine became, with one query for all of them.
withTowings :: [API.ParkingViolation] -> Flow [API.ParkingViolation]
withTowings views = do
  let recoveryViolationIds = [view.id.getId | view <- views, view.violationType `elem` [Towing, Clamping]]
  recoveries <- if null recoveryViolationIds then pure [] else QVRE.findBySources DVR.ViolationRequest recoveryViolationIds
  pure [(view :: API.ParkingViolation) {API.recovery = toSummary <$> find (\r -> r.sourceId == view.id.getId) recoveries} | view <- views]

toSummary :: DVR.VehicleRecovery -> API.RecoverySummary
toSummary recovery =
  API.RecoverySummary
    { id = recovery.id,
      recoveryType = recovery.recoveryType,
      vehicleNumber = recovery.vehicleNumber,
      vehicleType = recovery.vehicleType,
      status = recovery.status,
      agencyId = recovery.agencyId,
      agentId = recovery.agentId,
      truckRegistration = recovery.truckRegistration,
      destinationName = recovery.destinationName,
      totalFee = recovery.totalFee,
      paymentStatus = recovery.paymentStatus,
      createdAt = recovery.createdAt,
      deliveredAt = recovery.deliveredAt,
      updatedAt = recovery.updatedAt,
      paidAt = recovery.paidAt,
      closedAt = recovery.closedAt,
      ticketPlaceId = recovery.ticketPlaceId,
      placeName = Nothing
    }

withTowing :: API.ParkingViolation -> Flow API.ParkingViolation
withTowing view = fromMaybe view . listToMaybe <$> withTowings [view]

-- | A violation the rider may see, and the recovery made once a fine was approved.
data RiderViolation = RiderViolation
  { alert :: DDA.DashboardAlert,
    violation :: DARD.VehicleViolationData,
    recovery :: Maybe DVR.VehicleRecovery
  }

-- | The plates of the rider's latest 50 paid parking bookings in any city (extensions included): one query for the bookings, one for their services.
riderPlates :: DP.Person -> Flow [Text]
riderPlates person = do
  bookings :: [DTB.TicketBooking] <- QTBE.findBookedByPersonId 50 person.id
  rows <- if null bookings then pure [] else QTBSE.findAllByBookingIds (map (.id) bookings)
  pure . L.nub $
    [ plate
      | row <- rows,
        row.status `elem` [DTBS.Confirmed, DTBS.Verified],
        Just raw <- [row.vehicleNumber],
        let plate = TicketService.normalizePlate raw,
        not (T.null plate)
    ]

-- | A fine (clamping, towing) that awaits approval, was approved or was rejected, or an approved warning; any other violation is not shown.
shown :: DARD.VehicleViolationData -> DARS.AlertRequestStatus -> Bool
shown d status = case d.violationType of
  Warning -> status == DARS.ACCEPTED
  _ -> status `elem` [DARS.AWAITING_APPROVAL, DARS.ACCEPTED, DARS.REJECTED]

-- | The violation data, when the violation is one the rider may see: of a plate of theirs.
visibleTo :: [Text] -> DDA.DashboardAlert -> Maybe DARD.VehicleViolationData
visibleTo plates alert = case alert.requestData of
  DARD.VehicleViolation d
    | shown d alert.status,
      Just plate <- alert.entityId,
      plate `elem` plates ->
      Just d
  _ -> Nothing

withRecoveries :: [(DDA.DashboardAlert, DARD.VehicleViolationData)] -> Flow [RiderViolation]
withRecoveries entries = do
  let approved = [alert.id.getId | (alert, d) <- entries, alert.status == DARS.ACCEPTED, d.violationType /= Warning]
  recoveries <- if null approved then pure [] else QVRE.findBySources DVR.ViolationRequest approved
  pure [RiderViolation {alert = alert, violation = d, recovery = find (\recovery -> recovery.sourceId == alert.id.getId) recoveries} | (alert, d) <- entries]

-- | A page of the rider's violations, newest first: those of a plate on their paid parking bookings.
violationsOfRider :: DP.Person -> Int -> Int -> Flow [RiderViolation]
violationsOfRider person limit offset = do
  plates <- riderPlates person
  alerts <- QPV.findApprovedByPlates plates limit offset
  withRecoveries [(alert, d) | alert <- alerts, Just d <- [visibleTo plates alert]]

-- | One violation by its id; "not found" for a violation that is not the rider's, so the route reveals nothing about other vehicles.
violationOfRider :: DP.Person -> Text -> Flow RiderViolation
violationOfRider person violationId = do
  let notFound = InvalidRequest "Violation not found"
  plates <- riderPlates person
  alert <- QDA.findByPrimaryKey (Id violationId) >>= fromMaybeM notFound
  d <- visibleTo plates alert & fromMaybeM notFound
  withRecoveries [(alert, d)] >>= maybe (throwError notFound) pure . listToMaybe
