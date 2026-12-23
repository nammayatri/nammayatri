-- | Marshal duties are approval_request rows: requestType ParkingDutyAlert, requestee = the parking place, entity = the marshal
-- (dashboard person id), requestor = the manager who allocated it; status TRIGGERED = on the roster, REVOKED = leave.
-- Attendance is the check-in and check-out in requestData, so Present, Late and Not filled are read off the row, never stored.
module SharedLogic.ParkingDuty
  ( create,
    options,
    list,
    update,
    checkIn,
    checkOut,
    assignZones,
    attendanceOf,
  )
where

import qualified API.Types.Dashboard.AppManagement.Tickets as API
import "lib-dashboard" Dashboard.Common ()
import qualified DashboardAlert.Domain.Types.DashboardAlert as DDA
import qualified DashboardAlert.Storage.Queries.DashboardAlert as QDA
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import qualified Data.Text as T
import qualified Domain.Types.Alert.AlertEntityType as DAET
import qualified Domain.Types.Alert.AlertRequestData as DARD
import qualified Domain.Types.Alert.AlertRequestStatus as DARS
import qualified Domain.Types.Alert.AlertRequestType as DART
import qualified "lib-dashboard" Domain.Types.Merchant as DDashMerchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified "lib-dashboard" Domain.Types.ParkingRole as PR
import qualified "lib-dashboard" Domain.Types.Person as DDashPerson
import qualified "lib-dashboard" Domain.Types.ResourceScope as DRS
import qualified "lib-dashboard" Domain.Types.Role as DDashRole
import qualified Domain.Types.TicketPlace as DTP
import qualified Domain.Types.TicketService as DTS
import Environment
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.Queries.MediaFile as QMediaFile
import Kernel.Beam.Functions (runInDashboardDb)
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.ParkingViolation as PV
import Storage.Beam.DashboardAlert ()
import Storage.Beam.IssueManagement ()
import "lib-dashboard" Storage.Beam.SchemaInstances ()
import qualified "lib-dashboard" Storage.Queries.Merchant as QDashboardMerchant
import qualified "lib-dashboard" Storage.Queries.MerchantAccess as QDashboardAccess
import qualified Storage.Queries.ParkingDuty as QPD
import qualified "lib-dashboard" Storage.Queries.Person as QDashboardPerson
import qualified "lib-dashboard" Storage.Queries.PersonResourceAccess as QPersonResourceAccess
import qualified "lib-dashboard" Storage.Queries.Role as QDashboardRole
import qualified Storage.Queries.TicketService as QTicketService
import System.Random (randomRIO)

day :: NominalDiffTime
day = 86400

-- | A shift is allocated at most this far ahead of the allocation and at most a day after its start; 'dutiesIn' leans on it to
-- bound its created-at window.
daysAhead :: NominalDiffTime
daysAhead = 31 * day

-- shortcut: one grace for every city, move it to parking_config when a city wants its own
lateGrace :: NominalDiffTime
lateGrace = 15 * 60

earlyCheckIn :: NominalDiffTime
earlyCheckIn = 60 * 60

data Marshal = Marshal {marshalId :: Text, name :: Text, phone :: Maybe Text}

-- | Leave wins; then a check-in after the grace is Late, before it Present; no check-in past the grace is Not filled.
attendanceOf :: UTCTime -> DARS.AlertRequestStatus -> DARD.ParkingDutyData -> API.ParkingDutyAttendance
attendanceOf now status duty
  | status == DARS.REVOKED = API.Leave
  | Just inAt <- duty.checkInAt = if inAt > lateBy then API.Late else API.Present
  | now > lateBy = API.NotFilled
  | otherwise = API.Upcoming
  where
    lateBy = addUTCTime lateGrace duty.shiftStart

-- | Marshals named with a zone keep it; each of the others goes to the zone with the fewest marshals so far, the first of the
-- (shuffled) zones on a tie, so a roster without zones is spread evenly and at random.
assignZones :: Eq zone => [zone] -> [(marshal, Maybe zone)] -> [(marshal, zone)]
assignZones zones picks = reverse . snd $ foldl' step (initial, []) picks
  where
    initial = [(z, length [() | (_, Just picked) <- picks, picked == z]) | z <- zones]
    step (counts, acc) (m, Just z) = (counts, (m, z) : acc)
    step (counts, acc) (m, Nothing) = case counts of
      [] -> (counts, acc)
      _ ->
        let z = fst (L.minimumBy (comparing snd) counts)
         in ([(z', if z' == z then n + 1 else n) | (z', n) <- counts], (m, z) : acc)

shuffle :: [a] -> Flow [a]
shuffle xs = do
  keys <- forM xs (const $ liftIO (randomRIO (0 :: Double, 1)))
  pure (map snd (L.sortOn fst (zip keys xs)))

checkShift :: UTCTime -> UTCTime -> UTCTime -> Flow ()
checkShift allocatedAt start end = do
  unless (end > start) $ throwError $ InvalidRequest "shiftEnd must be after shiftStart"
  when (diffUTCTime end start > day) $ throwError $ InvalidRequest "A shift is at most 24 hours"
  when (start < addUTCTime (negate day) allocatedAt) $ throwError $ InvalidRequest "A shift can start at most a day in the past"
  when (start > addUTCTime daysAhead allocatedAt) $ throwError $ InvalidRequest "A shift can be allocated at most 31 days ahead"

zonesOf :: DTP.TicketPlace -> Flow [DTS.TicketService]
zonesOf place = filter ((== DTS.TimeWindow) . (.bookingMode)) <$> QTicketService.getTicketServicesByPlaceId place.id.getId

-- | Duties of the place, optionally of one marshal, whose shift overlaps [from, to).
dutiesIn :: DTP.TicketPlace -> Maybe Text -> UTCTime -> UTCTime -> Flow [(DDA.DashboardAlert, DARD.ParkingDutyData)]
dutiesIn place mbMarshal from to = do
  alerts <- QPD.findDutiesOfPlace place.id.getId mbMarshal (addUTCTime (negate (daysAhead + day)) from) (addUTCTime day to)
  pure [(alert, duty) | alert <- alerts, DARD.ParkingDuty duty <- [alert.requestData], duty.shiftStart < to, duty.shiftEnd > from]

-- | Refuses when one of the marshals already has a rostered duty in this place overlapping the shift (other than `except`).
checkFree :: DTP.TicketPlace -> [Text] -> UTCTime -> UTCTime -> Maybe (Id DDA.DashboardAlert) -> Flow ()
checkFree place marshalIds start end except = do
  rows <- dutiesIn place Nothing start end
  let busy = L.nub [m | (alert, _) <- rows, alert.status == DARS.TRIGGERED, Just alert.id /= except, Just m <- [alert.entityId], m `elem` marshalIds]
  unless (null busy) $ throwError $ InvalidRequest ("Already on duty in an overlapping shift: " <> T.intercalate ", " busy)

toMarshal :: DDashPerson.Person -> Flow Marshal
toMarshal person = do
  phone <- decrypt person.mobileNumber
  pure
    Marshal
      { marshalId = person.id.getId,
        name = T.strip (person.firstName <> " " <> person.lastName),
        phone = Just (T.strip (person.mobileCountryCode <> " " <> phone))
      }

-- | The PARKING_MARSHAL logins with access to the city whose cluster grants cover the place (no grant = every cluster, as the
-- dashboard reads it).
marshalsOfPlace :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> Flow [Marshal]
marshalsOfPlace city place = do
  people <- runInDashboardDb $ do
    mbMerchant <- QDashboardMerchant.findByShortId (ShortId city.merchantShortId.getShortId)
    mbRole <- QDashboardRole.findByName (PR.roleName PR.Marshal)
    case (mbMerchant, mbRole) of
      (Just (merchant :: DDashMerchant.Merchant), Just (role :: DDashRole.Role)) -> do
        candidates <- QDashboardPerson.findAllByRole role.id
        flip filterM candidates $ \(person :: DDashPerson.Person) -> do
          hasCity <- isJust <$> QDashboardAccess.findByPersonIdAndMerchantIdAndCity person.id merchant.id city.city
          granted <- QPersonResourceAccess.findResourceIds person.id merchant.id city.city DRS.TICKET_PLACE
          pure $ hasCity && (null granted || any (`elem` granted) [place.id.getId, "*"])
      _ -> pure []
  mapM toMarshal people

marshalsByIds :: [Text] -> Flow (M.Map Text Marshal)
marshalsByIds ids = do
  people <- runInDashboardDb $ catMaybes <$> mapM (QDashboardPerson.findById . Id) (L.nub ids)
  M.fromList . map (\m -> (m.marshalId, m)) <$> mapM toMarshal people

isMarshal :: Text -> Flow Bool
isMarshal personId = runInDashboardDb $ do
  mbPerson <- QDashboardPerson.findById (Id personId)
  mbRole <- maybe (pure Nothing) (\(person :: DDashPerson.Person) -> QDashboardRole.findById person.roleId) mbPerson
  pure $ (PR.parkingRoleOf . (\(role :: DDashRole.Role) -> role.name) =<< mbRole) == Just PR.Marshal

views :: DTP.TicketPlace -> [(DDA.DashboardAlert, DARD.ParkingDutyData)] -> Flow [API.ParkingDuty]
views place rows = do
  now <- getCurrentTime
  zoneNames <- M.fromList . map (\s -> (s.id.getId, s.service)) <$> QTicketService.getTicketServicesByPlaceId place.id.getId
  marshals <- marshalsByIds (mapMaybe ((.entityId) . fst) rows)
  pure
    [ API.ParkingDuty
        { id = alert.id,
          placeId = place.id,
          serviceId = Id duty.ticketServiceId,
          zoneName = M.findWithDefault "" duty.ticketServiceId zoneNames,
          marshalId = marshalId,
          marshalName = (.name) <$> marshal,
          marshalPhone = marshal >>= (.phone),
          shiftStart = duty.shiftStart,
          shiftEnd = duty.shiftEnd,
          attendance = attendanceOf now alert.status duty,
          checkInAt = duty.checkInAt,
          checkInLocation = duty.checkInLocation,
          checkInMediaFileId = Id <$> duty.checkInMediaFileId,
          checkOutAt = duty.checkOutAt,
          assignedBy = alert.requestorId.getId,
          createdAt = alert.createdAt
        }
      | (alert, duty) <- L.sortOn (\(_, d) -> d.shiftStart) rows,
        let marshalId = fromMaybe "" alert.entityId
            marshal = M.lookup marshalId marshals
    ]

viewOne :: DTP.TicketPlace -> (DDA.DashboardAlert, DARD.ParkingDutyData) -> Flow API.ParkingDuty
viewOne place row = views place [row] >>= fromMaybeM (InternalError "Parking duty view") . listToMaybe

getOfPlace :: DTP.TicketPlace -> Id DDA.DashboardAlert -> Flow (DDA.DashboardAlert, DARD.ParkingDutyData)
getOfPlace place dutyId = do
  alert <- QDA.findByPrimaryKey dutyId >>= fromMaybeM (InvalidRequest "Duty not found")
  case alert.requestData of
    DARD.ParkingDuty duty | alert.requesteeId.getId == place.id.getId && alert.requestType == DART.ParkingDutyAlert -> pure (alert, duty)
    _ -> throwError $ InvalidRequest "Duty not found"

ownDuty :: DTP.TicketPlace -> Text -> Id DDA.DashboardAlert -> Flow (DDA.DashboardAlert, DARD.ParkingDutyData)
ownDuty place requestorId dutyId = do
  row@(alert, _) <- getOfPlace place dutyId
  unless (alert.entityId == Just requestorId) $ throwError $ InvalidRequest "Duty not found"
  pure row

-- | Check-in and the manager's edits both rewrite requestData, so they take turns.
withDutyLock :: Id DDA.DashboardAlert -> Flow a -> Flow a
withDutyLock dutyId = Redis.withWaitAndLockRedis ("ParkingDuty:Lock:" <> dutyId.getId) 10 5000

save :: DTP.TicketPlace -> DDA.DashboardAlert -> DARD.ParkingDutyData -> Flow API.ParkingDuty
save place alert duty = do
  now <- getCurrentTime
  let updated = alert {DDA.requestData = DARD.ParkingDuty duty, DDA.updatedAt = now}
  QDA.updateByPrimaryKey updated
  viewOne place (updated, duty)

create :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> Text -> API.ParkingDutyCreateReq -> Flow [API.ParkingDuty]
create city place requestorId req = do
  unless (place.placeType == DTP.Parking) $ throwError $ InvalidRequest "Duties are allocated only at parking places"
  now <- getCurrentTime
  checkShift now req.shiftStart req.shiftEnd
  let ids = map (.marshalId) req.marshals
  when (null ids) $ throwError $ InvalidRequest "marshals is required"
  unless (L.nub ids == ids) $ throwError $ InvalidRequest "A marshal is listed twice"
  zones <- zonesOf place
  when (null zones) $ throwError $ InvalidRequest "This place has no zones"
  forM_ (mapMaybe (.serviceId) req.marshals) $ \sid ->
    unless (sid `elem` map (.id) zones) $ throwError $ InvalidRequest "Zone not found in this place"
  marshals <- M.fromList . map (\m -> (m.marshalId, m)) <$> marshalsOfPlace city place
  forM_ ids $ \mid -> unless (M.member mid marshals) $ throwError $ InvalidRequest ("Not a marshal of this place: " <> mid)
  checkFree place ids req.shiftStart req.shiftEnd Nothing
  shuffled <- shuffle (map (.id) zones)
  let zoneName zid = maybe "" (.service) (find ((== zid) . (.id)) zones)
  rows <- forM (assignZones shuffled [(a.marshalId, a.serviceId) | a <- req.marshals]) $ \(mid, zoneId) -> do
    alertId <- generateGUID
    let duty =
          DARD.ParkingDutyData
            { ticketServiceId = zoneId.getId,
              shiftStart = req.shiftStart,
              shiftEnd = req.shiftEnd,
              checkInAt = Nothing,
              checkInLocation = Nothing,
              checkInMediaFileId = Nothing,
              checkOutAt = Nothing,
              checkOutLocation = Nothing
            }
    pure
      ( DDA.DashboardAlert
          { id = alertId,
            requestorId = Id requestorId,
            requestorType = DDA.StaffGenerated,
            requesteeId = Id place.id.getId,
            requesteeType = DDA.TicketPlace,
            requestType = DART.ParkingDutyAlert,
            requestData = DARD.ParkingDuty duty,
            entityId = Just mid,
            entityType = Just DAET.ParkingMarshalEntity,
            title = maybe mid (.name) (M.lookup mid marshals) <> " · " <> zoneName zoneId,
            body = place.name,
            status = DARS.TRIGGERED,
            reason = Nothing,
            createdAt = now,
            updatedAt = now,
            merchantId = cast city.merchantId,
            merchantOperatingCityId = cast city.id
          },
        duty
      )
  QDA.createMany (map fst rows)
  views place rows

-- | Who and where duties can go: the place's marshals by name, and its zones.
options :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> Flow API.ParkingDutyOptions
options city place = do
  marshals <- marshalsOfPlace city place
  zones <- zonesOf place
  pure
    API.ParkingDutyOptions
      { marshals = [API.ParkingDutyMarshal {id = m.marshalId, name = m.name, phone = m.phone} | m <- L.sortOn (T.toLower . (.name)) marshals],
        zones = [API.ParkingDutyZone {id = z.id, name = z.service} | z <- zones]
      }

list :: DTP.TicketPlace -> Text -> UTCTime -> UTCTime -> Flow [API.ParkingDuty]
list place requestorId from to = do
  when (to <= from || diffUTCTime to from > daysAhead) $ throwError $ InvalidRequest "to must be after from, at most 31 days later"
  marshal <- isMarshal requestorId
  dutiesIn place (if marshal then Just requestorId else Nothing) from to >>= views place

update :: DTP.TicketPlace -> Id DDA.DashboardAlert -> API.ParkingDutyUpdateReq -> Flow API.ParkingDuty
update place dutyId req = withDutyLock dutyId $ do
  (alert, duty) <- getOfPlace place dutyId
  when (isJust duty.checkInAt) $ throwError $ InvalidRequest "The marshal has checked in; this duty can't be changed"
  zones <- zonesOf place
  forM_ req.serviceId $ \sid -> unless (sid `elem` map (.id) zones) $ throwError $ InvalidRequest "Zone not found in this place"
  let start = fromMaybe duty.shiftStart req.shiftStart
      end = fromMaybe duty.shiftEnd req.shiftEnd
      (status, reason) = case req.leave of
        Just True -> (DARS.REVOKED, Just "Leave")
        Just False -> (DARS.TRIGGERED, Nothing)
        Nothing -> (alert.status, alert.reason)
  checkShift alert.createdAt start end
  when (status == DARS.TRIGGERED) $ forM_ alert.entityId $ \mid -> checkFree place [mid] start end (Just alert.id)
  save place alert {DDA.status = status, DDA.reason = reason} duty {DARD.ticketServiceId = maybe duty.ticketServiceId (.getId) req.serviceId, DARD.shiftStart = start, DARD.shiftEnd = end}

checkIn :: DTP.TicketPlace -> Text -> Id DDA.DashboardAlert -> API.ParkingDutyCheckInReq -> Flow API.ParkingDuty
checkIn place requestorId dutyId req = withDutyLock dutyId $ do
  (alert, duty) <- ownDuty place requestorId dutyId
  unless (alert.status == DARS.TRIGGERED) $ throwError $ InvalidRequest "This duty is marked as leave"
  when (isJust duty.checkInAt) $ throwError $ InvalidRequest "Already checked in"
  now <- getCurrentTime
  when (now < addUTCTime (negate earlyCheckIn) duty.shiftStart) $ throwError $ InvalidRequest "Check-in opens an hour before the shift"
  when (now >= duty.shiftEnd) $ throwError $ InvalidRequest "This shift is over"
  (mediaFile :: DMF.MediaFile) <- QMediaFile.findById req.mediaFileId >>= fromMaybeM (InvalidRequest "Photo not found")
  unless (maybe False (PV.mediaOfPlace place.id) mediaFile.s3FilePath) $ throwError $ InvalidRequest "Photo not found"
  save place alert duty {DARD.checkInAt = Just now, DARD.checkInLocation = req.location, DARD.checkInMediaFileId = Just req.mediaFileId.getId}

checkOut :: DTP.TicketPlace -> Text -> Id DDA.DashboardAlert -> API.ParkingDutyCheckOutReq -> Flow API.ParkingDuty
checkOut place requestorId dutyId req = withDutyLock dutyId $ do
  (alert, duty) <- ownDuty place requestorId dutyId
  when (isNothing duty.checkInAt) $ throwError $ InvalidRequest "Check in first"
  when (isJust duty.checkOutAt) $ throwError $ InvalidRequest "Already checked out"
  now <- getCurrentTime
  save place alert duty {DARD.checkOutAt = Just now, DARD.checkOutLocation = req.location}
