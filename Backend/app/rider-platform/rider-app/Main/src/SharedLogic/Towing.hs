-- | Parking towing is a vehicle_recovery row (recoveryType Towing). It is created when a Towing violation is approved and moves
-- Requested -> Accepted -> Assigned -> EnRoute -> OnSite -> InTransit -> Delivered -> Closed, or to Cancelled before the vehicle is on site.
-- A clamping is a row of recoveryType Clamping, created when a Clamping violation is approved: Requested -> Clamped (a marshal, with a
-- Clamp photo) -> Closed (unclamped once the fine is paid or waived), or Cancelled before it is clamped. Its fee is the fine alone.
-- The agency is chosen when the towing is created (the first agency that holds the cluster) or by the city manager, accepts it, and then
-- gives it to one of its agents.
-- Towing and clamping have their own routes and capabilities (parking_towing.*, parking_clamping.*); an agency or agent sees only its towings.
module SharedLogic.Towing
  ( createFromViolation,
    isTowingViolation,
    recoveryTypeOf,
    checkReady,
    getOfPlace,
    list,
    detail,
    accept,
    assignAgency,
    agencies,
    checkVisible,
    assign,
    cancel,
    pay,
    payByRider,
    isPayable,
    amountDue,
    stageOfRecovery,
    isOpenStage,
    recoveryFeeLines,
    recoveryStepsOf,
    settlePayment,
    release,
    waive,
    field,
    toSummary,
  )
where

import qualified API.Types.Dashboard.AppManagement.Tickets as API
import qualified "this" API.Types.UI.ParkingBooking as RiderAPI
import qualified "this" API.Types.UI.TicketService as TicketAPI
import qualified AWS.S3 as S3
import Control.Applicative ((<|>))
import qualified Dashboard.Common as Common
import qualified DashboardAlert.Domain.Types.DashboardAlert as DDA
import qualified DashboardAlert.Storage.Queries.DashboardAlert as QDA
import qualified Data.List as L
import qualified Data.Text as T
import Data.Time (nominalDay)
import qualified Data.Time as DT
import qualified Domain.Action.UI.TicketService as TicketService
import qualified Domain.Types.Alert.AlertRequestData as DARD
import qualified Domain.Types.Alert.VehicleViolation as DVV
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RiderConfig as DRC
import qualified "this" Domain.Types.TicketBooking as DTTB
import qualified Domain.Types.TicketPlace as DTP
import Domain.Types.TranslationKey (translatedTextWithFallback)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import Environment
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.Queries.MediaFile as QMediaFile
import Kernel.External.Encryption
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.Payment.Interface.Types as Payment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import qualified SharedLogic.ParkingViolation as PV
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.TowingAgency as TA
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.DashboardAlert ()
import Storage.Beam.IssueManagement ()
import Storage.Beam.Payment ()
import Storage.Beam.VehicleRecovery ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.TicketPlace as QTP
import qualified Storage.Queries.VehicleRecoveryExtra as QVRE
import Tools.Error
import qualified Tools.Payment as Payment
import qualified VehicleRecovery.Domain.Types.VehicleRecovery as DVR
import qualified VehicleRecovery.Storage.Queries.VehicleRecovery as QVR

cityParkingConfig :: DTP.TicketPlace -> Flow (Maybe DRC.ParkingConfig)
cityParkingConfig place =
  (\(config :: DRC.RiderConfig) -> config.parkingConfig) <$> (getConfig (RiderConfigDimensions {merchantOperatingCityId = place.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist place.merchantOperatingCityId.getId))

-- | rider_config.parkingConfig.towingFee and .storageFeePerDay, 500 and 100 when the city has not set them.
towingFees :: DTP.TicketPlace -> Flow (HighPrecMoney, HighPrecMoney)
towingFees place = do
  parkingConfig <- cityParkingConfig place
  pure (fromMaybe 500 (parkingConfig >>= (.towingFee)), fromMaybe 100 (parkingConfig >>= (.storageFeePerDay)))

-- | Whether the violation is one that gets a towing.
isTowingViolation :: DDA.DashboardAlert -> Bool
isTowingViolation alert = recoveryTypeOf alert == Just DVR.Towing

-- | The recovery an approved violation gets: a towing or a clamping; Nothing for a warning.
recoveryTypeOf :: DDA.DashboardAlert -> Maybe DVR.RecoveryType
recoveryTypeOf alert = case alert.requestData of
  DARD.VehicleViolation violation -> case violation.violationType of
    DVV.Towing -> Just DVR.Towing
    DVV.Clamping -> Just DVR.Clamping
    DVV.Warning -> Nothing
  _ -> Nothing

-- | The status in which a recovery's fee is due, and the vehicle can be released once it is settled.
feeDueStatus :: DVR.RecoveryType -> DVR.RecoveryStatus
feeDueStatus DVR.Clamping = DVR.Clamped
feeDueStatus _ = DVR.Delivered

-- | For a Towing violation, reads what its towing needs (the city's fees), so that an approval fails before the violation is marked
-- approved and not after, which would leave it approved with no towing.
checkReady :: DTP.TicketPlace -> DDA.DashboardAlert -> Flow ()
checkReady place alert = when (isTowingViolation alert) $ void (towingFees place)

towingCreateLockKey :: Text -> Text
towingCreateLockKey violationId = "Towing:create:violationId-" <> violationId

-- | Creates the towing or clamping of an approved violation, once: a violation that already has one is left alone. One request at a time
-- per violation, so that two approvals at the same moment do not both find none and both create one.
createFromViolation :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> DDA.DashboardAlert -> Flow ()
createFromViolation city place alert = case (alert.requestData, recoveryTypeOf alert) of
  (DARD.VehicleViolation violation, Just recoveryType) -> Redis.whenWithLockRedis (towingCreateLockKey alert.id.getId) 10 $ do
    mbExisting <- QVRE.findBySource DVR.ViolationRequest alert.id.getId
    when (isNothing mbExisting) $ do
      -- A clamping charges the fine alone and has no agency.
      (towingFee, storageFeePerDay) <- if recoveryType == DVR.Towing then towingFees place else pure (0, 0)
      -- The first agency that holds the cluster; Nothing when none does, and then the city manager chooses one.
      mbAgencyId <- if recoveryType == DVR.Towing then TA.agencyForPlace city place else pure Nothing
      recoveryId <- generateGUID
      now <- getCurrentTime
      QVR.create
        DVR.VehicleRecovery
          { id = recoveryId,
            recoveryType = recoveryType,
            sourceType = DVR.ViolationRequest,
            sourceId = alert.id.getId,
            ticketPlaceId = Just place.id.getId,
            vehicleNumber = fromMaybe "" alert.entityId,
            vehicleType = violation.vehicleType,
            pickupLat = (.lat) <$> violation.location,
            pickupLon = (.lon) <$> violation.location,
            destinationName = Nothing,
            destinationLat = Nothing,
            destinationLon = Nothing,
            status = DVR.Requested,
            agencyId = mbAgencyId,
            acceptedAt = Nothing,
            assignedBy = Nothing,
            agentId = Nothing,
            truckRegistration = Nothing,
            assignedAt = Nothing,
            deliveredAt = Nothing,
            closedAt = Nothing,
            cancelledAt = Nothing,
            cancelReason = Nothing,
            towingFee = towingFee,
            storageFeePerDay = storageFeePerDay,
            parkingFine = violation.fineAmount,
            totalFee = towingFee + violation.fineAmount,
            paymentStatus = DVR.Unpaid,
            paymentOrderId = Nothing,
            cashReceivedBy = Nothing,
            cashReceivedAt = Nothing,
            paidAt = Nothing,
            receiptNumber = Nothing,
            waivedBy = Nothing,
            waiveReason = Nothing,
            photos = [],
            releasedToName = Nothing,
            releasedToIdType = Nothing,
            releasedToRelation = Nothing,
            releasedToPhoneEncrypted = Nothing,
            releasedToPhoneHash = Nothing,
            releasedToIdNumberEncrypted = Nothing,
            releasedToIdNumberHash = Nothing,
            merchantId = alert.merchantId,
            merchantOperatingCityId = alert.merchantOperatingCityId,
            createdAt = now,
            updatedAt = now
          }
  _ -> pure ()

-- | A towing (or clamping) of this place, or "not found" for any other recovery.
getOfPlace :: DTP.TicketPlace -> Id DVR.VehicleRecovery -> Flow DVR.VehicleRecovery
getOfPlace place recoveryId = do
  let notFound = InvalidRequest "Recovery not found"
  recovery <- QVR.findByPrimaryKey recoveryId >>= fromMaybeM notFound
  unless (recovery.ticketPlaceId == Just place.id.getId) $ throwError notFound
  pure recovery

-- | Towings of one place, or of every place of the city when no place is given (the tow agent's and the agency's "all my jobs").
-- An agency lists only the towings given to it and an agent only its own, whatever is asked; any other caller may filter by agent.
-- Each row carries its place's name, since a towing role may not read places.
list :: DVR.RecoveryType -> Id DMOC.MerchantOperatingCity -> Maybe DTP.TicketPlace -> TA.TowingCaller -> Text -> Maybe DVR.RecoveryStatus -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Int -> Flow API.RecoveryListResp
list recoveryType cityId mbPlace caller requestorId mbStatus mbVehicleNumber mbAgentId mbLimit mbOffset = do
  let limit = max 1 . min 100 $ fromMaybe 50 mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
      plate = mfilter (not . T.null) $ TicketService.normalizePlate <$> mbVehicleNumber
  let (mbAgentFilter, mbAgencyFilter) = case caller of
        TA.CallerAgency -> (mbAgentId, Just requestorId)
        TA.CallerAgent -> (Just requestorId, Nothing)
        TA.CallerStaff -> (mbAgentId, Nothing)
  rows <- QVRE.findRecoveries recoveryType cityId.getId ((.id.getId) <$> mbPlace) mbStatus plate mbAgentFilter mbAgencyFilter Nothing Nothing
  let page = take limit . drop offset $ rows
  names <- case mbPlace of
    Just place -> pure [(place.id.getId, place.name)]
    Nothing -> fmap catMaybes . forM (L.nub $ mapMaybe (.ticketPlaceId) page) $ \placeId ->
      fmap (\place -> (placeId, place.name)) <$> QTP.findById (Id placeId)
  let withName recovery = (toSummary recovery) {API.placeName = recovery.ticketPlaceId >>= (`L.lookup` names)}
  pure API.RecoveryListResp {requests = map withName page, summary = Common.Summary {totalCount = length rows, count = length page}, agents = Nothing}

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
      ticketPlaceId = recovery.ticketPlaceId,
      placeName = Nothing
    }

detail :: DVR.VehicleRecovery -> Flow API.RecoveryDetail
detail recovery = do
  now <- getCurrentTime
  -- ID documents are no longer photographed (only the encrypted ID number is kept); older ReleaseId photos are not served.
  photoViews <- forM (filter ((/= "ReleaseId") . (.stage)) recovery.photos) $ \photo -> do
    mbMedia <- mediaFileOf photo.mediaFileId
    let mbPath = do
          path <- mbMedia >>= (.s3FilePath)
          placeId <- recovery.ticketPlaceId
          guard (PV.mediaOfPlace (Id placeId) path)
          pure path
    content <- maybe (pure Nothing) fetchPhoto mbPath
    pure
      API.RecoveryPhotoView
        { stage = photo.stage,
          mediaFileId = photo.mediaFileId,
          url = (.url) <$> mbMedia,
          content = content,
          caption = photo.caption,
          lat = photo.lat,
          lon = photo.lon,
          capturedBy = photo.capturedBy,
          capturedAt = photo.capturedAt
        }
  release' <- releaseView recovery
  timeline <- timelineOf recovery
  violation <- traverse PV.withTowing . (>>= PV.toView) =<< QDA.findByPrimaryKey (Id recovery.sourceId)
  let feeRunning = recovery.status == feeDueStatus recovery.recoveryType && recovery.paymentStatus == DVR.Unpaid
  pure
    API.RecoveryDetail
      { request = toSummary recovery,
        pickupLat = recovery.pickupLat,
        pickupLon = recovery.pickupLon,
        destinationLat = recovery.destinationLat,
        destinationLon = recovery.destinationLon,
        assignedBy = recovery.assignedBy,
        cancelReason = recovery.cancelReason,
        fee = if feeRunning then currentFee recovery now else storedFee recovery,
        payment =
          API.RecoveryPaymentView
            { status = recovery.paymentStatus,
              paymentOrderId = recovery.paymentOrderId,
              cashReceivedBy = recovery.cashReceivedBy,
              cashReceivedAt = recovery.cashReceivedAt,
              receiptNumber = recovery.receiptNumber,
              waivedBy = recovery.waivedBy,
              waiveReason = recovery.waiveReason
            },
        photoViews = photoViews,
        release = release',
        timeline = timeline,
        violation = violation
      }

-- | The entries of a recovery's timeline, oldest first; each label comes from a translation key, the English word being the fallback.
timelineOf :: DVR.VehicleRecovery -> Flow [API.RecoveryTimelineEntry]
timelineOf recovery = do
  let cityId = cast recovery.merchantOperatingCityId
      entry key english time = (\label -> API.RecoveryTimelineEntry {label = label, time = time}) <$> (translatedTextWithFallback english <$> CQTranslations.findTextByKey cityId Nothing key)
      photoKey photoStage = case photoStage of
        "Pickup" -> Towing_Timeline_Photo_Pickup
        "Yard" -> Towing_Timeline_Photo_Yard
        "Clamp" -> Towing_Timeline_Photo_Clamp
        "ReleaseVehicle" -> Towing_Timeline_Photo_ReleaseVehicle
        _ -> Towing_Timeline_Photo_Other
  requested <- entry Towing_Timeline_Requested "Requested" recovery.createdAt
  accepted <- forM recovery.acceptedAt $ entry Towing_Timeline_Accepted "Accepted"
  assigned <- forM recovery.assignedAt $ entry Towing_Timeline_Assigned "Assigned"
  delivered <- forM recovery.deliveredAt $ entry Towing_Timeline_Delivered "Delivered"
  closed <- forM recovery.closedAt $ entry Towing_Timeline_Closed "Closed"
  cancelled <- forM recovery.cancelledAt $ entry Towing_Timeline_Cancelled "Cancelled"
  photos <- forM recovery.photos $ \photo -> entry (photoKey photo.stage) ("Photo: " <> photo.stage) photo.capturedAt
  pure . L.sortOn (.time) $ requested : catMaybes [accepted, assigned, delivered, closed, cancelled] <> photos

releaseView :: DVR.VehicleRecovery -> Flow (Maybe API.RecoveryReleaseView)
releaseView recovery = forM recovery.releasedToName $ \name -> do
  phone <- masked recovery.releasedToPhoneEncrypted recovery.releasedToPhoneHash
  idNumber <- masked recovery.releasedToIdNumberEncrypted recovery.releasedToIdNumberHash
  pure
    API.RecoveryReleaseView
      { name = name,
        idType = recovery.releasedToIdType,
        relation = recovery.releasedToRelation,
        phone = phone,
        idNumber = idNumber
      }

encryptText :: Text -> Flow (EncryptedHashedField 'AsEncrypted Text)
encryptText = encrypt

-- | The last 4 characters of an encrypted value, for display.
masked :: Maybe Text -> Maybe DbHash -> Flow (Maybe Text)
masked (Just encryptedValue) (Just valueHash) = Just . ("****" <>) . T.takeEnd 4 <$> decrypt (EncryptedHashed (Encrypted encryptedValue) valueHash)
masked _ _ = pure Nothing

-- | Storage is charged for each started day since the vehicle was delivered, and for at least one day.
currentFee :: DVR.VehicleRecovery -> UTCTime -> API.RecoveryFeeView
currentFee recovery now =
  let days = maybe 0 (\deliveredAt -> max 1 . ceiling $ diffUTCTime now deliveredAt / nominalDay) recovery.deliveredAt
   in API.RecoveryFeeView
        { towingFee = recovery.towingFee,
          parkingFine = recovery.parkingFine,
          storageFeePerDay = recovery.storageFeePerDay,
          storageDays = Just days,
          total = recovery.towingFee + recovery.parkingFine + recovery.storageFeePerDay * fromIntegral days
        }

-- | Where a recovery stands for the rider: its status, with the payment overriding it (Paid, Waived) until the vehicle is released
-- (Closed). Nothing for a cancelled recovery, which carries no fine.
stageOfRecovery :: DVR.VehicleRecovery -> Maybe RiderAPI.ParkingViolationStage
stageOfRecovery recovery = case (recovery.status, recovery.paymentStatus) of
  (DVR.Cancelled, _) -> Nothing
  (DVR.Closed, _) -> Just RiderAPI.Closed
  (_, DVR.Paid) -> Just RiderAPI.Paid
  (_, DVR.Waived) -> Just RiderAPI.Waived
  (DVR.Clamped, _) -> Just RiderAPI.Clamped
  (DVR.Delivered, _) -> Just RiderAPI.Delivered
  (DVR.InTransit, _) -> Just RiderAPI.InTransit
  (DVR.OnSite, _) -> Just RiderAPI.OnSite
  (DVR.EnRoute, _) -> Just RiderAPI.EnRoute
  (DVR.Assigned, _) -> Just RiderAPI.Assigned
  (DVR.Accepted, _) -> Just RiderAPI.Approved
  (DVR.Requested, _) -> Just RiderAPI.Approved

-- | A violation still to be dealt with: not rejected, warned, settled or released.
isOpenStage :: RiderAPI.ParkingViolationStage -> Bool
isOpenStage stage = stage `notElem` [RiderAPI.Rejected, RiderAPI.Warned, RiderAPI.Waived, RiderAPI.Paid, RiderAPI.Closed]

-- | The parts of a recovery's fee for the rider: the fine, the towing fee, and the storage (its days while it runs). The fee runs while
-- the recovery is payable, and is what was settled afterwards.
recoveryFeeLines :: DVR.VehicleRecovery -> UTCTime -> [RiderAPI.ParkingViolationFeeLine]
recoveryFeeLines recovery now =
  let fee = if isPayable recovery then currentFee recovery now else storedFee recovery
      storage = fee.total - fee.parkingFine - fee.towingFee
   in [RiderAPI.ParkingViolationFeeLine {kind = RiderAPI.Fine, amount = fee.parkingFine, quantity = Nothing} | fee.parkingFine > 0]
        <> [RiderAPI.ParkingViolationFeeLine {kind = RiderAPI.TowingFee, amount = fee.towingFee, quantity = Nothing} | fee.towingFee > 0]
        <> [RiderAPI.ParkingViolationFeeLine {kind = RiderAPI.Storage, amount = storage, quantity = fee.storageDays} | storage > 0]

-- | The stages a recovery reached, with the time of each that the staff timed (a photo's time stands for the pickup and the clamp).
recoveryStepsOf :: DVR.VehicleRecovery -> [RiderAPI.ParkingViolationStep]
recoveryStepsOf recovery =
  [step RiderAPI.Approved recovery.createdAt]
    <> [step RiderAPI.Assigned time | Just time <- [recovery.assignedAt]]
    <> [step RiderAPI.InTransit photo.capturedAt | Just photo <- [firstPhoto "Pickup"]]
    <> [step RiderAPI.Delivered time | Just time <- [recovery.deliveredAt]]
    <> [step RiderAPI.Clamped photo.capturedAt | Just photo <- [firstPhoto "Clamp"]]
    <> [step RiderAPI.Paid time | Just time <- [recovery.paidAt <|> recovery.cashReceivedAt]]
    <> [step RiderAPI.Closed time | Just time <- [recovery.closedAt]]
  where
    step :: RiderAPI.ParkingViolationStage -> UTCTime -> RiderAPI.ParkingViolationStep
    step stage time = RiderAPI.ParkingViolationStep {stage = stage, time = time}
    firstPhoto :: Text -> Maybe DVR.RecoveryPhoto
    firstPhoto photoStage = listToMaybe . L.sortOn (.capturedAt) $ filter ((== photoStage) . (.stage)) recovery.photos

storedFee :: DVR.VehicleRecovery -> API.RecoveryFeeView
storedFee recovery =
  API.RecoveryFeeView
    { towingFee = recovery.towingFee,
      parkingFine = recovery.parkingFine,
      storageFeePerDay = recovery.storageFeePerDay,
      storageDays = Nothing,
      total = recovery.totalFee
    }

required :: Text -> Maybe Text -> Flow Text
required name = maybe (throwError $ InvalidRequest (name <> " is required")) pure . mfilter (not . T.null . T.strip)

save :: DVR.VehicleRecovery -> Flow DVR.VehicleRecovery
save recovery = QVR.updateByPrimaryKey recovery $> recovery

-- | The agency takes the towing that was given to it.
accept :: DVR.VehicleRecovery -> Text -> Flow DVR.VehicleRecovery
accept recovery requestorId = do
  unless (recovery.agencyId == Just requestorId) $ throwError $ InvalidRequest "Only the agency of this towing can accept it"
  unless (recovery.status == DVR.Requested) $ throwError $ InvalidRequest "Only a requested towing can be accepted"
  now <- getCurrentTime
  save recovery {DVR.status = DVR.Accepted, DVR.acceptedAt = Just now}

-- | The city manager gives a towing to an agency, or changes its agency, until the field work starts. A change after the first agency
-- accepted or gave it to an agent starts it over: the towing goes back to Requested, and the new agency accepts it and chooses its agent.
assignAgency :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> DVR.VehicleRecovery -> Text -> Flow DVR.VehicleRecovery
assignAgency city place recovery agencyLoginId = do
  unless (recovery.status `elem` [DVR.Requested, DVR.Accepted, DVR.Assigned]) $ throwError $ InvalidRequest "The agency can be chosen or changed only until the field work starts"
  when (recovery.agencyId == Just agencyLoginId) $ throwError $ InvalidRequest "This towing already has this agency"
  choices <- TA.agenciesOfPlace city place
  choice <- find ((== agencyLoginId) . (.agencyId)) choices & fromMaybeM (InvalidRequest "Agency not found")
  unless (choice.coversPlace || choice.unrestricted) $ throwError $ InvalidRequest "This agency is not assigned to this cluster"
  if recovery.status == DVR.Requested
    then save recovery {DVR.agencyId = Just agencyLoginId}
    else
      save
        recovery
          { DVR.agencyId = Just agencyLoginId,
            DVR.status = DVR.Requested,
            DVR.acceptedAt = Nothing,
            DVR.assignedAt = Nothing,
            DVR.assignedBy = Nothing,
            DVR.agentId = Nothing,
            DVR.truckRegistration = Nothing,
            DVR.destinationName = Nothing,
            DVR.destinationLat = Nothing,
            DVR.destinationLon = Nothing
          }

-- | The agencies the city manager can choose from for a towing of this place.
agencies :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> Flow API.RecoveryAgenciesResp
agencies city place = do
  choices <- TA.agenciesOfPlace city place
  pure
    API.RecoveryAgenciesResp
      { agencies = [API.RecoveryAgencyView {id = choice.agencyId, name = choice.agencyName, coversPlace = choice.coversPlace, unrestricted = choice.unrestricted} | choice <- choices]
      }

-- | An agency sees and works only the towings given to it, an agent only its own; any other caller is not narrowed.
checkVisible :: TA.TowingCaller -> Text -> DVR.VehicleRecovery -> Flow ()
checkVisible caller requestorId recovery = do
  let visible = case caller of
        TA.CallerAgency -> recovery.agencyId == Just requestorId
        TA.CallerAgent -> recovery.agentId == Just requestorId
        TA.CallerStaff -> True
  unless visible $ throwError $ InvalidRequest "Towing not found"

-- | Hands an accepted towing to one of the agency's agents, with the truck and the yard it goes to. The agent can be changed until the
-- first field step.
assign :: DVR.VehicleRecovery -> Text -> API.RecoveryManageReq -> Flow DVR.VehicleRecovery
assign recovery requestorId req = do
  unless (recovery.agencyId == Just requestorId) $ throwError $ InvalidRequest "Only the agency of this towing can assign its agent"
  unless (recovery.status `elem` [DVR.Accepted, DVR.Assigned]) $ throwError $ InvalidRequest "An agent can be assigned after the agency has accepted the towing, and until the first field step"
  agentId <- T.strip <$> required "agentId" req.agentId
  TA.checkAgentOfAgency requestorId agentId
  truck <- required "truckRegistration" req.truckRegistration
  yard <- required "destinationName" req.destinationName
  now <- getCurrentTime
  save
    recovery
      { DVR.status = DVR.Assigned,
        DVR.assignedBy = Just requestorId,
        DVR.assignedAt = Just now,
        DVR.agentId = Just agentId,
        DVR.truckRegistration = Just (T.toUpper (T.strip truck)),
        DVR.destinationName = Just (T.strip yard),
        DVR.destinationLat = req.destinationLat,
        DVR.destinationLon = req.destinationLon
      }

cancel :: DVR.VehicleRecovery -> API.RecoveryManageReq -> Flow DVR.VehicleRecovery
cancel recovery req = do
  if recovery.recoveryType == DVR.Clamping
    then unless (recovery.status == DVR.Requested) $ throwError $ InvalidRequest "A clamping can be cancelled only before the vehicle is clamped"
    else unless (recovery.status `elem` [DVR.Requested, DVR.Accepted, DVR.Assigned, DVR.EnRoute]) $ throwError $ InvalidRequest "A towing can be cancelled only before the vehicle is on site"
  reason <- required "reason" req.reason
  now <- getCurrentTime
  save recovery {DVR.status = DVR.Cancelled, DVR.cancelledAt = Just now, DVR.cancelReason = Just (T.strip reason)}

-- | Settles the fee of a delivered towing: in cash (recorded here), or online (an order the payer pays, settled by the payment webhook).
pay :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> DVR.VehicleRecovery -> Text -> API.RecoveryManageReq -> Flow (DVR.VehicleRecovery, Maybe Payment.CreateOrderResp)
pay city place recovery requestorId req = do
  unless (recovery.status == feeDueStatus recovery.recoveryType) $ throwError $ InvalidRequest ("The fee can be paid only once the vehicle is " <> show (feeDueStatus recovery.recoveryType))
  unless (recovery.paymentStatus == DVR.Unpaid) $ throwError $ InvalidRequest "The fee is already settled"
  method <- req.paymentMethod & fromMaybeM (InvalidRequest "paymentMethod is required")
  now <- getCurrentTime
  case method of
    API.Cash -> do
      receipt <- required "receiptNumber" req.receiptNumber
      updated <-
        save
          recovery
            { DVR.totalFee = (currentFee recovery now).total,
              DVR.paymentStatus = DVR.Paid,
              DVR.cashReceivedBy = Just requestorId,
              DVR.cashReceivedAt = Just now,
              DVR.paidAt = Just now,
              DVR.receiptNumber = Just (T.strip receipt)
            }
      pure (updated, Nothing)
    API.Online -> (\(updated, order) -> (updated, Just order)) <$> payOnline city place recovery now req

-- | Online payment, the way the on-spot booking takes it: the payer is found or created from the phone number, and the order is of the
-- Normal type, as ticket bookings are, paid on the place's own payment account when it has one. The order of an earlier try is reused while it can still be paid, as the on-spot booking has one order per
-- booking, so a payment on an older link still finds its towing; the fee stays as it was when that order was made. A new order is made
-- for the current total only when there is none or the payment library calls it expired (the rule every service shares). The order has
-- the gateway's configured validity, so the framework refunds a payment that lands after it. The webhook finds the towing by the order id.
payOnline :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> DVR.VehicleRecovery -> UTCTime -> API.RecoveryManageReq -> Flow (DVR.VehicleRecovery, Payment.CreateOrderResp)
payOnline city place recovery now req = do
  payerPhone <- required "payerPhone" req.payerPhone
  let merchantId = city.merchantId
  payerId <-
    TicketService.findOrCreatePersonForDirectBooking merchantId $
      TicketAPI.DirectTicketBookingReq
        { customerName = req.payerName,
          customerPhoneCountryCode = Nothing,
          customerPhoneNumber = T.strip payerPhone,
          paymentMethod = DTTB.ONLINE,
          services = [],
          ticketSubPlaceId = Nothing,
          visitDate = DT.utctDay now
        }
  person <- QPerson.findById payerId >>= fromMaybeM (PersonNotFound payerId.getId)
  orderFor city place recovery now person

-- | What is due now: the fine, and for a towing its fee and the storage so far; once settled, what was settled.
amountDue :: DVR.VehicleRecovery -> UTCTime -> HighPrecMoney
amountDue recovery now = if recovery.paymentStatus == DVR.Unpaid then (currentFee recovery now).total else recovery.totalFee

-- | The fine is due and unpaid: the vehicle is clamped, or the towed vehicle is at the yard.
isPayable :: DVR.VehicleRecovery -> Bool
isPayable recovery = recovery.status == feeDueStatus recovery.recoveryType && recovery.paymentStatus == DVR.Unpaid

-- | The rider app's payment of its own fine, as the logged-in person. An order started at the parking for another payer is not
-- replaced while it can still be paid, so its link keeps working and the fine has one live order.
payByRider :: DP.Person -> DVR.VehicleRecovery -> Flow Payment.CreateOrderResp
payByRider person recovery = do
  unless (isPayable recovery) $ throwError $ InvalidRequest ("The fine can be paid only once the vehicle is " <> show (feeDueStatus recovery.recoveryType) <> ", and only once")
  placeId <- recovery.ticketPlaceId & fromMaybeM (InvalidRequest "This fine has no parking place")
  place <- QTP.findById (Id placeId) >>= fromMaybeM (InvalidRequest "Parking place not found")
  city <- CQMOC.findById place.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound place.merchantOperatingCityId.getId)
  now <- getCurrentTime
  mbOpen <- openOrder recovery
  whenJust mbOpen $ \order ->
    when (order.personId /= cast person.id && maybe True (> now) order.validTill) $
      throwError $ InvalidRequest "A payment for this fine was started at the parking: pay that link, or try again once it expires"
  snd <$> orderFor city place recovery now person

orderFor :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> DVR.VehicleRecovery -> UTCTime -> DP.Person -> Flow (DVR.VehicleRecovery, Payment.CreateOrderResp)
-- Staff and the rider app take the same lock, so a fine never gets two orders at once.
orderFor placeCity place recovery0 now person = Redis.withWaitAndLockRedis ("Towing:order:" <> recovery0.id.getId) 10 50000 $ do
  recovery <- QVR.findByPrimaryKey recovery0.id >>= fromMaybeM (InvalidRequest "Recovery not found")
  -- the payment account parking bookings of this place are paid into (TicketService books in the merchant's default city)
  city <- CQM.getDefaultMerchantOperatingCity placeCity.merchantId
  unless (isPayable recovery) $ throwError $ InvalidRequest "The fee is already settled"
  let merchantId = city.merchantId
      total = (currentFee recovery now).total
  personEmail <- mapM decrypt person.email
  personPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
  (newOrderId :: Text) <- generateGUID
  (orderShortId :: ShortId DVR.VehicleRecovery) <- generateShortId
  staticCustomerId <- SLUtils.getStaticCustomerId person personPhone
  nwAddress <- asks (.nwAddress)
  udf1 <- SLUtils.getPersonUdf1 person
  offerBasket <- Payment.mkOfferBasket merchantId city.id (Just place.id) Payment.Normal total 1
  let createOrderReqFor orderId =
        Payment.CreateOrderReq
          { orderId = orderId,
            orderShortId = orderShortId.getShortId,
            amount = total,
            customerId = staticCustomerId,
            customerEmail = fromMaybe "growth@nammayatri.in" personEmail,
            customerPhone = personPhone,
            customerFirstName = person.firstName,
            customerLastName = person.lastName,
            createMandate = Nothing,
            mandateMaxAmount = Nothing,
            mandateFrequency = Nothing,
            mandateEndDate = Nothing,
            mandateStartDate = Nothing,
            optionsGetUpiDeepLinks = Nothing,
            metadataExpiryInMins = Nothing,
            metadataGatewayReferenceId = Nothing,
            webhookUrl = Just nwAddress,
            splitSettlementDetails = Nothing, -- a towing fee has no vendors to split between
            basket = offerBasket,
            paymentRules = Nothing,
            autoRefundPostSuccess = Nothing,
            paymentFilter = Nothing,
            udf1 = udf1,
            udf2 = Nothing,
            udf3 = Nothing
          }
  let commonMerchantId = cast @DM.Merchant @DPayment.Merchant merchantId
      commonPersonId = cast @DP.Person @DPayment.Person person.id
      createOrderCall = Payment.createOrder merchantId city.id (Just place.id) Payment.Normal (Just person.id.getId) person.clientSdkVersion Nothing
  isMetroTestTransaction <- asks (.isMetroTestTransaction)
  -- The gateway's configured order validity, as the FRFS orders pass it: the order gets a validTill, and the payment framework refunds a
  -- payment that lands after it or that no longer matches a towing.
  mbPaymentOrderValidity <- Payment.getPaymentOrderValidity merchantId city.id (Just place.id) Payment.Normal
  let createOrderWithId orderId = DPayment.createOrderService commonMerchantId (Just $ cast city.id) commonPersonId mbPaymentOrderValidity Nothing Payment.Normal isMetroTestTransaction (createOrderReqFor orderId) createOrderCall False Nothing False
  mbOpenOrder <- openOrder recovery
  -- Nothing back from the payment library means that the open order has expired, by the library's own rule (the same for every service).
  mbReused <- join <$> traverse (createOrderWithId . (.id.getId)) mbOpenOrder
  case mbReused of
    Just order -> pure (recovery, order)
    Nothing -> do
      mbOrder <- createOrderWithId newOrderId
      order <- mbOrder & fromMaybeM (InternalError "Failed to create order")
      updated <- save recovery {DVR.totalFee = total, DVR.paymentOrderId = Just newOrderId}
      pure (updated, order)

-- | The order of an earlier online try, while it has not been paid: it is reused. A paid one is refused, because the payment is being
-- confirmed.
openOrder :: DVR.VehicleRecovery -> Flow (Maybe DOrder.PaymentOrder)
openOrder recovery = case recovery.paymentOrderId of
  Nothing -> pure Nothing
  Just orderId -> do
    mbOrder <- QOrder.findById (Id orderId)
    case mbOrder of
      Just order
        | order.status `elem` [Payment.CHARGED, Payment.AUTO_REFUNDED] ->
          throwError $ InvalidRequest "A payment for this towing was already received and is being confirmed"
      Just order -> pure (Just order)
      Nothing -> pure Nothing

-- | The payment webhook of an online towing payment: a charged order marks the towing paid, a failed one leaves it unpaid. A charged
-- order for a towing that was already settled another way (cash, waived, or another order) is reported as failed, which makes the
-- payment framework refund the payer; a repeat of the callback that settled the towing is still a success.
settlePayment :: DVR.VehicleRecovery -> DPayment.PaymentStatusResp -> Flow (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)
settlePayment recovery paymentStatusResp = do
  status <- DPayment.getTransactionStatus paymentStatusResp
  let paidOrderId = case paymentStatusResp of
        DPayment.PaymentStatus {orderId = paidOrder} -> Just paidOrder.getId
        _ -> Nothing
      succeeded = (DPayment.FulfillmentSucceeded, Just recovery.id.getId, Nothing)
      settledByThisOrder = recovery.paymentStatus == DVR.Paid && isNothing recovery.cashReceivedAt && recovery.paymentOrderId == paidOrderId
  case status of
    Payment.CHARGED
      | recovery.paymentStatus == DVR.Unpaid -> do
        now <- getCurrentTime
        void $ save recovery {DVR.paymentStatus = DVR.Paid, DVR.paidAt = Just now}
        pure succeeded
      | settledByThisOrder -> pure succeeded
      | otherwise -> pure (DPayment.FulfillmentFailed, Just recovery.id.getId, Nothing)
    Payment.AUTO_REFUNDED -> SPayment.fallbackOrderStatusHandler paymentStatusResp
    Payment.AUTHENTICATION_FAILED -> pure (DPayment.FulfillmentFailed, Just recovery.id.getId, Nothing)
    Payment.AUTHORIZATION_FAILED -> pure (DPayment.FulfillmentFailed, Just recovery.id.getId, Nothing)
    Payment.JUSPAY_DECLINED -> pure (DPayment.FulfillmentFailed, Just recovery.id.getId, Nothing)
    Payment.CANCELLED -> pure (DPayment.FulfillmentFailed, Just recovery.id.getId, Nothing)
    _ -> pure (DPayment.FulfillmentPending, Just recovery.id.getId, Nothing)

-- | Hands the vehicle to its owner (for a clamping: removes the clamp): the fee must be paid or waived, and who collected it is recorded
-- (phone and ID number encrypted). A clamped vehicle is at the owner's side, so its ID and relation are optional.
release :: DVR.VehicleRecovery -> API.RecoveryManageReq -> Flow DVR.VehicleRecovery
release recovery req = do
  unless (recovery.status == feeDueStatus recovery.recoveryType) $ throwError $ InvalidRequest ("A vehicle can be released only once it is " <> show (feeDueStatus recovery.recoveryType))
  unless (recovery.paymentStatus `elem` [DVR.Paid, DVR.Waived]) $ throwError $ InvalidRequest "The fee must be paid or waived before the vehicle is released"
  -- A photo of the vehicle before it is released, with where it was taken. The receiver's ID is not photographed: only its number is kept, encrypted.
  let located stage = any (\photo -> photo.stage == stage && isJust photo.lat && isJust photo.lon) recovery.photos
  unless (located "ReleaseVehicle") $ throwError $ InvalidRequest "A photo of the vehicle before release, with its location, is required"
  name <- required "receiverName" req.receiverName
  phone <- required "receiverPhone" req.receiverPhone
  let needsId = recovery.recoveryType /= DVR.Clamping
      receiverDetail label value = if needsId then Just <$> required label value else pure (mfilter (not . T.null) (T.strip <$> value))
  idType <- receiverDetail "receiverIdType" req.receiverIdType
  idNumber <- receiverDetail "receiverIdNumber" req.receiverIdNumber
  relation <- receiverDetail "receiverRelation" req.receiverRelation
  encPhone <- encryptText phone
  encIdNumber <- traverse encryptText idNumber
  now <- getCurrentTime
  save
    recovery
      { DVR.status = DVR.Closed,
        DVR.closedAt = Just now,
        DVR.releasedToName = Just (T.strip name),
        DVR.releasedToIdType = T.strip <$> idType,
        DVR.releasedToRelation = T.strip <$> relation,
        DVR.releasedToPhoneEncrypted = Just (unEncrypted encPhone.encrypted),
        DVR.releasedToPhoneHash = Just encPhone.hash,
        DVR.releasedToIdNumberEncrypted = unEncrypted . (.encrypted) <$> encIdNumber,
        DVR.releasedToIdNumberHash = (.hash) <$> encIdNumber
      }

waive :: DVR.VehicleRecovery -> Text -> API.RecoveryWaiveReq -> Flow DVR.VehicleRecovery
waive recovery requestorId req = do
  unless (recovery.status == feeDueStatus recovery.recoveryType && recovery.paymentStatus == DVR.Unpaid) $ throwError $ InvalidRequest ("Only an unpaid fee can be waived, once the vehicle is " <> show (feeDueStatus recovery.recoveryType))
  reason <- required "reason" (Just req.reason)
  now <- getCurrentTime
  save
    recovery
      { DVR.totalFee = (currentFee recovery now).total,
        DVR.paymentStatus = DVR.Waived,
        DVR.waivedBy = Just requestorId,
        DVR.waiveReason = Just (T.strip reason)
      }

-- | The steps the field work moves a recovery through, the photo stages it takes, and the photos each step needs.
fieldSteps :: DVR.RecoveryType -> [(DVR.RecoveryStatus, DVR.RecoveryStatus)]
fieldSteps DVR.Clamping = [(DVR.Requested, DVR.Clamped)]
fieldSteps _ =
  [ (DVR.Assigned, DVR.EnRoute),
    (DVR.EnRoute, DVR.OnSite),
    (DVR.OnSite, DVR.InTransit),
    (DVR.InTransit, DVR.Delivered)
  ]

photoStages :: DVR.RecoveryType -> [Text]
photoStages DVR.Clamping = ["Clamp", "ReleaseVehicle", "Other"]
photoStages _ = ["Pickup", "Yard", "ReleaseVehicle", "Other"]

-- | The photo stage a step needs at least one photo of.
stepPhoto :: DVR.RecoveryStatus -> Maybe Text
stepPhoto DVR.InTransit = Just "Pickup"
stepPhoto DVR.Delivered = Just "Yard"
stepPhoto DVR.Clamped = Just "Clamp"
stepPhoto _ = Nothing

-- | A field step: moves the status one step, adds photos (uploaded through the violations media route of the place), or both. A towing
-- is moved only by its assigned agent or the person who assigned it; a clamping by anyone the dashboard lets in (the cluster's
-- marshals and managers), who is then recorded as its agent. At least 1 Pickup photo is needed before InTransit, 1 Yard photo before
-- Delivered and 1 Clamp photo before Clamped.
field :: DTP.TicketPlace -> TA.TowingCaller -> DVR.VehicleRecovery -> Text -> API.RecoveryFieldReq -> Flow (DVR.VehicleRecovery, Int)
field place caller recovery requestorId req = do
  -- Other staff (the city manager) may add photos to a towing, as ParkWise lets anyone upload evidence, but cannot move it on.
  let isClamping = recovery.recoveryType == DVR.Clamping
      mayAddPhotos = caller == TA.CallerStaff && isNothing req.status
  unless (isClamping || Just requestorId `elem` [recovery.agentId, recovery.assignedBy] || mayAddPhotos) $ throwError $ InvalidRequest "Only the assigned agent can update this towing"
  unless (isJust req.status || not (null req.newPhotos)) $ throwError $ InvalidRequest "Send a status, photos, or both"
  now <- getCurrentTime
  forM_ req.newPhotos $ \photo -> do
    unless (photo.stage `elem` photoStages recovery.recoveryType) $ throwError $ InvalidRequest ("stage must be one of " <> T.intercalate ", " (photoStages recovery.recoveryType))
    mbMedia <- mediaFileOf photo.mediaFileId
    unless (maybe False (PV.mediaOfPlace place.id) (mbMedia >>= (.s3FilePath))) $ throwError $ InvalidRequest "Photo not found"
  let added =
        [ DVR.RecoveryPhoto
            { stage = photo.stage,
              mediaFileId = photo.mediaFileId,
              caption = photo.caption,
              lat = photo.lat,
              lon = photo.lon,
              capturedBy = requestorId,
              capturedAt = now
            }
          | photo <- req.newPhotos
        ]
      photos = recovery.photos <> added
      photosOf stage = length (filter ((== stage) . (.stage)) photos)
  forM_ req.status $ \next -> do
    unless ((recovery.status, next) `elem` fieldSteps recovery.recoveryType) $ throwError $ InvalidRequest ("A " <> show recovery.recoveryType <> " that is " <> show recovery.status <> " cannot move to " <> show next)
    forM_ (stepPhoto next) $ \stage ->
      when (photosOf stage < 1) $ throwError $ InvalidRequest ("At least 1 " <> stage <> " photo is required before " <> show next)
  updated <-
    save
      recovery
        { DVR.status = fromMaybe recovery.status req.status,
          DVR.photos = photos,
          DVR.deliveredAt = if req.status == Just DVR.Delivered then Just now else recovery.deliveredAt,
          DVR.agentId = if isClamping && req.status == Just DVR.Clamped then Just requestorId else recovery.agentId
        }
  pure (updated, length added)

mediaFileOf :: Text -> Flow (Maybe DMF.MediaFile)
mediaFileOf = QMediaFile.findById . Id

-- | Base64 content of a stored photo; a photo that can't be read is left out.
fetchPhoto :: Text -> Flow (Maybe Text)
fetchPhoto path =
  withTryCatch "Towing:fetchPhoto" (S3.get (T.unpack path))
    >>= either (\err -> logError ("Towing photo " <> path <> ": " <> show err) $> Nothing) (pure . Just)
