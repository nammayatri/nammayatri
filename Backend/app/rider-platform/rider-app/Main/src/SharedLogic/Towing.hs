-- | Parking towing is a vehicle_recovery row (recoveryType Towing). It is created when a Towing violation is approved and moves
-- Requested -> Assigned -> EnRoute -> OnSite -> InTransit -> Delivered -> Closed, or to Cancelled before the vehicle is on site.
-- Who may call what is decided by the dashboard (one capability per route); this module only checks the state of the towing.
module SharedLogic.Towing
  ( createFromViolation,
    getOfPlace,
    list,
    detail,
    uploadMedia,
    assign,
    cancel,
    pay,
    settlePayment,
    release,
    waive,
    field,
    toSummary,
  )
where

import qualified API.Types.Dashboard.AppManagement.Tickets as API
import qualified "this" API.Types.UI.TicketService as TicketAPI
import qualified AWS.S3 as S3
import qualified Dashboard.Common as Common
import qualified DashboardAlert.Domain.Types.DashboardAlert as DDA
import qualified DashboardAlert.Storage.Queries.DashboardAlert as QDA
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.Types as A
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
import Environment
import qualified IssueManagement.Common.UI.Issue as IssueCommon
import qualified IssueManagement.Domain.Action.UI.Issue as IssueAction
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.Queries.MediaFile as QMediaFile
import Kernel.External.Encryption
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.Payment.Interface.Types as Payment
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified SharedLogic.ParkingViolation as PV
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.DashboardAlert ()
import Storage.Beam.IssueManagement ()
import Storage.Beam.Payment ()
import Storage.Beam.VehicleRecovery ()
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.VehicleRecoveryExtra as QVRE
import Tools.Error
import qualified Tools.Payment as Payment
import qualified Tools.Wallet as Wallet
import qualified VehicleRecovery.Domain.Types.VehicleRecovery as DVR
import qualified VehicleRecovery.Storage.Queries.VehicleRecovery as QVR

cityParkingConfig :: DTP.TicketPlace -> Flow (Maybe A.Value)
cityParkingConfig place =
  (\(config :: DRC.RiderConfig) -> config.parkingConfig) <$> (getConfig (RiderConfigDimensions {merchantOperatingCityId = place.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist place.merchantOperatingCityId.getId))

-- | rider_config.parkingConfig.towingFee and .storageFeePerDay, 500 and 100 when the city has not set them.
towingFees :: DTP.TicketPlace -> Flow (HighPrecMoney, HighPrecMoney)
towingFees place = do
  parkingConfig <- cityParkingConfig place
  let amountOf name def = fromMaybe def $ parkingConfig >>= A.parseMaybe (A.withObject "parkingConfig" (A..: AK.fromString name))
  pure (amountOf "towingFee" 500, amountOf "storageFeePerDay" 100)

-- | Creates the towing of an approved Towing violation, once: a violation that already has one is left alone.
createFromViolation :: DTP.TicketPlace -> DDA.DashboardAlert -> Flow ()
createFromViolation place alert = case alert.requestData of
  DARD.VehicleViolation violation | violation.violationType == DVV.Towing -> do
    mbExisting <- QVRE.findBySource DVR.ViolationRequest alert.id.getId
    when (isNothing mbExisting) $ do
      (towingFee, storageFeePerDay) <- towingFees place
      recoveryId <- generateGUID
      now <- getCurrentTime
      QVR.create
        DVR.VehicleRecovery
          { id = recoveryId,
            recoveryType = DVR.Towing,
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
            agencyEntityId = Nothing,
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

-- | A towing of this place, or "not found" for any other recovery.
getOfPlace :: DTP.TicketPlace -> Id DVR.VehicleRecovery -> Flow DVR.VehicleRecovery
getOfPlace place recoveryId = do
  recovery <- QVR.findByPrimaryKey recoveryId >>= fromMaybeM (InvalidRequest "Towing not found")
  unless (recovery.recoveryType == DVR.Towing && recovery.ticketPlaceId == Just place.id.getId) $ throwError $ InvalidRequest "Towing not found"
  pure recovery

list :: DTP.TicketPlace -> Maybe DVR.RecoveryStatus -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Int -> Flow API.TowingListResp
list place mbStatus mbVehicleNumber mbAgentId mbLimit mbOffset = do
  let limit = max 1 . min 100 $ fromMaybe 50 mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
      plate = mfilter (not . T.null) $ TicketService.normalizePlate <$> mbVehicleNumber
  rows <- QVRE.findTowingsOfPlace place.id.getId mbStatus plate mbAgentId Nothing Nothing
  let page = take limit . drop offset $ rows
  pure API.TowingListResp {requests = map toSummary page, summary = Common.Summary {totalCount = length rows, count = length page}}

toSummary :: DVR.VehicleRecovery -> API.TowingSummary
toSummary recovery =
  API.TowingSummary
    { id = recovery.id,
      vehicleNumber = recovery.vehicleNumber,
      vehicleType = recovery.vehicleType,
      status = recovery.status,
      agentId = recovery.agentId,
      truckRegistration = recovery.truckRegistration,
      destinationName = recovery.destinationName,
      totalFee = recovery.totalFee,
      paymentStatus = recovery.paymentStatus,
      createdAt = recovery.createdAt,
      deliveredAt = recovery.deliveredAt
    }

detail :: DVR.VehicleRecovery -> Flow API.TowingDetail
detail recovery = do
  now <- getCurrentTime
  photoViews <- forM recovery.photos $ \photo -> do
    mbMedia <- mediaFileOf photo.mediaFileId
    let mbPath = do
          path <- mbMedia >>= (.s3FilePath)
          placeId <- recovery.ticketPlaceId
          guard (mediaOfPlace placeId path)
          pure path
    content <- maybe (pure Nothing) fetchPhoto mbPath
    pure
      API.TowingPhotoView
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
  violation <- (>>= PV.toView) <$> QDA.findByPrimaryKey (Id recovery.sourceId)
  let feeRunning = recovery.status == DVR.Delivered && recovery.paymentStatus == DVR.Unpaid
  pure
    API.TowingDetail
      { request = toSummary recovery,
        pickupLat = recovery.pickupLat,
        pickupLon = recovery.pickupLon,
        destinationLat = recovery.destinationLat,
        destinationLon = recovery.destinationLon,
        assignedBy = recovery.assignedBy,
        agencyEntityId = recovery.agencyEntityId,
        cancelReason = recovery.cancelReason,
        fee = if feeRunning then currentFee recovery now else storedFee recovery,
        payment =
          API.TowingPaymentView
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
        timeline = timelineOf recovery,
        violation = violation
      }

timelineOf :: DVR.VehicleRecovery -> [API.TowingTimelineEntry]
timelineOf recovery =
  L.sortOn (.time) $
    [API.TowingTimelineEntry {label = "Requested", time = recovery.createdAt}]
      <> [API.TowingTimelineEntry {label = "Assigned", time = time} | Just time <- [recovery.assignedAt]]
      <> [API.TowingTimelineEntry {label = "Delivered", time = time} | Just time <- [recovery.deliveredAt]]
      <> [API.TowingTimelineEntry {label = "Closed", time = time} | Just time <- [recovery.closedAt]]
      <> [API.TowingTimelineEntry {label = "Cancelled", time = time} | Just time <- [recovery.cancelledAt]]
      <> [API.TowingTimelineEntry {label = "Photo: " <> photo.stage, time = photo.capturedAt} | photo <- recovery.photos]

releaseView :: DVR.VehicleRecovery -> Flow (Maybe API.TowingReleaseView)
releaseView recovery = forM recovery.releasedToName $ \name -> do
  phone <- masked recovery.releasedToPhoneEncrypted recovery.releasedToPhoneHash
  idNumber <- masked recovery.releasedToIdNumberEncrypted recovery.releasedToIdNumberHash
  pure
    API.TowingReleaseView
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
currentFee :: DVR.VehicleRecovery -> UTCTime -> API.TowingFeeView
currentFee recovery now =
  let days = maybe 0 (\deliveredAt -> max 1 . ceiling $ diffUTCTime now deliveredAt / nominalDay) recovery.deliveredAt
   in API.TowingFeeView
        { towingFee = recovery.towingFee,
          parkingFine = recovery.parkingFine,
          storageFeePerDay = recovery.storageFeePerDay,
          storageDays = Just days,
          total = recovery.towingFee + recovery.parkingFine + recovery.storageFeePerDay * fromIntegral days
        }

storedFee :: DVR.VehicleRecovery -> API.TowingFeeView
storedFee recovery =
  API.TowingFeeView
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

-- | Hands a requested towing to an agent, with the truck and the yard it goes to.
assign :: DVR.VehicleRecovery -> Text -> API.TowingManageReq -> Flow DVR.VehicleRecovery
assign recovery requestorId req = do
  unless (recovery.status == DVR.Requested) $ throwError $ InvalidRequest "Only a requested towing can be assigned"
  agentId <- required "agentId" req.agentId
  truck <- required "truckRegistration" req.truckRegistration
  yard <- required "destinationName" req.destinationName
  now <- getCurrentTime
  save
    recovery
      { DVR.status = DVR.Assigned,
        DVR.assignedBy = Just requestorId,
        DVR.assignedAt = Just now,
        DVR.agentId = Just (T.strip agentId),
        DVR.truckRegistration = Just (T.toUpper (T.strip truck)),
        DVR.destinationName = Just (T.strip yard),
        DVR.destinationLat = req.destinationLat,
        DVR.destinationLon = req.destinationLon
      }

cancel :: DVR.VehicleRecovery -> API.TowingManageReq -> Flow DVR.VehicleRecovery
cancel recovery req = do
  unless (recovery.status `elem` [DVR.Requested, DVR.Assigned, DVR.EnRoute]) $ throwError $ InvalidRequest "A towing can be cancelled only before the vehicle is on site"
  reason <- required "reason" req.reason
  now <- getCurrentTime
  save recovery {DVR.status = DVR.Cancelled, DVR.cancelledAt = Just now, DVR.cancelReason = Just (T.strip reason)}

-- | Settles the fee of a delivered towing: in cash (recorded here), or online (an order the payer pays, settled by the payment webhook).
pay :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> DVR.VehicleRecovery -> Text -> API.TowingManageReq -> Flow (DVR.VehicleRecovery, Maybe Payment.CreateOrderResp)
pay city place recovery requestorId req = do
  unless (recovery.status == DVR.Delivered) $ throwError $ InvalidRequest "The fee can be paid only after the vehicle is delivered"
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
              DVR.receiptNumber = Just (T.strip receipt)
            }
      pure (updated, Nothing)
    API.Online -> (\(updated, order) -> (updated, Just order)) <$> payOnline city place recovery now req

-- | Online payment, the way the on-spot booking takes it: the payer is found or created from the phone number, and the order is of the
-- Normal type for the place. Every try is a new order for the current total; the payment webhook finds the towing again by the order id.
payOnline :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> DVR.VehicleRecovery -> UTCTime -> API.TowingManageReq -> Flow (DVR.VehicleRecovery, Payment.CreateOrderResp)
payOnline city place recovery now req = do
  payerPhone <- required "payerPhone" req.payerPhone
  let merchantId = city.merchantId
      total = (currentFee recovery now).total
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
  personEmail <- mapM decrypt person.email
  personPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
  (orderId :: Text) <- generateGUID
  (orderShortId :: ShortId DVR.VehicleRecovery) <- generateShortId
  isSplitEnabled <- Payment.getIsSplitEnabled merchantId city.id (Just place.id) Payment.Normal
  splitSettlementDetails <- Payment.mkSplitSettlementDetails isSplitEnabled total [] False False
  staticCustomerId <- SLUtils.getStaticCustomerId person personPhone
  nwAddress <- asks (.nwAddress)
  udf1 <- SLUtils.getPersonUdf1 person
  offerBasket <- Payment.mkOfferBasket merchantId city.id (Just place.id) Payment.Normal total 1
  let createOrderReq =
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
            splitSettlementDetails = splitSettlementDetails,
            basket = offerBasket,
            paymentRules = Nothing,
            autoRefundPostSuccess = Nothing,
            paymentFilter = Nothing,
            udf1 = udf1,
            udf2 = Nothing,
            udf3 = Nothing
          }
  let commonMerchantId = cast @DM.Merchant @DPayment.Merchant merchantId
      commonPersonId = cast @DP.Person @DPayment.Person payerId
      createOrderCall = Payment.createOrder merchantId city.id (Just place.id) Payment.Normal (Just person.id.getId) person.clientSdkVersion Nothing
  isMetroTestTransaction <- asks (.isMetroTestTransaction)
  let createWalletCall = Wallet.createWallet merchantId city.id
  mbOrder <- DPayment.createOrderService commonMerchantId (Just $ cast city.id) commonPersonId Nothing Nothing Payment.Normal isMetroTestTransaction createOrderReq createOrderCall (Just createWalletCall) False Nothing False
  order <- mbOrder & fromMaybeM (InternalError "Failed to create order")
  updated <- save recovery {DVR.totalFee = total, DVR.paymentOrderId = Just orderId}
  pure (updated, order)

-- | The payment webhook of an online towing payment: a charged order marks the towing paid, a failed one leaves it unpaid.
settlePayment :: DVR.VehicleRecovery -> DPayment.PaymentStatusResp -> Flow (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)
settlePayment recovery paymentStatusResp = do
  status <- DPayment.getTransactionStatus paymentStatusResp
  case status of
    Payment.CHARGED -> do
      when (recovery.paymentStatus == DVR.Unpaid) $ void $ save recovery {DVR.paymentStatus = DVR.Paid}
      pure (DPayment.FulfillmentSucceeded, Just recovery.id.getId, Nothing)
    Payment.AUTO_REFUNDED -> SPayment.fallbackOrderStatusHandler paymentStatusResp
    Payment.AUTHENTICATION_FAILED -> pure (DPayment.FulfillmentFailed, Just recovery.id.getId, Nothing)
    Payment.AUTHORIZATION_FAILED -> pure (DPayment.FulfillmentFailed, Just recovery.id.getId, Nothing)
    Payment.JUSPAY_DECLINED -> pure (DPayment.FulfillmentFailed, Just recovery.id.getId, Nothing)
    Payment.CANCELLED -> pure (DPayment.FulfillmentFailed, Just recovery.id.getId, Nothing)
    _ -> pure (DPayment.FulfillmentPending, Just recovery.id.getId, Nothing)

-- | Hands the vehicle to its owner: the fee must be paid or waived, and who collected it is recorded (phone and ID number encrypted).
release :: DVR.VehicleRecovery -> API.TowingManageReq -> Flow DVR.VehicleRecovery
release recovery req = do
  unless (recovery.status == DVR.Delivered) $ throwError $ InvalidRequest "A vehicle can be released only after it is delivered"
  unless (recovery.paymentStatus `elem` [DVR.Paid, DVR.Waived]) $ throwError $ InvalidRequest "The fee must be paid or waived before the vehicle is released"
  name <- required "receiverName" req.receiverName
  phone <- required "receiverPhone" req.receiverPhone
  idType <- required "receiverIdType" req.receiverIdType
  idNumber <- required "receiverIdNumber" req.receiverIdNumber
  relation <- required "receiverRelation" req.receiverRelation
  encPhone <- encryptText phone
  encIdNumber <- encryptText idNumber
  now <- getCurrentTime
  save
    recovery
      { DVR.status = DVR.Closed,
        DVR.closedAt = Just now,
        DVR.releasedToName = Just (T.strip name),
        DVR.releasedToIdType = Just (T.strip idType),
        DVR.releasedToRelation = Just (T.strip relation),
        DVR.releasedToPhoneEncrypted = Just (unEncrypted encPhone.encrypted),
        DVR.releasedToPhoneHash = Just encPhone.hash,
        DVR.releasedToIdNumberEncrypted = Just (unEncrypted encIdNumber.encrypted),
        DVR.releasedToIdNumberHash = Just encIdNumber.hash
      }

waive :: DVR.VehicleRecovery -> Text -> API.TowingWaiveReq -> Flow DVR.VehicleRecovery
waive recovery requestorId req = do
  unless (recovery.status == DVR.Delivered && recovery.paymentStatus == DVR.Unpaid) $ throwError $ InvalidRequest "Only the unpaid fee of a delivered towing can be waived"
  reason <- required "reason" (Just req.reason)
  now <- getCurrentTime
  save
    recovery
      { DVR.totalFee = (currentFee recovery now).total,
        DVR.paymentStatus = DVR.Waived,
        DVR.waivedBy = Just requestorId,
        DVR.waiveReason = Just (T.strip reason)
      }

fieldSteps :: [(DVR.RecoveryStatus, DVR.RecoveryStatus)]
fieldSteps =
  [ (DVR.Assigned, DVR.EnRoute),
    (DVR.EnRoute, DVR.OnSite),
    (DVR.OnSite, DVR.InTransit),
    (DVR.InTransit, DVR.Delivered)
  ]

-- | A field step: moves the status one step, adds photos, or both. Only the assigned agent, or the person who assigned the
-- towing, may do it. At least 4 Pickup photos are needed before InTransit and at least 2 Yard photos before Delivered.
field :: DTP.TicketPlace -> DVR.VehicleRecovery -> Text -> API.TowingFieldReq -> Flow (DVR.VehicleRecovery, Int)
field place recovery requestorId req = do
  unless (Just requestorId `elem` [recovery.agentId, recovery.assignedBy]) $ throwError $ InvalidRequest "Only the assigned agent can update this towing"
  unless (isJust req.status || not (null req.newPhotos)) $ throwError $ InvalidRequest "Send a status, photos, or both"
  now <- getCurrentTime
  forM_ req.newPhotos $ \photo -> do
    unless (photo.stage `elem` ["Pickup", "Yard", "Other"]) $ throwError $ InvalidRequest "stage must be Pickup, Yard or Other"
    mbMedia <- mediaFileOf photo.mediaFileId
    unless (maybe False (mediaOfPlace place.id.getId) (mbMedia >>= (.s3FilePath))) $ throwError $ InvalidRequest "Photo not found"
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
    unless ((recovery.status, next) `elem` fieldSteps) $ throwError $ InvalidRequest ("A towing that is " <> show recovery.status <> " cannot move to " <> show next)
    when (next == DVR.InTransit && photosOf "Pickup" < 4) $ throwError $ InvalidRequest "At least 4 Pickup photos are required before InTransit"
    when (next == DVR.Delivered && photosOf "Yard" < 2) $ throwError $ InvalidRequest "At least 2 Yard photos are required before Delivered"
  updated <-
    save
      recovery
        { DVR.status = fromMaybe recovery.status req.status,
          DVR.photos = photos,
          DVR.deliveredAt = if req.status == Just DVR.Delivered then Just now else recovery.deliveredAt
        }
  pure (updated, length added)

mediaFileOf :: Text -> Flow (Maybe DMF.MediaFile)
mediaFileOf = QMediaFile.findById . Id

mediaDomain :: Text
mediaDomain = "parking-towing"

mediaOfPlace :: Text -> Text -> Bool
mediaOfPlace placeId path = (mediaDomain <> "/" <> placeId <> "/") `T.isInfixOf` path && not (".." `T.isInfixOf` path)

-- | Base64 content of a stored photo; a photo that can't be read is left out.
fetchPhoto :: Text -> Flow (Maybe Text)
fetchPhoto path =
  withTryCatch "Towing:fetchPhoto" (S3.get (T.unpack path))
    >>= either (\err -> logError ("Towing photo " <> path <> ": " <> show err) $> Nothing) (pure . Just)

uploadMedia :: DM.Merchant -> DTP.TicketPlace -> IssueCommon.IssueMediaUploadReq -> Flow IssueCommon.IssueMediaUploadRes
uploadMedia merchant place req = do
  (mbUploaded, _) <- IssueAction.mediaUploadToS3WithFallback merchant.mediaFileSizeUpperLimit merchant.mediaFileUrlPattern req mediaDomain place.id.getId
  mbUploaded & fromMaybeM (InvalidRequest "Photo upload failed")
