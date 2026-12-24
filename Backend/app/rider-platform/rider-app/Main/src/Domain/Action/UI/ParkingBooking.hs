module Domain.Action.UI.ParkingBooking
  ( postMultimodalParkingBook,
    postMultimodalParkingMarshalCreate,
    parkingBookingOrderStatusHandler,
    postTicketBookingExtend,
    postTicketBookingStop,
    postTicketPlacesViolationsMedia,
    postTicketPlacesViolationsReport,
    getParkingViolations,
    getParkingViolation,
    postParkingViolationsPay,
  )
where

import qualified API.Types.UI.ParkingBooking
import qualified API.Types.UI.ParkingBooking as RiderAPI
import qualified API.Types.UI.TicketService as TicketAPI
import qualified DashboardAlert.Domain.Types.DashboardAlert as DDA
import qualified Data.List
import qualified Data.Text
import Data.Time (nominalDay)
import qualified Domain.Action.UI.TicketService as TicketService
import qualified Domain.Types.Alert.AlertRequestData as DARD
import qualified Domain.Types.Alert.AlertRequestStatus as DARS
import qualified Domain.Types.Alert.VehicleViolation as DVV
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as Fields
import qualified Domain.Types.ParkingTransaction as DPT
import qualified Domain.Types.Person
import qualified Domain.Types.Person as SP
import qualified Domain.Types.ServiceCategory as Fields
import qualified Domain.Types.TicketBooking as Fields
import qualified Domain.Types.TicketBookingService as DTB
import qualified Domain.Types.TicketPlace as DTP
import qualified Domain.Types.TicketService as Fields
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Common.UI.Issue as IssueCommon
import Kernel.External.Encryption
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.Payment.Interface as Payment
import qualified Kernel.External.Payment.Interface.Types
import qualified Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified SharedLogic.ParkingViolation as PV
import qualified SharedLogic.TimeWindowBooking as TWB
import qualified SharedLogic.Towing as Towing
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.Queries.ParkingTransaction as QPT
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.TicketBooking as QTB
import qualified Storage.Queries.TicketBookingService as QTBS
import qualified Storage.Queries.TicketPlace as QTP
import qualified Storage.Queries.TicketService as QTicketService
import qualified Tools.ActorInfo as ActorInfo
import Tools.Error
import qualified Tools.Payment as TPayment
import qualified VehicleRecovery.Domain.Types.VehicleRecovery as DVR

postMultimodalParkingBook ::
  ( Kernel.Prelude.Maybe Data.Text.Text ->
    API.Types.UI.ParkingBooking.ParkingBookingReq ->
    Environment.Flow API.Types.UI.ParkingBooking.ParkingBookingResponse
  )
postMultimodalParkingBook mbApiKey req = ActorInfo.withRequestIdActorInfo $ do
  -- Verify API key
  apiKey <- mbApiKey & fromMaybeM (MissingHeader "api-key")
  expectedApiKey <- asks (.parkingApiKey)
  unless (apiKey == expectedApiKey) $ throwError (InvalidRequest "Invalid API key")

  -- Get default merchant operating city
  person <- QPerson.findById req.customerId >>= fromMaybeM (PersonNotFound "Person not found")
  merchantOpCity <- CQM.getDefaultMerchantOperatingCity person.merchantId
  let merchantOpCityId = merchantOpCity.id

  parkingTransactionId <- generateGUID
  paymentOrderId <- generateGUID
  orderShortId <- generateShortId
  now <- getCurrentTime

  let parkingTransaction =
        DPT.ParkingTransaction
          { id = Kernel.Types.Id.Id parkingTransactionId,
            amount = req.amount,
            startTime = req.parkingStartTime,
            endTime = req.parkingEndTime,
            parkingLotId = req.entityId,
            paymentOrderId = Kernel.Types.Id.Id paymentOrderId,
            status = DPT.Pending,
            vehicleNumber = req.vehicleNumber,
            merchantId = Just person.merchantId,
            merchantOperatingCityId = Just merchantOpCityId,
            createdAt = now,
            updatedAt = now
          }

  QPT.create parkingTransaction

  isSplitEnabled <- TPayment.getIsSplitEnabled person.merchantId merchantOpCityId Nothing TPayment.ParkingBooking
  isPercentageSplitEnabled <- TPayment.getIsPercentageSplit person.merchantId merchantOpCityId Nothing TPayment.ParkingBooking
  splitSettlementDetails <- TPayment.mkSplitSettlementDetails isSplitEnabled req.amount [] isPercentageSplitEnabled False

  customerEmail <- fromMaybe "noreply@nammayatri.in" <$> mapM decrypt person.email
  customerPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
  staticCustomerId <- SLUtils.getStaticCustomerId person customerPhone
  nwAddress <- asks (.nwAddress)
  udf1 <- SLUtils.getPersonUdf1 person
  offerBasket <- TPayment.mkOfferBasket person.merchantId merchantOpCityId Nothing TPayment.ParkingBooking req.amount 1
  let createOrderReq =
        Payment.CreateOrderReq
          { orderId = paymentOrderId,
            orderShortId = orderShortId.getShortId,
            amount = req.amount,
            customerId = staticCustomerId,
            customerEmail,
            customerPhone,
            customerFirstName = person.firstName,
            customerLastName = person.lastName,
            createMandate = Nothing,
            mandateMaxAmount = Nothing,
            mandateFrequency = Nothing,
            mandateStartDate = Nothing,
            mandateEndDate = Nothing,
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

  let commonMerchantId = Kernel.Types.Id.cast @Domain.Types.Merchant.Merchant @DPayment.Merchant person.merchantId
      commonPersonId = Kernel.Types.Id.cast @Domain.Types.Person.Person @DPayment.Person req.customerId
      createOrderCall = TPayment.createOrder person.merchantId merchantOpCityId Nothing TPayment.ParkingBooking (Just req.customerId.getId) person.clientSdkVersion Nothing
  isMetroTestTransaction <- asks (.isMetroTestTransaction)
  orderResp <- DPayment.createOrderService commonMerchantId (Just $ Kernel.Types.Id.cast merchantOpCityId) commonPersonId Nothing Nothing TPayment.ParkingBooking isMetroTestTransaction createOrderReq createOrderCall False Nothing False >>= fromMaybeM (InternalError "Failed to create payment order")

  paymentLink <- case orderResp.payment_links of
    Just links -> fromMaybeM (InternalError "Payment link not found") links.web
    Nothing -> throwError (InternalError "Payment link not found in response")

  return $
    API.Types.UI.ParkingBooking.ParkingBookingResponse
      { parkingLotId = parkingTransactionId,
        orderShortId = orderResp.order_id,
        paymentLink = Kernel.Prelude.showBaseUrl paymentLink,
        orderId = Kernel.Types.Id.Id paymentOrderId
      }

-- | Create a "marshal" service-account Person so that walk-up marshal bookings can reuse the
-- existing postMultimodalParkingBook API (which requires a real NY customerId). Called once when a
-- marshal account is provisioned; the returned customerId is stored and used for every booking.
postMultimodalParkingMarshalCreate ::
  ( Kernel.Prelude.Maybe Data.Text.Text ->
    API.Types.UI.ParkingBooking.MarshalPersonReq ->
    Environment.Flow API.Types.UI.ParkingBooking.MarshalPersonResp
  )
postMultimodalParkingMarshalCreate mbApiKey req = do
  -- Verify API key (same scheme as postMultimodalParkingBook)
  apiKey <- mbApiKey & fromMaybeM (MissingHeader "api-key")
  expectedApiKey <- asks (.parkingApiKey)
  unless (apiKey == expectedApiKey) $ throwError (InvalidRequest "Invalid API key")

  merchantOpCity <- CQM.getDefaultMerchantOperatingCity_ (Kernel.Types.Id.ShortId req.merchantShortId)
  mobileNumberHash <- getDbHash req.mobileNumber
  let lockKey = "marshalPersonCreate:" <> merchantOpCity.merchantId.getId <> ":" <> Kernel.Prelude.show mobileNumberHash
  -- Serialize concurrent requests for the same (mobile, merchant) so the find-or-create below is atomic
  Redis.withWaitAndLockRedis lockKey 10 50000 $ do
    mbExisting <- QPerson.findByMobileNumberAndMerchantId req.mobileCountryCode mobileNumberHash merchantOpCity.merchantId
    case mbExisting of
      Just existing -> return $ API.Types.UI.ParkingBooking.MarshalPersonResp {customerId = existing.id}
      Nothing -> do
        personId <- generateGUID
        now <- getCurrentTime
        encMobNum <- encrypt req.mobileNumber
        encEmail <- mapM encrypt req.email
        let person =
              SP.Person
                { id = Kernel.Types.Id.Id personId,
                  firstName = req.firstName,
                  middleName = Nothing,
                  lastName = req.lastName,
                  role = SP.USER,
                  gender = SP.UNKNOWN,
                  identifierType = SP.MOBILENUMBER,
                  email = encEmail,
                  emailVerified = Nothing,
                  emailSource = Nothing,
                  passwordHash = Nothing,
                  mobileNumber = Just encMobNum,
                  mobileCountryCode = Just req.mobileCountryCode,
                  identifier = Nothing,
                  rating = Nothing,
                  totalRatings = 0,
                  totalRatingScore = 0,
                  isValidRating = False,
                  language = Nothing,
                  isNew = True,
                  enabled = True,
                  deviceToken = Nothing,
                  notificationToken = Nothing,
                  firebaseAppInstanceId = Nothing,
                  description = Nothing,
                  merchantId = merchantOpCity.merchantId,
                  currentCity = merchantOpCity.city,
                  merchantOperatingCityId = merchantOpCity.id,
                  referralCode = Nothing,
                  referredAt = Nothing,
                  hasTakenValidRide = False,
                  hasPassTill = Nothing,
                  hasDisability = Nothing,
                  createdAt = now,
                  updatedAt = now,
                  blocked = False,
                  blockedAt = Nothing,
                  blockedByRuleId = Nothing,
                  blockedReason = Nothing,
                  aadhaarVerified = False,
                  clientSdkVersion = Nothing,
                  clientBundleVersion = Nothing,
                  clientConfigVersion = Nothing,
                  clientReactNativeVersion = Nothing,
                  clientDevice = Nothing,
                  backendAppVersion = Nothing,
                  whatsappNotificationEnrollStatus = Nothing,
                  shareEmergencyContacts = False,
                  shareTripWithEmergencyContactOption = Nothing,
                  hasCompletedMockSafetyDrill = Nothing,
                  nightSafetyChecks = True,
                  hasCompletedSafetySetup = False,
                  registrationLat = Nothing,
                  registrationLon = Nothing,
                  latestLat = Nothing,
                  latestLon = Nothing,
                  useFakeOtp = Nothing,
                  followsRide = False,
                  falseSafetyAlarmCount = 0,
                  safetyCenterDisabledOnDate = Nothing,
                  referredByCustomer = Nothing,
                  referralFlaggedAsDriver = Nothing,
                  customerReferralCode = Nothing,
                  blockedCount = Just 0,
                  deviceId = Nothing,
                  androidId = Nothing,
                  registeredViaPartnerOrgId = Nothing,
                  juspayCustomerPaymentID = Nothing,
                  enableOtpLessRide = Nothing,
                  totalRidesCount = Just 0,
                  totalValidRidesCount = Just 0,
                  customerNammaTags = Nothing,
                  informPoliceSos = False,
                  payoutVpa = Nothing,
                  frequentLocGeohashes = Just [],
                  liveActivityToken = Nothing,
                  busEtaPushToStartToken = Nothing,
                  dateOfBirth = Nothing,
                  profilePicture = Nothing,
                  verificationChannel = Nothing,
                  blockedUntil = Nothing,
                  authBlocked = Nothing,
                  lastUsedVehicleServiceTiers = [],
                  lastUsedVehicleCategories = [],
                  imeiNumber = Nothing,
                  comments = Nothing,
                  businessProfileVerified = Nothing,
                  businessEmail = Nothing,
                  paymentMode = Nothing,
                  cloudType = Nothing,
                  operatorBadgeToken = Nothing,
                  clientId = Nothing,
                  acceptedPolicies = Nothing,
                  commsConsent = Nothing
                }
        QPerson.create person
        return $ API.Types.UI.ParkingBooking.MarshalPersonResp {customerId = person.id}

-- Webhook Handler for Pass Payment Status Updates
parkingBookingOrderStatusHandler ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  Kernel.Types.Id.Id DOrder.PaymentOrder ->
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Payment.TransactionStatus ->
  m (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)
parkingBookingOrderStatusHandler paymentOrderId _merchantId status = do
  logInfo $ "Parking booking payment webhook handler called for paymentOrderId: " <> paymentOrderId.getId
  mbParkingTransaction <- QPT.findByPaymentOrderId paymentOrderId
  case mbParkingTransaction of
    Just parkingTransaction -> do
      let mbParkingStatus = convertPaymentStatusToParkingTransactionStatus status
      whenJust mbParkingStatus $ \parkingStatus -> QPT.updateStatusById parkingStatus parkingTransaction.id
      case mbParkingStatus of
        Just DPT.Booked -> return (DPayment.FulfillmentSucceeded, Just parkingTransaction.id.getId, Just parkingTransaction.paymentOrderId.getId)
        Just DPT.Failed -> return (DPayment.FulfillmentFailed, Just parkingTransaction.id.getId, Just parkingTransaction.paymentOrderId.getId)
        Just DPT.Refunded -> return (DPayment.FulfillmentRefunded, Just parkingTransaction.id.getId, Just parkingTransaction.paymentOrderId.getId)
        Just DPT.RefundInitiated -> return (DPayment.FulfillmentRefundInitiated, Just parkingTransaction.id.getId, Just parkingTransaction.paymentOrderId.getId)
        Just DPT.RefundPending -> return (DPayment.FulfillmentRefundPending, Just parkingTransaction.id.getId, Just parkingTransaction.paymentOrderId.getId)
        Just DPT.RefundFailed -> return (DPayment.FulfillmentRefundFailed, Just parkingTransaction.id.getId, Just parkingTransaction.paymentOrderId.getId)
        _ -> return (DPayment.FulfillmentPending, Just parkingTransaction.id.getId, Just parkingTransaction.paymentOrderId.getId)
    _ -> do
      logError $ "Parking transaction not found for paymentOrderId: " <> paymentOrderId.getId
      return (DPayment.FulfillmentPending, Nothing, Nothing)
  where
    convertPaymentStatusToParkingTransactionStatus = \case
      Payment.CHARGED -> Just DPT.Booked
      Payment.AUTHENTICATION_FAILED -> Just DPT.Failed
      Payment.AUTHORIZATION_FAILED -> Just DPT.Failed
      Payment.JUSPAY_DECLINED -> Just DPT.Failed
      Payment.CANCELLED -> Just DPT.Failed
      Payment.AUTO_REFUNDED -> Just DPT.Refunded
      _ -> Nothing

type AuthInfo = (Maybe (Id Domain.Types.Person.Person), Id Domain.Types.Merchant.Merchant)

-- | Pay to extend a paid parking booking. Creates an extension booking through the normal book flow; the stay ends later once it is paid.
postTicketBookingExtend :: AuthInfo -> Id DTB.TicketBookingService -> API.Types.UI.ParkingBooking.ParkingExtendReq -> Environment.Flow Kernel.External.Payment.Interface.Types.CreateOrderResp
postTicketBookingExtend auth bookingServiceId req = do
  row <- QTBS.findById bookingServiceId >>= fromMaybeM (InvalidRequest "Parking booking not found")
  booking <- QTB.findById row.ticketBookingId >>= fromMaybeM (InvalidRequest "Parking booking not found")
  chain@(root, _) <- TicketService.parkingChain row
  (_, stayEnd) <- fromMaybeM (InvalidRequest "Only a paid parking booking can be extended") (TicketService.parkingChainWindow chain)
  service <- QTicketService.findById root.ticketServiceId >>= fromMaybeM (TicketServiceNotFound root.ticketServiceId.getId)
  (businessHourId, category, peopleCategoryId) <-
    TicketService.parkingVehicleTypes service
      >>= fromMaybeM (InternalError $ "Vehicle type of this booking is no longer set up in zone " <> service.id.getId) . find (\(_, c, _) -> Just c.id == root.serviceCategoryId)
  tz <- TicketService.cityTimeZone booking.merchantOperatingCityId
  TicketService.postTicketPlacesBook auth booking.ticketPlaceId $
    TicketAPI.TicketBookingReq
      { visitDate = TWB.localDay tz stayEnd,
        ticketSubPlaceId = Nothing,
        services =
          [ TicketAPI.TicketBookingServicesReq
              { serviceId = service.id,
                businessHourId,
                categories = [TicketAPI.TicketBookingCategoryReq {categoryId = category.id, peopleCategories = [TicketAPI.TicketBookingPeopleCategoryReq {peopleCategoryId, numberOfUnits = 1}]}],
                startTime = Nothing,
                durationMinutes = Just req.durationMinutes,
                vehicleNumber = Nothing,
                extendsBookingServiceId = Just root.id,
                anySlot = Nothing
              }
          ]
      }

-- | End a running parking stay now and free its space. Reports the tariff for the time actually parked; nothing is refunded, as in ParkWise.
postTicketBookingStop :: AuthInfo -> Id DTB.TicketBookingService -> Environment.Flow API.Types.UI.ParkingBooking.ParkingStopResp
postTicketBookingStop (mbPersonId, _) bookingServiceId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  row <- QTBS.findById bookingServiceId >>= fromMaybeM (InvalidRequest "Parking booking not found")
  booking <- QTB.findById row.ticketBookingId >>= fromMaybeM (InvalidRequest "Parking booking not found")
  unless (booking.personId == personId) $ throwError $ InvalidRequest "Parking booking not found"
  chain@(root, paid) <- TicketService.parkingChain row
  (stayStart, stayEnd) <- fromMaybeM (InvalidRequest "Only a paid parking booking can be stopped") (TicketService.parkingChainWindow chain)
  now <- getCurrentTime
  when (stayStart > now) $ throwError $ InvalidRequest "Booking has not started yet"
  unless (stayEnd > now) $ throwError $ InvalidRequest "This booking has already ended"
  -- price the stop before shortening anything, so a missing tariff leaves the stay untouched
  service <- QTicketService.findById root.ticketServiceId >>= fromMaybeM (TicketServiceNotFound root.ticketServiceId.getId)
  (_, _, peopleCategoryId) <-
    TicketService.parkingVehicleTypes service
      >>= fromMaybeM (InternalError $ "Vehicle type of this booking is no longer set up in zone " <> service.id.getId) . find (\(_, c, _) -> Just c.id == root.serviceCategoryId)
  tz <- TicketService.cityTimeZone booking.merchantOperatingCityId
  tariff <- TicketService.parkingTariff peopleCategoryId (TWB.localDay tz stayStart)
  forM_ paid $ \r ->
    whenJust r.expiryDate $ \end ->
      when (end > now) $ QTBS.updateExpiryDateById (Just (max now (fromMaybe now r.startTime))) r.id
  pure
    API.Types.UI.ParkingBooking.ParkingStopResp
      { finalAmount = TWB.calculateFee tz tariff stayStart now,
        durationMinutes = ceiling (realToFrac (diffUTCTime now stayStart) / 60 :: Double)
      }

postTicketPlacesViolationsMedia :: AuthInfo -> Id DTP.TicketPlace -> IssueCommon.IssueMediaUploadReq -> Environment.Flow IssueCommon.IssueMediaUploadRes
postTicketPlacesViolationsMedia (mbPersonId, merchantId) placeId req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  place <- PV.citizenPlace personId placeId
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  PV.uploadMedia merchant place req

-- | A citizen's report is always a Warning with no fine; it needs a photo and the reporter's location.
postTicketPlacesViolationsReport :: AuthInfo -> Id DTP.TicketPlace -> API.Types.UI.ParkingBooking.ParkingViolationReportReq -> Environment.Flow API.Types.UI.ParkingBooking.ParkingViolationReportResp
postTicketPlacesViolationsReport (mbPersonId, merchantId) placeId req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  when (null req.mediaFileIds) $ throwError $ InvalidRequest "At least one photo is required"
  place <- PV.citizenPlace personId placeId
  violation <-
    PV.prepare merchantId place $
      PV.RaiseReq
        { serviceId = req.serviceId,
          vehicleNumber = req.vehicleNumber,
          violationType = DVV.Warning,
          vehicleType = req.vehicleType,
          mediaFileIds = req.mediaFileIds,
          location = Just req.location,
          source = DVV.Citizen,
          reporterId = personId.getId,
          reporterType = DDA.CustomerGenerated
        }
  PV.checkCitizenLimits personId place req.vehicleNumber
  PV.create violation
  pure API.Types.UI.ParkingBooking.ParkingViolationReportResp {violationId = violation.id.getId}

-- | The last 50 violations of the vehicles the rider parked (see "SharedLogic.ParkingViolation.covers" for how a violation is matched to a rider), newest first.
-- With 'days', a settled, rejected or warned one is listed only within that many days; one still to be dealt with is always listed.
-- unpaidOnly lists only the violations still to be dealt with.
getParkingViolations ::
  (Kernel.Prelude.Maybe (Id Domain.Types.Person.Person), Id Domain.Types.Merchant.Merchant) ->
  Kernel.Prelude.Maybe Int ->
  Kernel.Prelude.Maybe Int ->
  Kernel.Prelude.Maybe Int ->
  Kernel.Prelude.Maybe Bool ->
  Environment.Flow [API.Types.UI.ParkingBooking.ParkingRiderViolation]
getParkingViolations (mbPersonId, _) mbLimit mbOffset mbDays mbUnpaidOnly = do
  person <- riderOf mbPersonId
  now <- getCurrentTime
  entries <- PV.violationsOfRider person
  items <- catMaybes <$> mapM (violationView False now) entries
  let limit = max 1 . min 50 $ fromMaybe 50 mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
      withinDays days = (\item -> Towing.isOpenStage item.stage || item.reportedAt >= addUTCTime (negate $ fromIntegral (max 1 (min 365 days)) * nominalDay) now)
      listed :: API.Types.UI.ParkingBooking.ParkingRiderViolation -> Bool
      listed item
        | fromMaybe False mbUnpaidOnly = Towing.isOpenStage item.stage
        | otherwise = maybe True (\days -> withinDays days item) mbDays
  pure . Data.List.take limit . Data.List.drop offset $ filter listed items

-- | One violation with its detail: the stages reached, where it was picked up and, once delivered, the yard.
getParkingViolation ::
  (Kernel.Prelude.Maybe (Id Domain.Types.Person.Person), Id Domain.Types.Merchant.Merchant) ->
  Data.Text.Text ->
  Environment.Flow API.Types.UI.ParkingBooking.ParkingRiderViolation
getParkingViolation (mbPersonId, _) violationId = do
  person <- riderOf mbPersonId
  now <- getCurrentTime
  entry <- PV.violationOfRider person violationId
  violationView True now entry >>= fromMaybeM (InvalidRequest "Violation not found")

-- | Online payment of the rider's fine; the payment webhook marks it paid and the marshal or the agency then releases the vehicle.
postParkingViolationsPay ::
  (Kernel.Prelude.Maybe (Id Domain.Types.Person.Person), Id Domain.Types.Merchant.Merchant) ->
  Data.Text.Text ->
  Environment.Flow Kernel.External.Payment.Interface.Types.CreateOrderResp
postParkingViolationsPay (mbPersonId, _) violationId = do
  person <- riderOf mbPersonId
  entry <- PV.violationOfRider person violationId
  recovery <- entry.recovery & fromMaybeM (InvalidRequest "This violation has no fine to pay")
  Towing.payByRider person recovery

-- | Where a violation stands for the rider; Nothing when its recovery was cancelled.
violationStage :: PV.RiderViolation -> Maybe RiderAPI.ParkingViolationStage
violationStage entry = case entry.recovery of
  Just recovery -> Towing.stageOfRecovery recovery
  Nothing
    | entry.violation.violationType == DVV.Warning -> Just RiderAPI.Warned
    | otherwise -> Just $ case entry.alert.status of
      DARS.REJECTED -> RiderAPI.Rejected
      DARS.ACCEPTED -> RiderAPI.Approved -- approved, its recovery not made yet
      _ -> RiderAPI.Requested

-- | The stages a violation reached, with the time of each that the staff timed, oldest first.
violationSteps :: PV.RiderViolation -> [RiderAPI.ParkingViolationStep]
violationSteps entry =
  Data.List.sortOn (.time) $
    [RiderAPI.ParkingViolationStep {stage = RiderAPI.Requested, time = entry.alert.createdAt} | entry.violation.violationType /= DVV.Warning]
      <> [RiderAPI.ParkingViolationStep {stage = RiderAPI.Warned, time = entry.alert.createdAt} | entry.violation.violationType == DVV.Warning]
      <> [RiderAPI.ParkingViolationStep {stage = RiderAPI.Rejected, time = entry.alert.updatedAt} | entry.alert.status == DARS.REJECTED]
      <> maybe [] Towing.recoveryStepsOf entry.recovery

-- | The rider's view of a violation; Nothing for one whose recovery was cancelled. With the detail only when one violation is asked for.
violationView :: Bool -> UTCTime -> PV.RiderViolation -> Environment.Flow (Maybe RiderAPI.ParkingRiderViolation)
violationView withDetail now entry = forM (violationStage entry) $ \stage -> do
  mbPlace <- QTP.findById (Id entry.alert.requesteeId.getId)
  mbZone <- maybe (pure Nothing) (QTicketService.findById . Id) entry.violation.ticketServiceId
  let mbRecovery = entry.recovery
      delivered = maybe False (isJust . (.deliveredAt)) mbRecovery
      fineAmount = entry.violation.fineAmount
  pure
    RiderAPI.ParkingRiderViolation
      { violationId = entry.alert.id.getId,
        violationType = entry.violation.violationType,
        status = entry.alert.status,
        stage = stage,
        vehicleNumber = fromMaybe "" entry.alert.entityId,
        vehicleType = entry.violation.vehicleType,
        placeId = entry.alert.requesteeId.getId,
        placeName = (.name) <$> mbPlace,
        zoneName = (.service) <$> mbZone,
        fineAmount = fineAmount,
        feeLines = maybe [RiderAPI.ParkingViolationFeeLine {kind = RiderAPI.Fine, amount = fineAmount, quantity = Nothing} | fineAmount > 0] (`Towing.recoveryFeeLines` now) mbRecovery,
        reportedAt = entry.alert.createdAt,
        recovery = recoveryView <$> mbRecovery,
        detail =
          guard withDetail
            $> RiderAPI.ParkingViolationDetail
              { steps = violationSteps entry,
                pickupLat = (mbRecovery >>= (.pickupLat)) <|> ((.lat) <$> entry.violation.location),
                pickupLon = (mbRecovery >>= (.pickupLon)) <|> ((.lon) <$> entry.violation.location),
                yardName = guard delivered *> (mbRecovery >>= (.destinationName)),
                yardLat = guard delivered *> (mbRecovery >>= (.destinationLat)),
                yardLon = guard delivered *> (mbRecovery >>= (.destinationLon))
              }
      }
  where
    recoveryView :: DVR.VehicleRecovery -> RiderAPI.ParkingViolationRecovery
    recoveryView recovery =
      RiderAPI.ParkingViolationRecovery
        { recoveryId = recovery.id,
          recoveryType = recovery.recoveryType,
          status = recovery.status,
          paymentStatus = recovery.paymentStatus,
          amount = Towing.amountDue recovery now,
          payable = Towing.isPayable recovery,
          paidAt = recovery.paidAt <|> recovery.cashReceivedAt,
          closedAt = recovery.closedAt
        }

riderOf :: Maybe (Id SP.Person) -> Environment.Flow SP.Person
riderOf mbPersonId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
