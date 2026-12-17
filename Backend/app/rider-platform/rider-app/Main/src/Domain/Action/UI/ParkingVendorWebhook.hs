{-
  Copyright 2022-23, Juspay India Pvt Ltd
  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is
  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero
  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Booking webhook of an external parking vendor. The rider books and pays on the vendor's site and the vendor's server reports
-- each payment here; it is accepted only from the IPs listed for that vendor in the app config's @parkingVendors@, and only for a
-- zone whose @vendorId@ is that vendor. The zone gives the city.
-- An accepted event becomes a Booked parking booking with its ticket, at the vendor's amount and times.
module Domain.Action.UI.ParkingVendorWebhook
  ( VendorEvent (..),
    VendorBooking (..),
    VendorVehicle (..),
    VendorPayment (..),
    VendorPaymentStatus (..),
    WebhookResp (..),
    postWebhook,
    extensionContextOf,
  )
where

import qualified API.Types.UI.ParkingBooking as PB
import Control.Applicative ((<|>))
import Control.Monad.Trans.Except (runExceptT, throwE)
import qualified Data.Aeson as A
import qualified Data.List as DL
import qualified Data.Text as T
import Data.Time (utctDay)
import qualified Domain.Action.UI.Registration as DRegistration
import qualified Domain.Action.UI.TicketService as DTicketService
import qualified Domain.Types.BusinessHour as DBH
import qualified Domain.Types.Extra.TicketBooking as DTTBE
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ServiceCategory as DSC
import qualified Domain.Types.ServicePeopleCategory as DSPC
import qualified Domain.Types.TicketBooking as DTTB
import qualified Domain.Types.TicketBookingPeopleCategory as DTBPC
import qualified Domain.Types.TicketBookingService as DTBS
import qualified Domain.Types.TicketBookingServiceCategory as DTBSC
import qualified Domain.Types.TicketPlace as DTP
import qualified Domain.Types.TicketService as DTS
import Environment
import Kernel.External.Meta.Webhook (RawByteString (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.TimeWindowBooking as TWB
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.BusinessHour as QBH
import qualified Storage.Queries.MerchantOperatingCity as QMOC
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.ServiceCategory as QSC
import qualified Storage.Queries.ServicePeopleCategory as QSPC
import qualified Storage.Queries.TicketBooking as QTB
import qualified Storage.Queries.TicketBookingPeopleCategory as QTBPC
import qualified Storage.Queries.TicketBookingService as QTBS
import qualified Storage.Queries.TicketBookingServiceCategory as QTBSC
import qualified Storage.Queries.TicketPlace as QTP
import qualified Storage.Queries.TicketService as QTS
import Tools.Error
import Utils.Common.RateLimit (clientIpFromXff, ipMatchesEntry, lookupClientIpPositionFromRight)

data VendorEvent = VendorEvent
  { userId :: Text,
    booking :: VendorBooking,
    payment :: VendorPayment
  }
  deriving (Generic, Show, FromJSON)

data VendorBooking = VendorBooking
  { bookingId :: Text,
    parentBookingId :: Maybe Text,
    zoneId :: Text,
    description :: Maybe Text,
    startTime :: UTCTime,
    endTime :: UTCTime,
    vehicle :: Maybe VendorVehicle
  }
  deriving (Generic, Show, FromJSON)

data VendorVehicle = VendorVehicle
  { vehicleNumber :: Maybe Text,
    vehicleType :: Maybe Text
  }
  deriving (Generic, Show, FromJSON)

data VendorPayment = VendorPayment
  { transactionId :: Text,
    amount :: Text,
    currency :: Text,
    status :: VendorPaymentStatus,
    method :: Text,
    paidAt :: UTCTime
  }
  deriving (Generic, Show, FromJSON)

data VendorPaymentStatus = SUCCESS | FAILED
  deriving (Generic, Show, Eq, FromJSON)

-- | @saved@ (with the ticket's short id when paid), or @duplicate@ when a paid booking, or this failure, was already received.
data WebhookResp = WebhookResp
  { result :: Text,
    ticketId :: Maybe Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

postWebhook :: Text -> Maybe Text -> RawByteString -> Flow WebhookResp
postWebhook vendorId mbForwardedFor (RawByteString rawBody) = withLogTag ("ParkingVendorWebhook:" <> vendorId) $ do
  checkVendorIp vendorId mbForwardedFor
  event :: VendorEvent <- A.eitherDecode rawBody & fromEitherM (\err -> ParkingVendorRejected BadBody ("Webhook body is not a booking event: " <> T.pack err))
  -- the lock makes a retry racing the first delivery see it as a duplicate
  Redis.withWaitAndLockRedis ("ParkingVendorWebhook:Lock:" <> vendorId <> ":" <> event.booking.bookingId) 10 5000 $ do
    previous <- vendorBookings vendorId event.booking.bookingId
    -- a failed payment may be followed by a successful one for the same vendor booking
    let seen b = b.status == DTTBE.Booked || (b.status == DTTBE.Failed && event.payment.status == FAILED)
    if not (any seen previous)
      then record vendorId event
      else do
        logInfo $ "Duplicate event for vendor booking " <> event.booking.bookingId <> ", ignored"
        pure $ WebhookResp "duplicate" Nothing

checkVendorIp :: Text -> Maybe Text -> Flow ()
checkVendorIp vendorId mbForwardedFor = do
  position <- liftIO lookupClientIpPositionFromRight
  vendors <- asks (.parkingVendors)
  let allowedIps = maybe [] (.allowedIps) $ DL.find ((== vendorId) . (.vendorId)) vendors
      mbCallerIp = clientIpFromXff position [] =<< mbForwardedFor
  unless (any (\ip -> any (ipMatchesEntry ip) allowedIps) mbCallerIp) $ do
    logWarning $ "Webhook call refused, x-forwarded-for: " <> fromMaybe "(none)" mbForwardedFor
    throwError ParkingVendorIpNotAllowed

-- | Signed into the vendor's extension page by @makeSignature@: only the rider's own paid booking that has not ended.
extensionContextOf :: Id DP.Person -> Text -> Text -> Flow DRegistration.ExtendContext
extensionContextOf personId vendorId vendorBookingId = do
  bookings <- filter ((== DTTBE.Booked) . (.status)) <$> riderBookings personId vendorId vendorBookingId
  stay <- listToMaybe . concat <$> mapM stayOf bookings >>= fromMaybeM (InvalidRequest "There is no booking of yours with this id to extend")
  case stay.status of
    PB.Ended -> throwError $ InvalidRequest "This booking has already ended and can't be extended"
    _ -> pure DRegistration.ExtendContext {bookingId = vendorBookingId}

riderBookings :: Id DP.Person -> Text -> Text -> Flow [DTTB.TicketBooking]
riderBookings personId vendorId vendorBookingId =
  filter ((== personId) . (.personId)) <$> vendorBookings vendorId vendorBookingId

vendorBookings :: Text -> Text -> Flow [DTTB.TicketBooking]
vendorBookings vendorId vendorBookingId =
  filter ((== Just (bookedBy vendorId)) . (.ticketBookedBy)) <$> QTB.findAllByVendorBookingId (Just vendorBookingId)

bookedBy :: Text -> Text
bookedBy vendorId = "vendor:" <> vendorId

-- | A booking's stay; for an extension, the stay it extends (whose end and amount include it).
stayOf :: DTTB.TicketBooking -> Flow [PB.ParkingStayResp]
stayOf booking = do
  services <- QTBS.findAllByBookingId booking.id
  mbStayBooking <- case mapMaybe (.parentBookingServiceId) services of
    rootId : _ -> QTBS.findById rootId >>= maybe (pure Nothing) (QTB.findById . (.ticketBookingId))
    [] -> pure (Just booking)
  case mbStayBooking of
    Nothing -> pure []
    Just stayBooking -> QTP.findById stayBooking.ticketPlaceId >>= maybe (pure []) (DTicketService.parkingStaysOf stayBooking)

data Target = Target
  { person :: DP.Person,
    city :: DMOC.MerchantOperatingCity,
    riderConfig :: DRC.RiderConfig,
    place :: DTP.TicketPlace,
    zone :: DTS.TicketService,
    businessHour :: DBH.BusinessHour,
    category :: DSC.ServiceCategory,
    price :: Price,
    vehicleNumber :: Text,
    parentService :: Maybe (Id DTBS.TicketBookingService)
  }

record :: Text -> VendorEvent -> Flow WebhookResp
record vendorId event =
  resolve vendorId event >>= \case
    Left problem -> do
      let msg = "Vendor booking " <> event.booking.bookingId <> " not recorded (" <> show (fst problem) <> "): " <> snd problem
      -- a paid one needs a person to look at it, since the rider has already paid the vendor
      if paid then logError msg else logWarning msg
      throwError $ ParkingVendorRejected (fst problem) (snd problem)
    Right target -> do
      ticketShortId <- createBooking vendorId event target
      pure $ WebhookResp "saved" (if paid then Just ticketShortId else Nothing)
  where
    paid = event.payment.status == SUCCESS

resolve :: Text -> VendorEvent -> Flow (Either (ParkingVendorProblem, Text) Target)
resolve vendorId event = runExceptT $ do
  let b = event.booking
      p = event.payment
  currency <- maybe (throwE (BadCurrency, "unknown currency " <> p.currency)) pure (readMaybe (T.unpack p.currency))
  amount <- case readMaybe (T.unpack p.amount) :: Maybe Double of
    Just a | a > 0 && not (isInfinite a) -> pure (realToFrac a)
    _ -> throwE (BadAmount, "amount " <> p.amount <> " is not a positive number")
  unless (b.endTime > b.startTime) $ throwE (BadTime, "endTime is not after startTime")
  vehicleNumber <- maybe (throwE (NoVehicleNumber, "no vehicle number")) (pure . T.toUpper . T.filter (/= ' ')) ((.vehicleNumber) =<< b.vehicle)
  vehicleType <- maybe (throwE (NoVehicleType, "no vehicle type")) pure ((.vehicleType) =<< b.vehicle)
  (place, zone) <- lift (findZone b.zoneId) >>= maybe (throwE (UnknownZone, "unknown parking zone " <> b.zoneId)) pure
  unless (zone.vendorId == Just vendorId) $ throwE (ZoneNotOfVendor, "zone " <> b.zoneId <> " is not booked through vendor " <> vendorId)
  city <- lift (QMOC.findById place.merchantOperatingCityId) >>= maybe (throwE (UnknownCity, "unknown city")) pure
  riderConfig <- lift $ getConfig (RiderConfigDimensions {merchantOperatingCityId = city.id.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist city.id.getId)
  person <- lift (QP.findById (Id event.userId)) >>= maybe (throwE (UnknownUser, "unknown user " <> event.userId)) pure
  unless (person.merchantId == city.merchantId) $ throwE (UserNotOfMerchant, "user " <> event.userId <> " is not of this city's merchant")
  parentRow <- forM b.parentBookingId $ \parentId -> do
    parents <- filter (\pb -> pb.personId == person.id && pb.status == DTTBE.Booked) <$> lift (vendorBookings vendorId parentId)
    services <- lift $ concat <$> mapM (QTBS.findAllByBookingId . (.id)) parents
    parentRow <- maybe (throwE (UnknownParentBooking, "unknown parent booking " <> parentId)) pure (listToMaybe services)
    unless (parentRow.ticketServiceId == zone.id) $ throwE (ParentInOtherZone, "zone " <> b.zoneId <> " is not the zone of parent booking " <> parentId)
    pure parentRow
  -- extensions all hang off the original stay's row, so an extension of an extension points at that root too
  let parentService = (\r -> fromMaybe r.id r.parentBookingServiceId) <$> parentRow
      hold = TWB.parkingHoldSeconds (riderConfig.parkingConfig >>= (.holdSeconds))
      noVehicleType = (UnknownVehicleTypeForZone, "zone " <> b.zoneId <> " has no vehicle type " <> vehicleType)
  (businessHour, category) <- case (.serviceCategoryId) =<< parentRow of
    -- an extension stays in its stay's bay
    Just parentCategoryId -> do
      found <- lift (zoneCategories zone) >>= maybe (throwE noVehicleType) pure . DL.find ((== parentCategoryId) . (.id) . snd)
      unless (DTicketService.categoryVehicleType (snd found) == vehicleType) $ throwE (VehicleTypeNotOfParent, "vehicle type " <> vehicleType <> " is not the parent booking's")
      pure found
    Nothing -> lift (findCategory zone vehicleType hold b.startTime b.endTime) >>= maybe (throwE noVehicleType) pure
  pure Target {price = mkPrice (Just currency) amount, ..}

-- | The parking zone (a time-window service of a parking place) with this id.
findZone :: Text -> Flow (Maybe (DTP.TicketPlace, DTS.TicketService))
findZone zoneId = runMaybeT $ do
  zone <- MaybeT $ QTS.findById (Id zoneId)
  guard (zone.bookingMode == DTS.TimeWindow)
  place <- MaybeT $ QTP.findById (Id zone.placesId)
  guard (place.placeType == DTP.Parking)
  pure (place, zone)

zoneCategories :: DTS.TicketService -> Flow [(DBH.BusinessHour, DSC.ServiceCategory)]
zoneCategories zone = do
  hours <- catMaybes <$> mapM QBH.findById zone.businessHours
  fmap concat . forM hours $ \hour ->
    fmap (hour,) . catMaybes <$> mapM QSC.findById hour.categoryId

-- | The zone's category for this vehicle type. In a slot-level zone, the first bay by name free for the stay, else the first bay:
-- the rider has already paid the vendor, so the stay is recorded either way.
findCategory :: DTS.TicketService -> Text -> NominalDiffTime -> UTCTime -> UTCTime -> Flow (Maybe (DBH.BusinessHour, DSC.ServiceCategory))
findCategory zone vehicleType hold start end = do
  matching <- DL.sortOn ((.name) . snd) . filter ((== vehicleType) . DTicketService.categoryVehicleType . snd) <$> zoneCategories zone
  case matching of
    _ : _ : _ -> do
      now <- getCurrentTime
      rows <- QTBS.findTimeWindowOverlapping zone.id start end
      pure $ TWB.firstWithRoom start end [(pair, c.availableSeats, DTicketService.holdingWindows c.id hold now rows) | pair@(_, c) <- matching] <|> listToMaybe matching
    _ -> pure (listToMaybe matching)

-- | The booking, its zone booking (the ticket), the vehicle type and one unit: Booked/Confirmed when paid, else Failed.
createBooking :: Text -> VendorEvent -> Target -> Flow Text
createBooking vendorId event Target {..} = do
  now <- getCurrentTime
  bookingId <- generateGUID
  bookingShortId <- generateShortId
  serviceId <- generateGUID
  serviceShortId <- generateShortId
  categoryRowId <- generateGUID
  unitRowId <- generateGUID
  let paid = event.payment.status == SUCCESS
      visitDate = utctDay (addUTCTime (secondsToNominalDiffTime riderConfig.timeDiffFromUtc) event.booking.startTime)
  mbPeopleCategory <- maybe (pure Nothing) (`QSPC.findServicePeopleCategoryById` visitDate) (listToMaybe category.peopleCategory)
  let unitName = maybe category.name (.name) mbPeopleCategory
      merchantId = Just person.merchantId
      cityId = city.id
  QTBPC.create
    DTBPC.TicketBookingPeopleCategory
      { id = unitRowId,
        name = unitName,
        numberOfUnits = 1,
        numberOfUnitsCancelled = Nothing,
        amountToRefund = Nothing,
        peopleCategoryId = (.id) <$> mbPeopleCategory,
        pricePerUnit = price,
        ticketBookingServiceCategoryId = categoryRowId,
        vendorSplitDetails = Nothing,
        merchantId,
        merchantOperatingCityId = Just cityId,
        createdAt = now,
        updatedAt = now
      }
  QTBSC.create
    DTBSC.TicketBookingServiceCategory
      { id = categoryRowId,
        name = category.name,
        ticketBookingServiceId = serviceId,
        bookedSeats = 1,
        amount = price,
        serviceCategoryId = Just category.id.getId,
        merchantId,
        merchantOperatingCityId = Just cityId,
        createdAt = now,
        updatedAt = now,
        cancelledSeats = Nothing,
        eventCancelledBy = Nothing,
        amountToRefund = Nothing,
        visitDate = Just visitDate,
        btype = Just businessHour.btype,
        vendorSplitDetails = Nothing
      }
  QTBS.create
    DTBS.TicketBookingService
      { id = serviceId,
        shortId = serviceShortId,
        ticketBookingId = bookingId,
        ticketServiceId = zone.id,
        amount = price,
        btype = businessHour.btype,
        bHourId = Just businessHour.id,
        status = if paid then DTBS.Confirmed else DTBS.Failed,
        verificationCount = 0,
        expiryDate = Just event.booking.endTime,
        merchantId,
        merchantOperatingCityId = cityId,
        createdAt = now,
        updatedAt = now,
        visitDate = Just visitDate,
        bookedSeats = 1,
        cancelledSeats = Nothing,
        vendorSplitDetails = Nothing,
        assignmentId = Nothing,
        startTime = Just event.booking.startTime,
        vehicleNumber = Just vehicleNumber,
        parentBookingServiceId = parentService,
        serviceCategoryId = Just category.id
      }
  QTB.create
    DTTB.TicketBooking
      { id = bookingId,
        shortId = bookingShortId,
        merchantOperatingCityId = cityId,
        ticketPlaceId = place.id,
        ticketSubPlaceId = zone.subPlaceId,
        personId = person.id,
        amount = price,
        visitDate,
        status = if paid then DTTBE.Booked else DTTBE.Failed,
        createdAt = now,
        updatedAt = now,
        bookedSeats = 1,
        cancelledSeats = Nothing,
        vendorSplitDetails = Nothing,
        blockExpirationTime = Nothing,
        peopleTicketQuantity = Just [DTTB.PeopleTicketQuantity {name = unitName, bookedSeats = 1}],
        paymentMethod = Just DTTBE.ONLINE,
        ticketBookedBy = Just (bookedBy vendorId),
        vendorBookingId = Just event.booking.bookingId,
        merchantId
      }
  logInfo $ "Vendor booking " <> event.booking.bookingId <> " (" <> show event.payment.status <> ") saved as booking " <> bookingShortId.getShortId <> ", ticket " <> serviceShortId.getShortId
  pure serviceShortId.getShortId
