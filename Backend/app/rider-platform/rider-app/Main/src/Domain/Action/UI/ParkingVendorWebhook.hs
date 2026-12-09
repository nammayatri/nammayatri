{-
  Copyright 2022-23, Juspay India Pvt Ltd
  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is
  distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
  FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero
  General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Booking webhook of an external parking vendor. The rider opens the vendor's site in a webview (signed in with NY's
-- @makeSignature@ envelope), books and pays there, and the vendor's server reports each successful payment here.
--
-- The webhook is not signed: the vendor's server is recognised by its IP ('checkVendorIp'). NY's own signature is used only
-- when the webview opens the vendor's site (the @makeSignature@ envelope, which the vendor verifies).
--
-- An accepted event becomes a Booked parking booking with its ticket (the same rows an in-app booking has), so the ticket
-- shows in the rider's app and the marshal verifies it at the desk as usual. The vendor's ids, transaction and payment
-- method are kept on the booking (@ticket_booking.vendor_*@). The vendor's amount and times are kept as sent: NY's own
-- price, duration and capacity rules are not applied, since the vendor has already taken the money. An event that can't be
-- booked (unknown user, zone or vehicle type, not an online payment) is answered 400 with the reason, and logged.
module Domain.Action.UI.ParkingVendorWebhook
  ( VendorEvent (..),
    VendorBooking (..),
    VendorVehicle (..),
    VendorPayment (..),
    WebhookResp (..),
    VendorBookingStatusResp (..),
    postWebhook,
    getVendorBookingStatus,
    extensionContextOf,
  )
where

import qualified API.Types.UI.ParkingBooking as PB
import Control.Monad.Trans.Except (runExceptT, throwE)
import qualified Data.Aeson as A
import qualified Data.List as DL
import qualified Data.Text as T
import Data.Time (utctDay)
import qualified Domain.Action.UI.Registration as DRegistration
import qualified Domain.Action.UI.TicketService as DTicketService
import qualified Domain.Types.BusinessHour as DBH
import qualified Domain.Types.Extra.TicketBooking as DTTBE
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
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

-- * The event, as in the vendor contract

data VendorEvent = VendorEvent
  { userId :: Text,
    booking :: VendorBooking,
    payment :: VendorPayment
  }
  deriving (Generic, Show, FromJSON)

data VendorBooking = VendorBooking
  { bookingId :: Text,
    parentBookingId :: Maybe Text,
    slotID :: Text,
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
    status :: Text,
    method :: Text,
    paidAt :: UTCTime
  }
  deriving (Generic, Show, FromJSON)

-- | @saved@: booking made (with its ticket's short id); @duplicate@: already received.
data WebhookResp = WebhookResp
  { result :: Text,
    ticketId :: Maybe Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

-- | Only online payments are taken through a vendor.
onlineMethods :: [Text]
onlineMethods = ["UPI", "CARD"]

postWebhook :: Text -> Maybe Text -> RawByteString -> Flow WebhookResp
postWebhook vendorId mbForwardedFor (RawByteString rawBody) = withLogTag ("ParkingVendorWebhook:" <> vendorId) $ do
  checkVendorIp vendorId mbForwardedFor
  event :: VendorEvent <- A.eitherDecode rawBody & fromEitherM (\err -> InvalidRequest $ "Webhook body is not a booking event: " <> T.pack err)
  -- One event of a vendor booking at a time, so a retry racing the first delivery is still seen as a duplicate.
  Redis.withWaitAndLockRedis ("ParkingVendorWebhook:Lock:" <> vendorId <> ":" <> event.booking.bookingId) 10 5000 $ do
    previous <- QTB.findByVendorBooking (Just vendorId) (Just event.booking.bookingId)
    if any ((== Just event.payment.transactionId) . (.vendorTransactionId)) previous
      then do
        logInfo $ "Duplicate event for vendor booking " <> event.booking.bookingId <> ", ignored"
        pure $ WebhookResp "duplicate" Nothing
      else record vendorId event

-- | Lets only the vendor's servers call the webhook.
--
-- TEMPORARY: every IP is allowed until the vendor shares its server IPs; NOT safe for production, since anyone who knows the
-- URL could then report a paid booking. Before production: list the vendor's IPs in the environment variable
-- @PARKING_VENDOR_ALLOWED_IPS_<VENDOR ID in upper case>@ (comma separated), take the caller's IP from @x-forwarded-for@ with
-- 'Utils.Common.RateLimit.clientIpFromXff' (at the same position from the right as the gateway's rate limiter), and answer
-- 401 to any other IP. Meanwhile the forwarded addresses are logged on every call, so the vendor's real IPs can be read there.
checkVendorIp :: Text -> Maybe Text -> Flow ()
checkVendorIp _vendorId mbForwardedFor =
  logInfo $ "Webhook call, x-forwarded-for: " <> fromMaybe "(none)" mbForwardedFor

-- * The rider app asking for its vendor booking

-- | @Pending@ while the vendor's webhook has not reached us yet (the app shows "please wait" and asks again); @Booked@ with
-- the parking stay once it has (the same stay the parking bookings list gives, so the app opens the ticket from it).
data VendorBookingStatusResp = VendorBookingStatusResp
  { status :: Text,
    stay :: Maybe PB.ParkingStayResp
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

-- | The rider's own booking for a vendor booking id. For an extension, the stay it extends (whose end and amount include it).
-- Someone else's booking answers Pending, the same as one not received yet, so it reveals nothing.
getVendorBookingStatus :: Text -> Text -> (Id DP.Person, Id DM.Merchant) -> Flow VendorBookingStatusResp
getVendorBookingStatus vendorId vendorBookingId (personId, _) = do
  bookings <- filter ((== personId) . (.personId)) <$> QTB.findByVendorBooking (Just vendorId) (Just vendorBookingId)
  mbStay <- fmap (listToMaybe . catMaybes) . forM bookings $ \booking -> do
    services <- QTBS.findAllByBookingId booking.id
    -- an extension's row points at the stay it extends; that stay's booking is the one to show
    stayBooking <- case mapMaybe (.parentBookingServiceId) services of
      parentServiceId : _ -> do
        mbParent <- QTBS.findById parentServiceId
        maybe (pure Nothing) (QTB.findById . (.ticketBookingId)) mbParent
      [] -> pure (Just booking)
    case stayBooking of
      Nothing -> pure Nothing
      Just b -> do
        mbPlace <- QTP.findById b.ticketPlaceId
        maybe (pure Nothing) (fmap listToMaybe . DTicketService.parkingStaysOf b) mbPlace
  pure $ maybe (VendorBookingStatusResp "Pending" Nothing) (VendorBookingStatusResp "Booked" . Just) mbStay

-- | What the vendor is told when the rider extends a booking made at the vendor, signed with the rider's details: the rider's own
-- booking, not yet ended (a stay that has not started can be extended too; the extension continues from its end). Anything else is
-- refused, so the vendor is never asked to extend someone else's booking.
extensionContextOf :: Id DP.Person -> Text -> Text -> Flow DRegistration.ExtendContext
extensionContextOf personId vendorId vendorBookingId = do
  bookings <- filter ((== personId) . (.personId)) <$> QTB.findByVendorBooking (Just vendorId) (Just vendorBookingId)
  stays <- fmap concat . forM bookings $ \booking -> do
    mbPlace <- QTP.findById booking.ticketPlaceId
    maybe (pure []) (DTicketService.parkingStaysOf booking) mbPlace
  case stays of
    [] -> throwError $ InvalidRequest "There is no booking of yours with this id to extend"
    stay : _ -> do
      case stay.status of
        PB.Ended -> throwError $ InvalidRequest "This booking has already ended and can't be extended"
        PB.PendingPayment -> throwError $ InvalidRequest "This booking is not paid yet"
        _ -> pure ()
      pure
        DRegistration.ExtendContext
          { bookingId = vendorBookingId,
            zone = stay.zoneName,
            vehicleNumber = stay.vehicleNumber,
            vehicleType = stay.vehicleType,
            startTime = stay.startTime,
            endTime = stay.endTime
          }

-- * Turning the event into a booking

-- | What the event resolves to on our side, or why it can't be booked.
data Target = Target
  { person :: DP.Person,
    city :: DMOC.MerchantOperatingCity,
    place :: DTP.TicketPlace,
    zone :: DTS.TicketService,
    businessHour :: DBH.BusinessHour,
    category :: DSC.ServiceCategory,
    amount :: HighPrecMoney,
    vehicleNumber :: Text,
    parentService :: Maybe (Id DTBS.TicketBookingService)
  }

record :: Text -> VendorEvent -> Flow WebhookResp
record vendorId event =
  resolve vendorId event >>= \case
    Left problem -> do
      logWarning $ "Vendor booking " <> event.booking.bookingId <> " not booked: " <> problem
      throwError $ InvalidRequest problem
    Right target -> do
      ticketShortId <- createBooking vendorId event target
      pure $ WebhookResp "saved" (Just ticketShortId)

resolve :: Text -> VendorEvent -> Flow (Either Text Target)
resolve vendorId event = runExceptT $ do
  let b = event.booking
      p = event.payment
  unless (p.status == "SUCCESS") $ throwE ("payment status is " <> p.status)
  unless (p.method `elem` onlineMethods) $ throwE ("payment method " <> p.method <> " is not online (UPI or CARD)")
  unless (p.currency == "INR") $ throwE ("currency " <> p.currency <> " is not INR")
  amount <- maybe (throwE $ "amount " <> p.amount <> " is not a number") (pure . realToFrac) (readMaybe (T.unpack p.amount) :: Maybe Double)
  unless (b.endTime > b.startTime) $ throwE "endTime is not after startTime"
  vehicleNumber <- maybe (throwE "no vehicle number") (pure . T.toUpper . T.filter (/= ' ')) ((.vehicleNumber) =<< b.vehicle)
  vehicleType <- maybe (throwE "no vehicle type") pure ((.vehicleType) =<< b.vehicle)
  person <- lift (QP.findById (Id event.userId)) >>= maybe (throwE $ "unknown user " <> event.userId) pure
  (city, place, zone) <- lift (findZone person b.slotID) >>= either throwE pure
  (businessHour, category) <- lift (findCategory zone vehicleType) >>= maybe (throwE $ "zone " <> b.slotID <> " has no vehicle type " <> vehicleType) pure
  parentService <- case b.parentBookingId of
    Nothing -> pure Nothing
    Just parentId -> do
      parents <- lift $ QTB.findByVendorBooking (Just vendorId) (Just parentId)
      services <- lift $ concat <$> mapM (QTBS.findAllByBookingId . (.id)) parents
      maybe (throwE $ "unknown parent booking " <> parentId) (pure . Just . (.id)) (listToMaybe services)
  pure Target {..}

-- | The parking zone named exactly @slotId@ (the same name the rider app matches to open the vendor's site), in any city of
-- the rider's merchant; failing that, the only zone of a parking cluster with that name.
findZone :: DP.Person -> Text -> Flow (Either Text (DMOC.MerchantOperatingCity, DTP.TicketPlace, DTS.TicketService))
findZone person slotId = do
  cities <- QMOC.findAllByMerchantId person.merchantId
  candidates <- fmap concat . forM cities $ \city -> do
    places <- filter ((== DTP.Parking) . (.placeType)) <$> QTP.getTicketPlaces city.id
    forM places $ \place -> do
      zones <- filter ((== DTS.TimeWindow) . (.bookingMode)) <$> QTS.getTicketServicesByPlaceId place.id.getId
      pure (city, place, zones)
  let byZoneName = [(city, place, zone) | (city, place, zones) <- candidates, zone <- zones, zone.service == slotId]
      byClusterName = [(city, place, zones) | (city, place, zones) <- candidates, place.name == slotId]
  pure $ case (byZoneName, byClusterName) of
    ([match], _) -> Right match
    (_ : _ : _, _) -> Left ("more than one parking zone is named " <> slotId)
    ([], [(city, place, [zone])]) -> Right (city, place, zone)
    ([], [(_, _, _ : _ : _)]) -> Left ("cluster " <> slotId <> " has more than one zone; name the zone instead")
    ([], _ : _ : _) -> Left ("more than one parking cluster is named " <> slotId)
    _ -> Left ("unknown parking zone " <> slotId)

-- | The zone's vehicle type named exactly as sent (e.g. 4W, 2W), with the business hour that carries it.
findCategory :: DTS.TicketService -> Text -> Flow (Maybe (DBH.BusinessHour, DSC.ServiceCategory))
findCategory zone vehicleType = do
  hours <- catMaybes <$> mapM QBH.findById zone.businessHours
  pairs <- fmap concat . forM hours $ \hour ->
    fmap (hour,) . catMaybes <$> mapM QSC.findById hour.categoryId
  pure $ DL.find ((== vehicleType) . (.name) . snd) pairs

-- | The booking, its zone booking (the ticket), the vehicle type and one unit, all Booked/Confirmed.
createBooking :: Text -> VendorEvent -> Target -> Flow Text
createBooking vendorId event Target {..} = do
  now <- getCurrentTime
  bookingId <- generateGUID
  bookingShortId <- generateShortId
  serviceId <- generateGUID
  serviceShortId <- generateShortId
  categoryRowId <- generateGUID
  unitRowId <- generateGUID
  let price = mkPrice (Just INR) amount
      -- The visit day is the IST day the stay starts on.
      visitDate = utctDay (addUTCTime 19800 event.booking.startTime)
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
        status = DTBS.Confirmed,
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
        status = DTTBE.Booked,
        createdAt = now,
        updatedAt = now,
        bookedSeats = 1,
        cancelledSeats = Nothing,
        vendorSplitDetails = Nothing,
        blockExpirationTime = Nothing,
        peopleTicketQuantity = Just [DTTB.PeopleTicketQuantity {name = unitName, bookedSeats = 1}],
        paymentMethod = Just DTTBE.ONLINE,
        ticketBookedBy = Just ("vendor:" <> vendorId),
        vendorId = Just vendorId,
        vendorBookingId = Just event.booking.bookingId,
        vendorTransactionId = Just event.payment.transactionId,
        vendorPaymentMethod = Just event.payment.method,
        merchantId
      }
  logInfo $ "Vendor booking " <> event.booking.bookingId <> " saved as booking " <> bookingShortId.getShortId <> ", ticket " <> serviceShortId.getShortId
  pure serviceShortId.getShortId
