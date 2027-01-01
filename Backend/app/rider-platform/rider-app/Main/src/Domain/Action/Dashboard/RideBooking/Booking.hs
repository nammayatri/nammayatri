module Domain.Action.Dashboard.RideBooking.Booking
  ( postBookingStatus,
    getBookingList,
    getBookingBooking,
    postBookingShareInvoice,
    getBookingInvoice,
    getBookingSearch,
    getBookingAgentL1List,
    getBookingAgentL2List,
  )
where

import qualified API.Types.Dashboard.RideBooking.Booking as DBT
import qualified Data.Text as T
import qualified "this" Domain.Action.UI.Booking
import qualified "this" Domain.Types.Booking
import qualified "this" Domain.Types.Booking.API
import qualified Domain.Types.BookingStatus
import qualified Domain.Types.Merchant
import qualified "lib-dashboard" Domain.Types.Person as DDashboardPerson
import qualified "this" Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions (runInDashboardDb)
import Kernel.External.Encryption (getDbHash)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import qualified SharedLogic.DisplayBookingId as DBI
import qualified SharedLogic.InvoiceShare as InvoiceShare
import SharedLogic.Merchant (findMerchantByShortId)
import "lib-dashboard" Storage.Beam.SchemaInstances ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Booking as SQB
import qualified Storage.Queries.Person as QPerson
import qualified "lib-dashboard" Storage.Queries.Person as QDashboardPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields

postBookingStatus ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.Booking.Booking ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Environment.Flow Domain.Types.Booking.API.BookingAPIEntity
postBookingStatus merchantShortId _opCity bookingId personId = do
  m <- findMerchantByShortId merchantShortId
  bookingAPIEntity <- Domain.Action.UI.Booking.bookingStatus bookingId (personId, m.id) Nothing
  booking <- SQB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  withDashboardAgentName booking bookingAPIEntity

-- Unauthenticated (public invoice page), so it only looks up by ride short id.
-- Phone and OTP lookups live behind dashboard auth in 'getBookingSearch'.
getBookingBooking ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Environment.Flow Domain.Types.Booking.API.BookingAPIEntity
getBookingBooking merchantShortId _opCity searchValue = do
  apiRateLimitOptions <- asks (.apiRateLimitOptions)
  checkSlidingWindowLimitWithOptions ("booking-search-" <> searchValue) apiRateLimitOptions
  m <- findMerchantByShortId merchantShortId
  ride <- QRide.findRideByRideShortId (Kernel.Types.Id.ShortId searchValue) >>= fromMaybeM (BookingNotFound searchValue)
  booking <- SQB.findById ride.bookingId >>= fromMaybeM (BookingNotFound searchValue)
  Domain.Action.UI.Booking.bookingStatus booking.id (booking.riderId, m.id) Nothing
    >>= withDashboardAgentName booking

postBookingShareInvoice ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.Booking.Booking ->
  Environment.Flow DBT.ShareInvoiceResp
postBookingShareInvoice merchantShortId _opCity bookingId = do
  m <- findMerchantByShortId merchantShortId
  booking <- SQB.findById bookingId >>= fromMaybeM (BookingNotFound bookingId.getId)
  unless (booking.merchantId == m.id) $ throwError (BookingNotFound bookingId.getId)
  settings <- InvoiceShare.getInvoiceShareSettings booking.merchantOperatingCityId
  (shareCode, expiresAt) <- InvoiceShare.createInvoiceShareCode settings booking.id
  pure DBT.ShareInvoiceResp {code = shareCode, expiresAt = expiresAt, validityDays = settings.validityDays}

getBookingInvoice ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Environment.Flow Domain.Types.Booking.API.BookingAPIEntity
getBookingInvoice merchantShortId _opCity shareCode = do
  apiRateLimitOptions <- asks (.apiRateLimitOptions)
  checkSlidingWindowLimitWithOptions ("invoice-share-" <> shareCode) apiRateLimitOptions
  m <- findMerchantByShortId merchantShortId
  bookingId <- InvoiceShare.findBookingIdByInvoiceShareCode shareCode >>= fromMaybeM (BookingNotFound shareCode)
  booking <- SQB.findById bookingId >>= fromMaybeM (BookingNotFound shareCode)
  Domain.Action.UI.Booking.bookingStatus booking.id (booking.riderId, m.id) Nothing

getBookingSearch ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe DBT.BookingSearchType ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Environment.Flow Domain.Types.Booking.API.BookingAPIEntity
getBookingSearch merchantShortId opCity searchValue mbSearchType mbMobileCountryCode = do
  apiRateLimitOptions <- asks (.apiRateLimitOptions)
  checkSlidingWindowLimitWithOptions ("booking-search-" <> searchValue) apiRateLimitOptions
  m <- findMerchantByShortId merchantShortId
  booking <- case fromMaybe DBT.BOOKING_ID mbSearchType of
    DBT.BOOKING_ID -> findByDisplayOrRawId searchValue
    DBT.PHONE -> findByPhone m (fromMaybe "+91" mbMobileCountryCode) searchValue
    DBT.OTP -> findByRideOtp m searchValue
  Domain.Action.UI.Booking.bookingStatus booking.id (booking.riderId, m.id) Nothing
    >>= withDashboardAgentName booking
  where
    findByPhone m countryCode phone = do
      phoneHash <- getDbHash phone
      person <- QPerson.findByMobileNumberAndMerchantId countryCode phoneHash m.id >>= fromMaybeM (PersonNotFound phone)
      SQB.findLatestSelfAndPartyBookingByRiderId person.id >>= fromMaybeM (BookingNotFound phone)

    findByRideOtp m otpVal = do
      merchantOpCity <-
        CQMOC.findByMerchantShortIdAndCity merchantShortId opCity
          >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
      SQB.findByOtpAndMerchantAndCity otpVal m.id merchantOpCity.id
        >>= fromMaybeM (BookingNotFound otpVal)

withDashboardAgentName :: Domain.Types.Booking.Booking -> Domain.Types.Booking.API.BookingAPIEntity -> Environment.Flow Domain.Types.Booking.API.BookingAPIEntity
withDashboardAgentName booking bookingAPIEntity = do
  mbAgent <- case booking.dashboardAgentId of
    Nothing -> pure Nothing
    Just agentId -> do
      result <- withTryCatch "withDashboardAgentName" $ runInDashboardDb (QDashboardPerson.findById (Kernel.Types.Id.Id agentId))
      case result of
        Right agent -> pure agent
        Left err -> do
          logError $ "Could not read dashboard agent " <> agentId <> ": " <> show err
          pure Nothing
  pure bookingAPIEntity {Domain.Types.Booking.API.dashboardAgentName = agentName <$> mbAgent}
  where
    agentName :: DDashboardPerson.Person -> Kernel.Prelude.Text
    agentName agent = T.strip (agent.firstName <> " " <> agent.lastName)

findByDisplayOrRawId :: Kernel.Prelude.Text -> Environment.Flow Domain.Types.Booking.Booking
findByDisplayOrRawId code = do
  mbBookingIdFromDisplay <- DBI.findBookingIdByDisplayId code
  let bookingId = fromMaybe (Kernel.Types.Id.Id code) mbBookingIdFromDisplay
  SQB.findById bookingId >>= fromMaybeM (BookingNotFound code)

getBookingList ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Kernel.Prelude.Maybe EulerHS.Prelude.Integer ->
  Kernel.Prelude.Maybe EulerHS.Prelude.Integer ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Domain.Types.BookingStatus.BookingStatus ->
  Environment.Flow Domain.Action.UI.Booking.BookingListRes
getBookingList merchantShortId _opCity personId mbLimit mbOffset mbOnlyActive bookingStatus = do
  m <- findMerchantByShortId merchantShortId
  Domain.Action.UI.Booking.bookingList (Just personId, m.id) Nothing False mbLimit mbOffset mbOnlyActive bookingStatus Nothing Nothing Nothing [] Nothing Nothing

getBookingAgentL1List ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe EulerHS.Prelude.Integer ->
  Kernel.Prelude.Maybe EulerHS.Prelude.Integer ->
  Kernel.Prelude.Maybe Domain.Types.BookingStatus.BookingStatus ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Environment.Flow Domain.Action.UI.Booking.BookingListRes
getBookingAgentL1List merchantShortId opCity mbAgentId mbLimit mbOffset mbBookingStatus mbCustomerPhoneNo mbFromDate mbToDate = do
  m <- findMerchantByShortId merchantShortId
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mbFromDateMS = mbFromDate <&> round . utcToMilliseconds
      mbToDateMS = mbToDate <&> round . utcToMilliseconds
  mbPersonId <-
    case mbCustomerPhoneNo of
      Just customerPhoneNo -> do
        mobileNumberHash <- getDbHash customerPhoneNo
        mbPerson <- QPerson.findByMobileNumberAndMerchantId "+91" mobileNumberHash m.id
        return $ mbPerson <&> (.id)
      Nothing -> return Nothing
  Domain.Action.UI.Booking.bookingList (mbPersonId, m.id) mbAgentId True mbLimit mbOffset Nothing mbBookingStatus Nothing mbFromDateMS mbToDateMS [] (Just merchantOperatingCity.id) Nothing

getBookingAgentL2List ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe EulerHS.Prelude.Integer ->
  Kernel.Prelude.Maybe EulerHS.Prelude.Integer ->
  Kernel.Prelude.Maybe Domain.Types.BookingStatus.BookingStatus ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Environment.Flow Domain.Action.UI.Booking.BookingListRes
getBookingAgentL2List merchantShortId opCity mbLimit mbOffset mbBookingStatus mbCustomerPhoneNo mbFromDate mbToDate = do
  m <- findMerchantByShortId merchantShortId
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mbFromDateMS = mbFromDate <&> round . utcToMilliseconds
      mbToDateMS = mbToDate <&> round . utcToMilliseconds
  mbPersonId <-
    case mbCustomerPhoneNo of
      Just customerPhoneNo -> do
        mobileNumberHash <- getDbHash customerPhoneNo
        mbPerson <- QPerson.findByMobileNumberAndMerchantId "+91" mobileNumberHash m.id
        return $ mbPerson <&> (.id)
      Nothing -> return Nothing
  Domain.Action.UI.Booking.bookingList (mbPersonId, m.id) Nothing True mbLimit mbOffset Nothing mbBookingStatus Nothing mbFromDateMS mbToDateMS [] (Just merchantOperatingCity.id) Nothing
