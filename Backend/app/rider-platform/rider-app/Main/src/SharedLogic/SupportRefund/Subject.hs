-- | The ride or ticket booking a support refund is for.
module SharedLogic.SupportRefund.Subject
  ( Subject (..),
    loadSubject,
    SubjectContacts (..),
    subjectContactsOf,
  )
where

import qualified API.Types.RiderPlatform.Management.SupportRefund as API
import Control.Applicative ((<|>))
import qualified Data.Text as T
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.FRFSTicketBooking as DFRFS
import qualified Domain.Types.FRFSTicketBookingPayment as DFRFSPayment
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RefundRequest as DRefundRequest
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRideStatus
import Domain.Types.SupportRefund (SupportRefundMode (..))
import qualified Domain.Types.SupportRefund as DSR
import Environment
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Payment.Interface.Types as Payment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Kernel.Utils.Text as KText
import qualified Lib.Payment.Domain.Types.PaymentOrder as DPaymentOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import qualified Lib.Payment.Storage.Queries.Refunds as QRefunds
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.SupportRefund.Policy as Policy
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import qualified Storage.Queries.FRFSTicketBookingPayment as QFRFSTicketBookingPayment
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RefundRequest as QRefundRequest
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import Utils.Common.Text (nonBlank)

data Subject = Subject
  { mode :: SupportRefundMode,
    purpose :: DRefundRequest.RefundPurpose,
    subjectId :: Text,
    rideId :: Maybe (Id DRide.Ride),
    frfsBookingId :: Maybe (Id DFRFS.FRFSTicketBooking),
    bookingId :: Maybe Text,
    customerId :: Id DP.Person,
    estimatedFare :: Maybe HighPrecMoney,
    actualFare :: Maybe HighPrecMoney,
    amountCollected :: Maybe HighPrecMoney,
    currency :: Currency,
    -- | Refunds already made through the payment gateway; they count towards the band.
    gatewayRefunded :: HighPrecMoney,
    -- | The customer has asked for a refund in the app and it waits in the refund queue.
    customerRequestOpen :: Bool
  }

loadSubject :: DMOC.MerchantOperatingCity -> SupportRefundMode -> Text -> Flow Subject
loadSubject moc mode subjectId = case mode of
  RIDE_REFUND -> do
    ride <- QRide.findById (Id subjectId) >>= fromMaybeM (SupportRefundSubjectNotFound subjectId)
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (SupportRefundSubjectNotFound subjectId)
    unless (booking.merchantOperatingCityId == moc.id) $ throwError (SupportRefundSubjectNotFound subjectId)
    orders <- SPayment.getAllOrdersForRide ride.id
    refundRequests <- concat <$> mapM (QRefundRequest.findAllByOrderId . Just . (.id)) orders
    let gatewayRefunded =
          sum
            [ fromMaybe 0 (r.refundsAmount <|> r.requestedAmount)
              | r <- refundRequests,
                r.status `elem` [DRefundRequest.APPROVED, DRefundRequest.REFUNDED]
            ]
        cancelled = ride.status == DRideStatus.CANCELLED
        -- A cancelled ride has no fare: what can be given back is the cancellation charge, once paid.
        amountCollected
          | cancelled = guard (ride.cancellationFeeStatus == Just DRide.CLEARED) >> ride.cancellationChargesOnCancel
          | otherwise = (.amount) <$> (ride.totalFare <|> ride.fare)
    pure
      Subject
        { mode,
          purpose = if cancelled then DRefundRequest.CANCELLATION_FEE else DRefundRequest.RIDE_FARE,
          subjectId,
          rideId = Just ride.id,
          frfsBookingId = Nothing,
          bookingId = Just booking.id.getId,
          customerId = booking.riderId,
          estimatedFare = Just booking.estimatedFare.amount,
          actualFare = (.amount) <$> ride.totalFare,
          amountCollected,
          currency = booking.estimatedFare.currency,
          gatewayRefunded,
          customerRequestOpen = any ((== DRefundRequest.OPEN) . (.status)) refundRequests
        }
  TICKET_REFUND -> do
    unless Policy.ticketRefundsEnabled $ throwError (SupportRefundNotAllowed "ticket refunds are not available yet")
    booking <- QFRFSTicketBooking.findById (Id subjectId) >>= fromMaybeM (SupportRefundSubjectNotFound subjectId)
    unless (booking.merchantOperatingCityId == moc.id) $ throwError (SupportRefundSubjectNotFound subjectId)
    mbPayment <- QFRFSTicketBookingPayment.findTicketBookingPayment booking
    unless (ticketPaid booking mbPayment) $ throwError (SupportRefundSubjectNotPaid subjectId)
    mbOrder <- maybe (pure Nothing) (QPaymentOrder.findById . (.paymentOrderId)) mbPayment
    refunds <- maybe (pure []) (QRefunds.findAllByOrderId . (.shortId)) mbOrder
    let gatewayRefunded = sum [r.refundAmount | r <- refunds, r.status `notElem` [Payment.REFUND_FAILURE, Payment.REFUND_CANCELED]]
    pure
      Subject
        { mode,
          purpose = DRefundRequest.TICKET_FARE,
          subjectId,
          rideId = Nothing,
          frfsBookingId = Just booking.id,
          bookingId = Just booking.id.getId,
          customerId = booking.riderId,
          estimatedFare = Nothing,
          actualFare = Nothing,
          amountCollected = Just $ fromMaybe booking.totalPrice.amount booking.overriddenAmount,
          currency = booking.totalPrice.currency,
          gatewayRefunded,
          customerRequestOpen = False
        }

-- | Paid online: the payment went through (a refund since is counted by the cap). With no online
--   payment the booking was paid offline, which only an issued ticket shows.
ticketPaid :: DFRFS.FRFSTicketBooking -> Maybe DFRFSPayment.FRFSTicketBookingPayment -> Bool
ticketPaid booking = maybe (Policy.ticketIssued booking.status) ticketPaymentTaken

ticketPaymentTaken :: DFRFSPayment.FRFSTicketBookingPayment -> Bool
ticketPaymentTaken p = p.status `elem` [DFRFSPayment.SUCCESS, DFRFSPayment.REFUND_PENDING, DFRFSPayment.REFUND_INITIATED, DFRFSPayment.REFUNDED, DFRFSPayment.REFUND_FAILED]

-- | The ride or ticket and the people on it as they are now, and the two phone numbers in full
--   for a reveal. Read best-effort: a row that can't be found leaves its fields empty.
data SubjectContacts = SubjectContacts
  { info :: API.SupportRefundSubjectInfo,
    customerPhone :: Maybe Text,
    driverPhone :: Maybe Text
  }

subjectContactsOf :: DMOC.MerchantOperatingCity -> DSR.SupportRefund -> Flow SubjectContacts
subjectContactsOf moc req = do
  person <- QPerson.findById req.customerId
  customerPhone <- maybe (pure Nothing) (mapM decrypt . (.mobileNumber)) person
  let customerName = person >>= \p -> nonBlank (Just $ T.unwords (catMaybes [p.firstName, p.lastName]))
      contacts rideShortId travelDate vehicleVariant serviceTierName driverName driverPhone estimatedFare actualFare =
        SubjectContacts
          { info =
              API.SupportRefundSubjectInfo
                { rideShortId,
                  travelDate,
                  city = show moc.city,
                  vehicleVariant,
                  serviceTierName,
                  customerName,
                  customerPhoneMasked = KText.maskText <$> customerPhone,
                  driverName,
                  driverPhoneMasked = KText.maskText <$> driverPhone,
                  estimatedFare,
                  actualFare
                },
            customerPhone,
            driverPhone
          }
  case DSR.modeOf req of
    RIDE_REFUND -> do
      mbRide <- QRide.findById (Id req.subjectId)
      mbBooking <- maybe (pure Nothing) (QBooking.findById . (.bookingId)) mbRide
      driverPhone <- case mbRide of
        Nothing -> pure Nothing
        Just ride -> (<|> ride.driverMobileNumber) <$> mapM decrypt ride.driverPhoneNumber
      pure $
        contacts
          ((.shortId.getShortId) <$> mbRide)
          ((mbRide >>= (.rideStartTime)) <|> ((.startTime) <$> mbBooking))
          (show . (.vehicleVariant) <$> mbRide)
          (mbBooking >>= (.serviceTierName))
          (mbRide >>= nonBlank . Just . (.driverName))
          driverPhone
          ((.estimatedFare.amount) <$> mbBooking)
          (mbRide >>= fmap (.amount) . (.totalFare))
    TICKET_REFUND -> do
      mbBooking <- QFRFSTicketBooking.findById (Id req.subjectId)
      pure $
        contacts
          Nothing
          ((mbBooking >>= (.startTime)) <|> ((.createdAt) <$> mbBooking))
          (show . (.vehicleType) <$> mbBooking)
          Nothing
          Nothing
          Nothing
          Nothing
          ((.totalPrice.amount) <$> mbBooking)
