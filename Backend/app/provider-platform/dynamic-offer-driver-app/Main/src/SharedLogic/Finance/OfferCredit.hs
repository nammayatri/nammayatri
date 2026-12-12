-- | Which manual fixed-price offer rides ops pay the offer amount of, and how much.
module SharedLogic.Finance.OfferCredit
  ( OfferCreditEligibility (..),
    offerCreditEligibility,
    offerCreditAmount,
    offerAmountCredit,
  )
where

import qualified Domain.Types.Booking as SRB
import Domain.Types.Extra.MerchantPaymentMethod (PaymentInstrument, isOnlinePaymentInstrument)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.TransporterConfig as DTC
import qualified Environment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.Account as FAccount
import qualified SharedLogic.FareCalculator as FC
import SharedLogic.Finance.Wallet (settlementWalletFinanceEnabled, walletReferenceOfferAmount)
import SharedLogic.Finance.WalletCredit (WalletCredit (..))
import SharedLogic.Payment (roundToTwoDecimalPlaces)
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Ride as QRide
import Tools.Error

-- | Whether ops pay a manual offer ride's offer amount, which they do for a cash ride only.
data OfferCreditEligibility
  = PaidInCash
  | PaidOnline
  | -- | The ride-end wallet ledger runs in the city and has not yet recorded how the ride was paid.
    RideEndLedgerPending
  deriving (Eq, Show)

-- | Where the ride-end wallet ledger runs, it records on the booking whether the ride was paid online, and
--   credits an online ride's offer amount to the wallet itself. Where it does not run, nothing is recorded,
--   and a ride is judged by its payment method the way ride end would: online when the city forces online
--   ledger writes or the payment instrument is an online one.
offerCreditEligibility :: DM.Merchant -> DTC.TransporterConfig -> Maybe PaymentInstrument -> SRB.Booking -> OfferCreditEligibility
offerCreditEligibility merchant transporterConfig mbPaymentInstrument booking =
  case booking.ledgerWriteMode of
    Just False -> PaidInCash
    Just True -> PaidOnline
    Nothing
      | settlementWalletFinanceEnabled merchant transporterConfig -> RideEndLedgerPending
      | paidOnline -> PaidOnline
      | otherwise -> PaidInCash
  where
    paidOnline = fromMaybe False transporterConfig.driverWalletConfig.forceOnlineLedger || maybe False isOnlinePaymentInstrument mbPaymentInstrument

-- | The most ops may type in for one ride's offer amount credit.
maxOfferAmountCredit :: HighPrecMoney
maxOfferAmountCredit = 1000

-- | The amount an offer credit posts for the ride unless ops give another.
offerCreditAmount :: DRide.Ride -> HighPrecMoney
offerCreditAmount ride = roundToTwoDecimalPlaces (fromMaybe 0 ride.discountAmount)

-- | The credit for a completed cash ride's manual offer amount, which ride end leaves out of the wallet. It goes
--   to the wallet that holds the ride's earnings, which must be the one in the request.
offerAmountCredit ::
  DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Id DP.Person ->
  Id DRide.Ride ->
  Maybe HighPrecMoney ->
  Maybe Text ->
  Environment.Flow WalletCredit
offerAmountCredit merchant merchantOpCityId transporterConfig walletOwnerId rideId mbRequestedAmount mbReason = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  unless (booking.providerId == merchant.id && ride.merchantOperatingCityId == merchantOpCityId) $
    throwError (RideDoesNotExist rideId.getId)
  unless (ride.status == DRide.COMPLETED) $
    throwError (InvalidRequest "The ride is not completed")
  unless (FC.isManualOfferRedemption booking.fixedPriceIncludedCharges booking.fixedPriceRedemptionMethod (fromMaybe 0 ride.discountAmount)) $
    throwError (InvalidRequest "The ride is not a manual fixed-price offer ride with an offer amount")
  mbPaymentMethod <- join <$> forM booking.paymentMethodId (`CQMPM.findByIdAndMerchantOpCityId` booking.merchantOperatingCityId)
  case offerCreditEligibility merchant transporterConfig ((.paymentInstrument) <$> mbPaymentMethod) booking of
    PaidInCash -> pure ()
    PaidOnline -> throwError (InvalidRequest "The ride was paid online; ops pay the offer amount of cash rides only")
    RideEndLedgerPending -> throwError (InvalidRequest "The ride-end ledger for this ride is not written yet; try again shortly")
  mbFinanceFleetOwnerId <- QFDA.resolveFinanceFleetOwner ride.driverId ride.fleetOwnerId
  unless (fromMaybe ride.driverId mbFinanceFleetOwnerId == walletOwnerId) $
    throwError (InvalidRequest $ "The offer amount for ride " <> ride.id.getId <> " goes to another wallet")
  let offerAmount = offerCreditAmount ride
  whenJust mbRequestedAmount $ \requestedAmount -> do
    when (requestedAmount > maxOfferAmountCredit) $
      throwError (InvalidRequest $ "An offer amount credit can be at most " <> show maxOfferAmountCredit)
    when (requestedAmount /= offerAmount && isNothing mbReason) $
      throwError (InvalidRequest "A reason is required when the amount differs from the ride's offer amount")
  pure
    WalletCredit
      { referenceType = walletReferenceOfferAmount,
        referenceId = ride.id.getId,
        walletOwnerId,
        walletOwnerType = maybe FAccount.DRIVER (const FAccount.FLEET_OWNER) mbFinanceFleetOwnerId,
        driverId = ride.driverId,
        merchantId = booking.providerId.getId,
        merchantOperatingCityId = booking.merchantOperatingCityId.getId,
        currency = booking.currency,
        amount = fromMaybe offerAmount mbRequestedAmount,
        reason = mbReason
      }
