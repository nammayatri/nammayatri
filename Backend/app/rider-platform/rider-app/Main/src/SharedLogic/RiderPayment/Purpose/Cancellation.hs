{-
  SharedLogic.RiderPayment.Purpose.Cancellation

  The fee a cancellation leaves the rider owing, as a Charge collected OnEvent.

    1. the caller forfeited the deposit and unwound every other Charge of the booking
       (SharedLogic.RiderPayment.Charge.unwind: the fare's card intent cancelled, its holds and invoice
       voided)
    2. 'collectFee': the fee lines are held: base, tax, the payment charge and its tax, with the
       cancellation invoice. With immediate capture and a card on file the shortfall is authorized and
       captured at once (platform-only routing, so a restricted connected account cannot block it);
       otherwise the policy lets the wallet go negative and the fee is the rider's dues
    3. the hold settles at once: paid when the wallet covers it, dues when it does not ('settleDue' is
       the deadline job's path for a hold a policy left pending)
    4. after the settle, the BPP is told: Settle when the wallet covers the fee, Due while it does not.
       'onDuesCleared' flips Due to Settle once a later top-up brings the wallet back to zero.

  The slice a forfeited booking deposit already covered never reaches here: the caller nets it off
  first (Domain.Action.Beckn.Common.cancellationTransaction).
-}
module SharedLogic.RiderPayment.Purpose.Cancellation
  ( CancellationFlow,
    policyFor,
    FeeInput (..),
    collectFee,
    settleDue,
    onDuesCleared,
    syncLedgerToBpp,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Core as Fields
import qualified BecknV2.OnDemand.FareBreakup.Tax as Fields
import qualified Data.HashMap.Strict as HM
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Finance.FinanceM (FinanceCtx (..))
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.InvoiceEmailSchedule as SInvoiceEmailSchedule
import qualified SharedLogic.Payment as SPayment
import SharedLogic.RiderPayment.Charge (Charge)
import qualified SharedLogic.RiderPayment.Charge as Charge
import SharedLogic.RiderPayment.Policy (ChargePolicy (..))
import qualified SharedLogic.RiderPayment.Policy as Policy
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields

type CancellationFlow m r c =
  ( Charge.ScheduleFlow m r c,
    EsqDBReplicaFlow m r,
    CoreMetrics m,
    HasRequestId r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl]
  )

data FeeInput = FeeInput
  { booking :: DRB.Booking,
    ride :: DRide.Ride,
    rider :: DP.Person,
    -- | the fee and its tax, net of what the forfeited deposit covered
    cancellationBase :: HighPrecMoney,
    cancellationTax :: HighPrecMoney,
    -- | the payment charge the rider bears on the fee, and its tax
    customerPaymentCharge :: (HighPrecMoney, HighPrecMoney),
    -- | commission plus the payment charge the platform collects
    applicationFeeAmount :: HighPrecMoney,
    currency :: Currency,
    -- | the consequence matrix said to collect now (otherwise the fee is a due for the next ride)
    immediateCharge :: Bool
  }

-- | The fee is always platform-collected: a cash rider owes it as dues.
policyFor :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m ChargePolicy
policyFor booking = Policy.resolve $ Policy.inputFor booking RC.CancellationFee True

-- | Collect the cancellation fee from the rider. Nothing left to collect (the deposit covered it all)
--   still tells the BPP the fee is settled.
collectFee :: (CancellationFlow m r c) => FeeInput -> m ()
collectFee input = do
  let booking = input.booking
      ride = input.ride
      total = input.cancellationBase + input.cancellationTax
  if total <= 0
    then do
      logInfo $ "cancellation fee fully covered by the booking deposit for ride " <> ride.id.getId
      QRide.updateCancellationFeeStatus (Just DRide.CLEARED) ride.id
      syncLedgerToBpp input.rider booking ride CallBPPInternal.SettleCancellationLedger
    else do
      policy <- policyFor booking
      charge <-
        Charge.plan
          Charge.PlanInput
            { booking,
              rideId = Just ride.id,
              purpose = RC.CancellationFee,
              amount = total + uncurry (+) input.customerPaymentCharge,
              currency = input.currency,
              policy,
              expiresAt = Nothing
            }
      let ledgerCtx = feeCtx booking ride input.rider input.currency
          taxRegime = RidePaymentFinance.ledgerTaxRegime booking.riderTaxRates [] ledgerCtx
          gstRates = RidePaymentFinance.gstRatesFromConfig (booking.riderTaxRates >>= (.riderPayable.cancellationFee))
          ledgerInfo = SPayment.mkRidePaymentLedgerInfo 0 0 0 0 0 0 (0, 0) 0 (fst input.customerPaymentCharge) (snd input.customerPaymentCharge) 0 (pure (0, 0)) Nothing 0 input.cancellationBase input.cancellationTax taxRegime gstRates ledgerCtx
          canCaptureNow = input.immediateCharge && policy.topUpShape == RC.CardIntent && isCard booking.paymentInstrument && ride.onlinePayment
          -- a fee not captured now is dues: the wallet goes negative when the hold settles
          feePolicy = policy {fundingMode = RC.ViaWallet, shortfall = if canCaptureNow then RC.TopUpAlongsideHold else RC.AllowNegative}
          funding =
            [ Charge.FundingTerms
                { rider = input.rider,
                  driverAccountId,
                  applicationFeeAmount = input.applicationFeeAmount,
                  captureDiscount = 0,
                  offerId = Nothing,
                  riderGrossUp = 0,
                  -- never route a fee through the ride's connected account
                  platformOnly = True,
                  rideId = ride.id,
                  orderRef = ride.id,
                  -- the ride's own intent was cancelled by the unwind; the fee gets its own
                  reuseOrder = False,
                  captureNow = True
                }
              | canCaptureNow,
                Just driverAccountId <- [ride.driverAccountId]
            ]
      res <-
        Charge.authorize
          Charge.AuthorizeInput {charge, policy = feePolicy, booking, holdSpec = Charge.CancellationLines ledgerInfo, funding = listToMaybe funding}
      -- The fee settles at once, whatever the wallet holds: covered (or captured on the card just
      -- now) it is paid and the invoice closes; otherwise the wallet goes negative and the fee is
      -- the rider's dues from this moment (invoice issued, the BPP told Due, the next ride blocked
      -- until a top-up clears it). The policy's settle delay is not a grace period for dues.
      case res.topUp of
        Just (Charge.TopUpFailed err) -> logError $ "cancellation fee: card capture failed for ride " <> ride.id.getId <> ": " <> show err <> "; the fee becomes dues"
        Just Charge.TopUpDeclined -> logError $ "cancellation fee: capture declined for ride " <> ride.id.getId <> "; the fee becomes dues"
        _ -> pure ()
      void $ Charge.settle charge booking RidePaymentFinance.settledReasonRidePayment
      afterSettled input.rider booking ride
  where
    isCard = \case
      Just (DMPM.Card _) -> True
      _ -> False

-- | The deadline job: the fee's hold settles after the policy's delay, and the rider and the BPP
--   learn where it stands.
settleDue :: (CancellationFlow m r c) => Charge -> DRB.Booking -> m ()
settleDue charge booking = do
  rideId <- charge.rideId & fromMaybeM (InternalError $ "cancellation fee charge " <> charge.id.getId <> " has no ride")
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  rider <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  void $ Charge.settle charge booking RidePaymentFinance.settledReasonRidePayment
  afterSettled rider booking ride

-- | The fee's holds settled: the wallet covers it (paid: invoice closed, the BPP told Settle) or went
--   negative (the fee is dues: the BPP told Due until a top-up clears it).
afterSettled :: (CancellationFlow m r c) => DP.Person -> DRB.Booking -> DRide.Ride -> m ()
afterSettled rider booking ride = do
  owed <- Wallet.dues booking.merchantId booking.merchantOperatingCityId booking.riderId
  if owed <= 0
    then do
      paidInvoiceTypes <- RidePaymentFinance.markRideInvoicePaid ride.id.getId
      SInvoiceEmailSchedule.schedulePaidInvoiceEmails booking.merchantId booking.merchantOperatingCityId ride.id paidInvoiceTypes
      QRide.markPaymentStatus DRide.Completed ride.id
      QRide.updateCancellationFeeStatus (Just DRide.CLEARED) ride.id
      syncLedgerToBpp rider booking ride CallBPPInternal.SettleCancellationLedger
      logInfo $ "cancellation fee collected for ride " <> ride.id.getId
    else do
      RidePaymentFinance.markRideInvoiceIssued ride.id.getId
      QRide.updateCancellationFeeStatus (Just DRide.PENDING) ride.id
      syncLedgerToBpp rider booking ride CallBPPInternal.DueCancellationLedger
      logInfo $ "cancellation fee for ride " <> ride.id.getId <> " left the wallet negative by " <> show owed <> "; it is the rider's dues"

feeCtx :: DRB.Booking -> DRide.Ride -> DP.Person -> Currency -> FinanceCtx
feeCtx booking ride rider currency =
  RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
    (RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId currency True booking.riderId.getId ride.id.getId Nothing Nothing (pickupAddress booking))
      { issuedToName = rider.firstName
      }
  where
    pickupAddress b = listToMaybe $ catMaybes [b.fromLocation.address.area, b.fromLocation.address.street, b.fromLocation.address.city]

-- | A later top-up brought the wallet back to zero: a cancellation fee still marked due is now paid.
onDuesCleared :: (CancellationFlow m r c) => DP.Person -> DRide.Ride -> m ()
onDuesCleared person ride =
  when (ride.cancellationFeeStatus == Just DRide.PENDING) $ do
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
    paidInvoiceTypes <- RidePaymentFinance.markRideInvoicePaid ride.id.getId
    SInvoiceEmailSchedule.schedulePaidInvoiceEmails booking.merchantId booking.merchantOperatingCityId ride.id paidInvoiceTypes
    QRide.updateCancellationFeeStatus (Just DRide.CLEARED) ride.id
    syncLedgerToBpp person booking ride CallBPPInternal.SettleCancellationLedger

-- | Tell the BPP where the rider's cancellation fee stands (it tracks customer dues on its side).
syncLedgerToBpp :: (CancellationFlow m r c) => DP.Person -> DRB.Booking -> DRide.Ride -> CallBPPInternal.CancellationLedgerAction -> m ()
syncLedgerToBpp person booking ride action =
  void . withTryCatch "cancellationFee:syncLedgerToBpp" $ do
    merchant <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantNotFound booking.merchantId.getId)
    merchantOpCity <- CQMOC.findById booking.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound booking.merchantOperatingCityId.getId)
    mobileNumber <- mapM decrypt person.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
    CallBPPInternal.customerCancellationDuesSync
      merchant.driverOfferApiKey
      merchant.driverOfferBaseUrl
      merchant.driverOfferMerchantId
      mobileNumber
      (fromMaybe "+91" person.mobileCountryCode)
      merchantOpCity.city
      action
      ride.bppRideId.getId
