{-
  SharedLogic.RiderPayment.Purpose.Cancellation

  The fee a cancellation leaves the rider owing, as a Charge collected OnEvent.

    1. the ride's fare Charge is released (its card intent cancelled, its holds and invoice voided)
    2. the fee lines are held: base, tax, the payment charge and its tax, with the cancellation invoice
    3. the hold settles at once: the fee is owed whatever happens next
    4. funding: with immediate capture and a card on file, the shortfall is authorized and captured
       (platform-only routing, so a restricted connected account cannot block it); otherwise the
       wallet simply goes negative and the fee is the rider's dues
    5. the BPP is told: Settle when the wallet covers the fee, Due while it does not. 'onDuesCleared'
       flips Due to Settle once a later top-up brings the wallet back to zero.

  The slice a forfeited booking deposit already covered never reaches here: the caller nets it off
  first (Domain.Action.Beckn.Common.cancellationTransaction).
-}
module SharedLogic.RiderPayment.Purpose.Cancellation
  ( FeeInput (..),
    collectFee,
    onDuesCleared,
    syncLedgerToBpp,
  )
where

import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified Data.HashMap.Strict as HM
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.EmailTemplate as DET
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Finance.FinanceM (FinanceCtx (..))
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.InvoiceEmailSchedule as SInvoiceEmailSchedule
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.RiderPayment.Charge as Charge
import SharedLogic.RiderPayment.Policy (ChargePolicy (..), PolicyInput (..))
import qualified SharedLogic.RiderPayment.Policy as Policy
import qualified SharedLogic.RiderPayment.TopUp as TopUp
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields

type CancellationFlow m r c =
  ( TopUp.CardIntentConstraints m r c,
    Charge.ChargeFlow m r,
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

policyFor :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m ChargePolicy
policyFor booking =
  Policy.resolve
    PolicyInput
      { merchantOperatingCityId = booking.merchantOperatingCityId,
        purpose = RC.CancellationFee,
        vehicleCategory = Just (Utils.mapServiceTierToCategory booking.vehicleServiceTierType),
        isScheduled = Just booking.isScheduled,
        -- the fee is always platform-collected: a cash rider owes it as dues
        onlineByInstrument = True
      }

-- | Collect the cancellation fee from the rider. Nothing left to collect (the deposit covered it all)
--   still releases the fare and tells the BPP the fee is settled.
collectFee :: (CancellationFlow m r c) => FeeInput -> m ()
collectFee input = do
  let booking = input.booking
      ride = input.ride
      total = input.cancellationBase + input.cancellationTax
  releaseFare booking ride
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
              amount = Just (total + uncurry (+) input.customerPaymentCharge),
              currency = input.currency,
              policy,
              expiresAt = Nothing
            }
      let ledgerCtx =
            RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
              (RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId input.currency True booking.riderId.getId ride.id.getId Nothing Nothing (pickupAddress booking))
                { issuedToName = input.rider.firstName
                }
          taxRegime = RidePaymentFinance.ledgerTaxRegime booking.riderTaxRates [] ledgerCtx
          gstRates = RidePaymentFinance.gstRatesFromConfig (booking.riderTaxRates >>= (.riderPayable.cancellationFee))
          ledgerInfo = SPayment.mkRidePaymentLedgerInfo 0 0 0 0 0 0 (0, 0) 0 (fst input.customerPaymentCharge) (snd input.customerPaymentCharge) 0 (pure (0, 0)) Nothing 0 input.cancellationBase input.cancellationTax taxRegime gstRates ledgerCtx
          canCaptureNow = input.immediateCharge && policy.topUpShape == RC.CardIntent && isCard booking.paymentInstrument && ride.onlinePayment
      captureOutcome <- liftIO (newIORef Nothing)
      res <-
        Charge.authorize
          Charge.AuthorizeInput
            { charge,
              policy = policy {fundingMode = RC.ViaWallet},
              booking,
              holdSpec = Charge.CancellationLines ledgerInfo,
              onShortfall = \shortfall ->
                when canCaptureNow $ do
                  outcome <- withTryCatch "cancellationFee:capture" $ captureShortfall booking ride input.rider shortfall input.applicationFeeAmount input.currency
                  liftIO (writeIORef captureOutcome (Just outcome))
            }
      liftIO (readIORef captureOutcome) >>= \case
        Just (Left err) -> logError $ "cancellation fee: card capture failed for ride " <> ride.id.getId <> ": " <> show err <> "; the fee becomes dues"
        _ -> pure ()
      -- the fee is owed whatever the gateway said
      void $ Charge.settle charge booking ledgerCtx RidePaymentFinance.settledReasonRidePayment
      owed <- Wallet.dues booking.merchantOperatingCityId booking.riderId
      if owed <= 0
        then do
          becamePaid <- RidePaymentFinance.markCancellationFeeInvoicePaid res.invoiceId
          when becamePaid $
            SInvoiceEmailSchedule.scheduleInvoiceEmail booking.merchantId booking.merchantOperatingCityId ride.id DET.RIDE_CANCELLATION_INVOICE Nothing
          QRide.markPaymentStatus DRide.Completed ride.id
          QRide.updateCancellationFeeStatus (Just DRide.CLEARED) ride.id
          syncLedgerToBpp input.rider booking ride CallBPPInternal.SettleCancellationLedger
          logInfo $ "cancellation fee collected for ride " <> ride.id.getId
        else do
          RidePaymentFinance.markRideInvoiceIssued ride.id.getId
          QRide.updateCancellationFeeStatus (Just DRide.PENDING) ride.id
          syncLedgerToBpp input.rider booking ride CallBPPInternal.DueCancellationLedger
          logInfo $ "cancellation fee for ride " <> ride.id.getId <> " left the wallet negative by " <> show owed <> "; it is the rider's dues"
  where
    isCard = \case
      Just (DMPM.Card _) -> True
      _ -> False
    pickupAddress booking = listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city]

-- | The ride will not be paid for: cancel its card intent, void its holds and invoice.
releaseFare :: (CancellationFlow m r c) => DRB.Booking -> DRide.Ride -> m ()
releaseFare booking ride = do
  when ride.onlinePayment $
    TopUp.cancelCardIntent booking.merchantId booking.merchantOperatingCityId booking.paymentMode ride.id
  mbCharge <- Charge.findForRide ride.id RC.RideFare
  case mbCharge of
    Just charge -> Charge.release charge booking "ride cancelled"
    Nothing -> void $ RidePaymentFinance.voidRidePaymentEntriesAndInvoice ride.id.getId

-- | Authorize and capture the fee's shortfall on the saved card, platform-only, and land it in the wallet.
captureShortfall :: (CancellationFlow m r c) => DRB.Booking -> DRide.Ride -> DP.Person -> HighPrecMoney -> HighPrecMoney -> Currency -> m ()
captureShortfall booking ride rider shortfall applicationFee currency = do
  driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
  let req =
        TopUp.CardIntentReq
          { amount = shortfall,
            discountAmount = 0,
            offerId = Nothing,
            applicationFeeAmount = applicationFee,
            currency,
            driverAccountId,
            rideRef = ride.id,
            existingOrderId = Nothing,
            platformOnly = True
          }
  mbResp <- TopUp.authorizeCardIntent booking rider req
  whenJust mbResp $ \resp -> do
    captured <- TopUp.captureCardIntent booking rider resp.paymentIntentId ride.id
    if captured
      then do
        order <- QOrder.findById resp.orderId >>= fromMaybeM (PaymentOrderNotFound resp.orderId.getId)
        -- the caller holds the rider wallet lock (we run inside authorize)
        TopUp.creditCharged booking.riderId booking.merchantId booking.merchantOperatingCityId order
      else do
        TopUp.markTopUpFailed resp.orderId Nothing
        logError $ "cancellation fee: capture declined for ride " <> ride.id.getId

-- | A later top-up brought the wallet back to zero: a cancellation fee still marked due is now paid.
onDuesCleared :: (CancellationFlow m r c) => DP.Person -> DRide.Ride -> m ()
onDuesCleared person ride =
  when (ride.cancellationFeeStatus == Just DRide.PENDING) $ do
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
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
