module Domain.Action.UI.RidePayment where

import qualified API.Types.UI.RidePayment
import AWS.S3 as S3
import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import Data.Maybe (listToMaybe)
import qualified Data.Text as Text
import Data.Time.Format.ISO8601 (iso8601Show)
import qualified Domain.Types.Booking
import qualified Domain.Types.EmailTemplate as DET
import qualified Domain.Types.FareBreakup
import qualified Domain.Types.FareBreakupInfo as DFareBreakupInfo
import qualified Domain.Types.LocationAddress as Fields
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.OfferEntity as DOfferEntity
import qualified Domain.Types.PaymentCustomer as DPaymentCustomer
import qualified Domain.Types.PayoutConfig as Fields
import qualified Domain.Types.Person
import qualified Domain.Types.RefundRequest as DRefundRequest
import qualified Domain.Types.Ride
import qualified Domain.Types.RideStatus
import Domain.Types.TranslationKey (TranslatedText, textAsReceived, translatedTextWithFallback)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import Domain.Types.VehicleCategory as DV
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Payment.Interface as PaymentInterface
import Kernel.External.Payment.Interface.Types
import Kernel.External.Types (Language)
import qualified Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Logging (withDynamicLogLevel)
import Kernel.Types.APISuccess
import Kernel.Types.CacheFlow
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import Lib.Finance (FinanceCtx (issuedToName))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.PaymentOrder as DPaymentOrder
import qualified Lib.Payment.Domain.Types.PaymentTransaction as DPaymentTransaction
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import Lib.Payment.Domain.Types.SupportReferences (SupportReferences, refundSupportReferences)
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as HQPaymentTransaction
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import qualified SharedLogic.Finance.Rails as FinanceRails
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import qualified SharedLogic.InvoiceEmailSchedule as SInvoiceEmailSchedule
import SharedLogic.JobScheduler
import qualified SharedLogic.Offer as SOffer
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.Settlement as Settlement
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.FareBreakup as QFareBreakup
import qualified Storage.Queries.OfferEntity as QOfferEntity
import qualified Storage.Queries.PaymentCustomer as QPaymentCustomer
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RefundRequest as QRefundRequest
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify
import qualified Tools.Payment as TPayment

data DFareBreakup = DFareBreakup
  { amount :: Price,
    description :: Text
  }
  deriving (Generic, Show)

getcustomer ::
  Domain.Types.Person.Person -> Environment.Flow TPayment.CreateCustomerResp
getcustomer person = do
  let paymentMode = fromMaybe DMPM.LIVE person.paymentMode
  customer <- getOrCreatePaymentCustomer person
  now <- getCurrentTime
  if maybe False (> now) customer.clientAuthTokenExpiry
    then
      return $
        TPayment.CreateCustomerResp
          { customerId = person.id.getId, -- in-app UPI requires customer.personId only
            clientAuthToken = customer.clientAuthToken,
            clientAuthTokenExpiry = customer.clientAuthTokenExpiry
          }
    else do
      getCustomerResp <- TPayment.getCustomer person.merchantId person.merchantOperatingCityId person.paymentMode customer.customerId
      QPaymentCustomer.updateCATAndExipry getCustomerResp.clientAuthToken getCustomerResp.clientAuthTokenExpiry getCustomerResp.customerId (Just paymentMode)
      return $
        TPayment.CreateCustomerResp
          { customerId = person.id.getId, -- in-app UPI requires customer.personId only
            clientAuthToken = getCustomerResp.clientAuthToken,
            clientAuthTokenExpiry = getCustomerResp.clientAuthTokenExpiry
          }

buildCreateCustomer ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r
  ) =>
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  TPayment.CreateCustomerResp ->
  DMPM.PaymentMode ->
  m DPaymentCustomer.PaymentCustomer
buildCreateCustomer personId createCustomerResp paymentMode = do
  now <- getCurrentTime
  return
    DPaymentCustomer.PaymentCustomer
      { personId = Just personId,
        clientAuthToken = createCustomerResp.clientAuthToken,
        clientAuthTokenExpiry = createCustomerResp.clientAuthTokenExpiry,
        customerId = createCustomerResp.customerId,
        defaultPaymentMethodId = Nothing,
        cardBrand = Nothing,
        cardIsin = Nothing,
        cardLastFourDigits = Nothing,
        cardIssuer = Nothing,
        cardType = Nothing,
        paymentMode = Just paymentMode,
        createdAt = now,
        updatedAt = now
      }

getOrCreatePaymentCustomer :: Domain.Types.Person.Person -> Environment.Flow DPaymentCustomer.PaymentCustomer
getOrCreatePaymentCustomer person = withDynamicLogLevel "payment-mode" $ do
  logInfo $ "getOrCreatePaymentCustomer: " <> person.id.getId <> " " <> show person.paymentMode
  let paymentMode = fromMaybe DMPM.LIVE person.paymentMode
      lockKey = "PaymentCustomer:Create:" <> person.id.getId <> ":" <> show paymentMode
  Redis.withWaitAndLockRedis lockKey 60 50000 $ do
    -- Re-check inside the lock: another concurrent request may have already created it
    mbCustomer <- QPaymentCustomer.findByPersonIdAndPaymentMode (Just person.id) (Just paymentMode)
    case mbCustomer of
      Just customer ->
        if customer.customerId == person.id.getId
          then do
            getCustomerResp <- TPayment.getCustomer person.merchantId person.merchantOperatingCityId person.paymentMode customer.customerId
            QPaymentCustomer.updateCATExpiryAndCustomerIdByPersonId getCustomerResp.clientAuthToken getCustomerResp.clientAuthTokenExpiry getCustomerResp.customerId (Just person.id) (Just paymentMode)
            return
              customer
                { DPaymentCustomer.customerId = getCustomerResp.customerId,
                  DPaymentCustomer.clientAuthToken = getCustomerResp.clientAuthToken,
                  DPaymentCustomer.clientAuthTokenExpiry = getCustomerResp.clientAuthTokenExpiry
                }
          else return customer
      Nothing -> do
        logDebug $ "paymentMode|customer|no row for personId=" <> person.id.getId <> " mode=" <> show paymentMode <> ", creating in payment service"
        mbEmailDecrypted <- mapM decrypt person.email
        encryptedMobile <- person.mobileNumber & fromMaybeM (InvalidRequest "Person mobile number required to create payment customer")
        phoneDecrypted <- decrypt encryptedMobile
        let req = CreateCustomerReq {email = mbEmailDecrypted, name = person.firstName, phone = phoneDecrypted, lastName = Nothing, objectReferenceId = person.id.getId, mobileCountryCode = person.mobileCountryCode, optionsGetClientAuthToken = Nothing}
        customerResp <- TPayment.createCustomer person.merchantId person.merchantOperatingCityId person.paymentMode req
        paymentCustomer <- buildCreateCustomer person.id customerResp paymentMode
        QPaymentCustomer.create paymentCustomer
        return paymentCustomer

findCustomerCard :: Domain.Types.Person.Person -> PaymentMethodId -> Environment.Flow (Maybe CustomerCard)
findCustomerCard person paymentMethodId = do
  paymentCustomer <- getOrCreatePaymentCustomer person
  cardList <- TPayment.getCardList person.merchantId person.merchantOperatingCityId person.paymentMode paymentCustomer.customerId
  return $ find (\card -> card.cardId == paymentMethodId) cardList

getPaymentMethods ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Environment.Flow API.Types.UI.RidePayment.PaymentMethodsResponse
  )
getPaymentMethods (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  paymentCustomer <- getOrCreatePaymentCustomer person
  resp <- TPayment.getCardList person.merchantId person.merchantOperatingCityId person.paymentMode paymentCustomer.customerId
  let savedPaymentMethodIds = resp <&> (.cardId)
  defaultPaymentMethodId <-
    if (maybe True (\dpm -> dpm `notElem` savedPaymentMethodIds) paymentCustomer.defaultPaymentMethodId)
      then do
        let mbFirstSavedCard = listToMaybe resp
        whenJust mbFirstSavedCard $ \card ->
          SPayment.updateDefaultPersonPaymentMethodIdWithCard person card.cardId (Just card)
        pure (mbFirstSavedCard <&> (.cardId))
      else pure paymentCustomer.defaultPaymentMethodId
  return $ API.Types.UI.RidePayment.PaymentMethodsResponse {list = resp, defaultPaymentMethodId}

postPaymentMethodsMakeDefault ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.External.Payment.Interface.Types.PaymentMethodId ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postPaymentMethodsMakeDefault (mbPersonId, _) paymentMethodId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  findCustomerCard person paymentMethodId >>= \case
    Nothing -> throwError $ InvalidRequest "Payment method doesn't belong to Customer"
    Just card -> SPayment.updateDefaultPersonPaymentMethodIdWithCard person paymentMethodId (Just card) >> pure Success

getPaymentIntentSetup ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Environment.Flow API.Types.UI.RidePayment.SetupIntentResponse
  )
getPaymentIntentSetup (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)

  paymentCustomer <- getOrCreatePaymentCustomer person
  ephemeralKey <- TPayment.createEphemeralKeys person.merchantId person.merchantOperatingCityId person.paymentMode paymentCustomer.customerId
  setupIntent <- TPayment.createSetupIntent person.merchantId person.merchantOperatingCityId person.paymentMode paymentCustomer.customerId
  return $
    API.Types.UI.RidePayment.SetupIntentResponse
      { setupIntentClientSecret = setupIntent.clientSecret,
        customerId = paymentCustomer.customerId,
        ephemeralKey = ephemeralKey
      }

-- TODO: Add the logic to create a payment intent
getPaymentIntentPayment ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Environment.Flow API.Types.UI.RidePayment.PaymentIntentResponse
  )
getPaymentIntentPayment (_mbPersonId, _) = throwError $ InternalError "Not implemented"

postPaymentMethodUpdate ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
    PaymentMethodId ->
    Environment.Flow APISuccess
  )
postPaymentMethodUpdate (mbPersonId, _) rideId newPaymentMethodId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let paymentMode = fromMaybe DMPM.LIVE person.paymentMode
  -- check if payment method exists for the customer
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  unless ride.onlinePayment $ throwError (InvalidRequest "Could not update payment method for Cash ride")
  newCard <-
    findCustomerCard person newPaymentMethodId >>= \case
      Nothing -> throwError $ InvalidRequest "Payment method doesn't belong to Customer"
      Just card -> do
        booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
        unless (booking.riderId == personId) $ throwError $ InvalidRequest "Person is not the owner of the ride"
        let bookingPaymentMode = fromMaybe DMPM.LIVE booking.paymentMode
        unless (paymentMode == bookingPaymentMode) $ throwError (InvalidRequest "Invalid payment mode")
        pure card
  orderId <- SPayment.getOrderIdForRide rideId >>= fromMaybeM (InternalError $ "No payment order found for the ride " <> rideId.getId)
  order <- runInReplica $ QPaymentOrder.findById orderId >>= fromMaybeM (InternalError $ "No payment order found for the ride " <> rideId.getId)
  TPayment.updatePaymentMethodInIntent person.merchantId person.merchantOperatingCityId person.paymentMode order.paymentServiceOrderId newPaymentMethodId
  SPayment.updateDefaultPersonPaymentMethodIdWithCard person newPaymentMethodId (Just newCard)
  -- Update booking payment method
  return Success

deletePaymentMethodsDelete ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    PaymentMethodId ->
    Environment.Flow APISuccess
  )
deletePaymentMethodsDelete (mbPersonId, _) paymentMethodId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  TPayment.deleteCard person.merchantId person.merchantOperatingCityId person.paymentMode paymentMethodId
  return Success

postPaymentAddTip ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
    API.Types.UI.RidePayment.AddTipRequest ->
    Environment.Flow APISuccess
  )
postPaymentAddTip (mbPersonId, merchantId) rideId tipRequest = do
  Redis.withWaitAndLockRedisWithTimeout (SPayment.paymentJobExecLockKey rideId.getId) 10 20 50000 $ do
    personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
    person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
    ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
    unless (ride.status `elem` [Domain.Types.RideStatus.NEW, Domain.Types.RideStatus.INPROGRESS, Domain.Types.RideStatus.COMPLETED]) $
      throwError $ RideInvalidStatus ("Cannot tip a ride in status " <> Text.pack (show ride.status))
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
    unless (booking.riderId == personId) $ throwError $ InvalidRequest "Person is not the owner of the ride"
    when (tipRequest.amount.amount < 0) $ throwError $ InvalidRequest "Tip amount cannot be negative"
    mbRideOfferEntity <- QOfferEntity.findByEntityIdAndEntityType rideId.getId DOfferEntity.RIDE
    let rideDiscountAmount = maybe 0 (.discountAmount) mbRideOfferEntity
        -- What Stripe must take off is larger than the offer's face value:
        -- discounting the fare also removes the payment charge that sat on it.
        -- amountSaved carries that combined reduction (payoutAmount is a separate
        -- payout, not a discount). The face value still drives the fare maths
        -- below, so the two must not be conflated.
        rideCaptureDiscount = maybe rideDiscountAmount (\e -> max 0 (e.amountSaved - e.payoutAmount)) mbRideOfferEntity
        ridePayoutAmount = maybe 0 (.payoutAmount) mbRideOfferEntity
    let tipAmount = mkPrice (Just tipRequest.amount.currency) tipRequest.amount.amount
        mbTipAmount = if tipRequest.amount.amount > 0 then Just tipAmount else Nothing
    merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
    if ride.status /= Domain.Types.RideStatus.COMPLETED
      then do
        -- Ride is assigned or in progress: the tip is editable and an amount of 0 removes it.
        -- The fare is not known yet, so there is nothing to charge and no payment intent to size.
        -- The tip is folded into totalFare at ride end and captured along with the fare, and the
        -- RIDE_TIP breakup line is rebuilt there from ride.tipAmount.
        --
        -- Tell the BPP *before* recording locally. The driver has to know: they may need to collect
        -- the tip in cash, and the BPP folds it into the ride-end invoice and ledger. This call
        -- throws on failure, so notifying first means a BPP outage leaves nothing written on either
        -- side and the rider just retries — rather than a tip the rider sees and the driver never
        -- gets. Retrying is safe: populateTipAmount overwrites ride.tipAmount absolutely and moves
        -- daily_stats by a delta, so it is idempotent.
        void $ CallBPPInternal.populateTipAmount merchant.driverOfferApiKey merchant.driverOfferBaseUrl ride.bppRideId.getId tipRequest.amount.amount
        QRide.updateTipByRideId mbTipAmount rideId
      else do
        fareBreakups <- SFareBreakupInfo.getFareBreakupsWithFallback rideId.getId Domain.Types.FareBreakup.RIDE (runInReplica $ QFareBreakup.findAllByEntityIdAndEntityType rideId.getId Domain.Types.FareBreakup.RIDE)
        when (any (\fb -> fb.description == SFareBreakupInfo.tipFareBreakupTitle) fareBreakups) $ throwError $ InvalidRequest "Tip already added"
        -- As above: notify the BPP before charging or writing anything. If this throws after the
        -- card was already charged, the rider has paid for a tip the driver will never see, and the
        -- duplicate-tip guard above blocks them from retrying. Notifying first makes a BPP failure a
        -- clean, retryable abort.
        void $ CallBPPInternal.populateTipAmount merchant.driverOfferApiKey merchant.driverOfferBaseUrl ride.bppRideId.getId tipRequest.amount.amount
        if not ride.onlinePayment
          then do
            -- Cash ride: the rider has no saved card and the ride has no connected driver account,
            -- so there is nothing to charge. Record the tip and let the BPP tell the driver to
            -- collect it in cash; the driver-side ledger books it through the Control accounts.
            QRide.updateTipByRideId (Just tipAmount) rideId
            SFareBreakupInfo.addFareBreakupInfoItems rideId.getId Domain.Types.FareBreakup.RIDE [DFareBreakupInfo.FareBreakupInfoItem {description = SFareBreakupInfo.tipFareBreakupTitle, amount = tipAmount.amount, currency = tipAmount.currency}] (Just booking.merchantId) (Just booking.merchantOperatingCityId)
          else do
            (customerPaymentId, paymentMethodId) <- SPayment.getCustomerAndPaymentMethod booking person
            driverAccountId <- ride.driverAccountId & fromMaybeM (RideFieldNotPresent "driverAccountId")
            email <- mapM decrypt person.email
            -- The gateway charges on the tip capture too, so the tip carries the same
            -- payment charge the fare does, at the rate the ride was priced at.
            mbPaymentCharge <- Settlement.bookingPaymentChargeDetails booking
            let tipLevied = SPayment.levyPaymentChargeOn mbPaymentCharge tipRequest.amount.amount
            if ride.paymentStatus == Domain.Types.Ride.Completed
              then do
                -- Tip added after payment is captured (Completed status)
                -- Create a new payment order for the tip and capture immediately
                let createPaymentIntentServiceReq =
                      DPayment.CreatePaymentIntentServiceReq
                        { amount = tipRequest.amount.amount + tipLevied.riderGrossUp,
                          discountAmount = 0,
                          offerId = Nothing,
                          -- No platform commission on a tip, but the gateway fee on it
                          -- is still real and is recovered here.
                          applicationFeeAmount = tipLevied.applicationFee,
                          currency = tipRequest.amount.currency,
                          customer = customerPaymentId,
                          paymentMethod = paymentMethodId,
                          receiptEmail = email,
                          driverAccountId
                        }
                -- Create tip PI with distinct domainEntityId so it doesn't conflict with ride PI in findByDomainEntityId
                let tipDomainRideId = Kernel.Types.Id.Id @Domain.Types.Ride.Ride ("tip:" <> rideId.getId)
                mbTipPaymentIntentResp <- SPayment.makePaymentIntent person.merchantId person.merchantOperatingCityId booking.paymentMode person.id (Just tipDomainRideId) Nothing DOrder.RideHailing createPaymentIntentServiceReq Nothing False
                whenJust mbTipPaymentIntentResp $ \tipPaymentIntentResp -> do
                  -- Capture tip — settlement happens automatically inside chargePaymentIntent
                  offerStatsInput <- SPayment.buildOfferStatsInput person
                  tipPaymentCaptured <- SPayment.chargePaymentIntent booking.merchantId booking.merchantOperatingCityId booking.paymentMode DOrder.RideHailing tipPaymentIntentResp.paymentIntentId rideId RidePaymentFinance.settledReasonTipPayment booking.riderId offerStatsInput
                  if tipPaymentCaptured
                    then do
                      QRide.updateTipByRideId (Just tipAmount) rideId
                      let tipCtx = RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId tipAmount.currency True person.id.getId rideId.getId Nothing Nothing (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city])
                      void $ RidePaymentFinance.createTipLedger tipCtx tipRequest.amount.amount
                      RidePaymentFinance.regenerateRideTipInvoice rideId.getId tipRequest.amount.amount
                    else logError $ "Failed to capture tip payment intent: " <> tipPaymentIntentResp.paymentIntentId
              else do
                -- Tip added before payment is captured (NotInitiated or Initiated)
                -- Update existing payment intent (amount = fare + tip), create separate tip ledger entries
                totalFare <- ride.totalFare & fromMaybeM (RideFieldNotPresent "totalFare")
                fareWithTip <- totalFare `addPrice` tipAmount
                let ridePaymentChargeAmount = SPayment.paymentChargeForAppFee ride.paymentCharge ride.paymentChargeBearer
                -- The ride's own charge belongs in the app fee here as it does at
                -- assignment and completion; this path was omitting it, so the
                -- platform under-collected on any ride tipped before capture.
                let applicationFeeAmount = fromMaybe 0 ride.commission + ridePaymentChargeAmount + tipLevied.applicationFee
                let createPaymentIntentServiceReq =
                      DPayment.CreatePaymentIntentServiceReq
                        { amount = fareWithTip.amount + tipLevied.riderGrossUp,
                          discountAmount = rideCaptureDiscount,
                          offerId = Id <$> booking.selectedOfferId,
                          applicationFeeAmount,
                          currency = fareWithTip.currency,
                          customer = customerPaymentId,
                          paymentMethod = paymentMethodId,
                          receiptEmail = email,
                          driverAccountId
                        }
                -- Lookup existing order for retry handling
                mbExistingOrderId <- SPayment.getOrderIdForRide rideId
                -- Update the PI amount to include tip. We still pass the current
                -- ledger info here — the core-entries guard inside makePaymentIntent
                -- compares newTotal vs. oldTotal, and since tip is not part of
                -- ledger core (handled separately via createTipLedger), the
                -- existing core entries won't be disturbed.
                tipRideFareBreakups <- SFareBreakupInfo.getFareBreakupsWithFallback rideId.getId Domain.Types.FareBreakup.RIDE (QFareBreakup.findAllByEntityIdAndEntityType rideId.getId Domain.Types.FareBreakup.RIDE)
                let tipLedgerCtx =
                      RidePaymentFinance.applyBookingProviderFieldsToCtx booking $
                        (RidePaymentFinance.buildRiderFinanceCtx person.merchantId.getId person.merchantOperatingCityId.getId totalFare.currency True person.id.getId ride.id.getId Nothing Nothing (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city]))
                          { issuedToName = person.firstName
                          }
                let tipLedgerInfo = SPayment.buildLedgerInfoFromBreakups booking.riderTaxRates booking.fareSettlementType totalFare.amount tipRideFareBreakups rideDiscountAmount (SOffer.offerEntityIncludedCharges mbRideOfferEntity) ridePayoutAmount applicationFeeAmount tipLedgerCtx
                mbPaymentIntentResp <- SPayment.makePaymentIntent person.merchantId person.merchantOperatingCityId booking.paymentMode person.id (Just rideId) mbExistingOrderId DOrder.RideHailing createPaymentIntentServiceReq (Just tipLedgerInfo) False
                case mbPaymentIntentResp of
                  Nothing -> do
                    logDebug $ "makePaymentIntent (tip-applied): breakups=" <> show tipRideFareBreakups <> " discount=" <> show rideDiscountAmount <> " payout=" <> show ridePayoutAmount <> " platformFee=" <> show applicationFeeAmount <> " -> ledgerInfo=" <> show tipLedgerInfo
                    -- Create separate PENDING tip ledger entry via dedicated function
                    let tipCtx = RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId tipAmount.currency True person.id.getId rideId.getId Nothing Nothing (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city])
                    void $ RidePaymentFinance.createTipLedger tipCtx tipRequest.amount.amount
                    when (ride.status == Domain.Types.RideStatus.COMPLETED) $ do
                      let discountApplicableFareAmountTaxIncl = snd (SOffer.offerFareCtx booking.fareSettlementType totalFare.amount tipRideFareBreakups)
                      SPayment.zeroEffectivePaymentDueToOffer booking.merchantId booking.merchantOperatingCityId rideId person booking.selectedOfferId fareWithTip.currency discountApplicableFareAmountTaxIncl rideDiscountAmount tipLedgerInfo booking
                      RidePaymentFinance.regenerateRideTipInvoice rideId.getId tipAmount.amount
                  Just paymentIntentResp -> do
                    -- Create separate PENDING tip ledger entry via dedicated function
                    let tipCtx = RidePaymentFinance.buildRiderFinanceCtx booking.merchantId.getId booking.merchantOperatingCityId.getId tipAmount.currency True person.id.getId rideId.getId Nothing Nothing (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city])
                    void $ RidePaymentFinance.createTipLedger tipCtx tipRequest.amount.amount
                    -- Capture immediately — old auth was cancelled, new PI needs fresh capture
                    when (ride.status == Domain.Types.RideStatus.COMPLETED) $ do
                      offerStatsInput <- SPayment.buildOfferStatsInput person
                      paymentCaptured <- SPayment.chargePaymentIntent booking.merchantId booking.merchantOperatingCityId booking.paymentMode DOrder.RideHailing paymentIntentResp.paymentIntentId rideId RidePaymentFinance.settledReasonRidePayment booking.riderId offerStatsInput
                      if paymentCaptured
                        then do
                          QRide.markPaymentStatus Domain.Types.Ride.Completed rideId
                          RidePaymentFinance.regenerateRideTipInvoice rideId.getId tipAmount.amount
                          SPayment.notifyBppPaymentStatus True rideId
                        else do
                          QRide.markPaymentStatus Domain.Types.Ride.Failed rideId
                          SPayment.notifyBppPaymentStatus False rideId
                          logError $ "Failed to capture payment intent after tip: " <> paymentIntentResp.paymentIntentId
                QRide.updateTipByRideId (Just tipAmount) rideId
                let tipFarePrice = mkPriceFromAPIEntity tipRequest.amount
                SFareBreakupInfo.addFareBreakupInfoItems rideId.getId Domain.Types.FareBreakup.RIDE [DFareBreakupInfo.FareBreakupInfoItem {description = SFareBreakupInfo.tipFareBreakupTitle, amount = tipFarePrice.amount, currency = tipFarePrice.currency}] (Just booking.merchantId) (Just booking.merchantOperatingCityId)
  return Success

applicationFeeAmountForTipAmount :: API.Types.UI.RidePayment.AddTipRequest -> HighPrecMoney
applicationFeeAmountForTipAmount tipRequest = do
  let cardFixedCharges = HighPrecMoney 0.3
  let cardPercentageCharges = 0.029 -- 2.9%
  HighPrecMoney (tipRequest.amount.amount.getHighPrecMoney * cardPercentageCharges) + cardFixedCharges

getPaymentCustomer ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Environment.Flow Kernel.External.Payment.Interface.Types.CreateCustomerResp
  )
getPaymentCustomer (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  getcustomer person

postPaymentRefundRequestCreate ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
    API.Types.UI.RidePayment.RefundRequestReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postPaymentRefundRequestCreate (mbPersonId, _) rideId req = do
  let h =
        RefundRequestCreateHandler
          { validateRefundRequester = \booking -> do
              personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
              unless (booking.riderId == personId) $ throwError $ InvalidRequest "Person is not the owner of the ride",
            mkRefundRequestRow = \ctx -> do
              -- Component-wise only — refundComponents required, no whole-amount fallback.
              when (null req.refundComponents) $ throwError (InvalidRequest "refundComponents required")
              validateRefundComponents rideId ctx.booking req.refundComponents
              -- ownership (booking.riderId == caller) is enforced by validateRefundRequester above,
              -- so the path's personId is safely ctx.booking.riderId inside the shared helper
              evidenceS3Path <- uploadRefundEvidence req.evidence req.fileType req.reqContentType ctx rideId
              let requestedAmount = Just (sum (map (\c -> c.amount.amount) req.refundComponents))
                  refundsAmount = Nothing -- admin sets at /respond/approve
                  refundsTries = 0 -- no Stripe attempts yet
                  deductFromDriver = Nothing -- admin chooses absorb-vs-clawback at /respond/approve
                  requestedRefundComponents = Just (map (\c -> DRefundRequest.RefundComponentAmount {amount = c.amount.amount, component = c.component}) req.refundComponents)
              -- admin fixes the approved breakdown at /respond/approve; create leaves it unset.
              buildRefundRequestRow ctx evidenceS3Path req.code req.description requestedAmount refundsAmount refundsTries DRefundRequest.OPEN deductFromDriver requestedRefundComponents Nothing,
            postCreate = \_ -> pure Success
          }
  createPaymentRefundRequest h rideId

validateContentType ::
  Kernel.Prelude.Maybe S3.FileType ->
  Kernel.Prelude.Maybe Text ->
  Environment.Flow Text
validateContentType mbFileType mbContentType = do
  fileType <- mbFileType & fromMaybeM (InvalidRequest "fileType is required")
  reqContentType <- mbContentType & fromMaybeM (InvalidRequest "reqContentType is required")
  case fileType of
    S3.Image -> case reqContentType of
      "image/png" -> pure "png"
      "image/jpeg" -> pure "jpg"
      _ -> throwError $ FileFormatNotSupported reqContentType
    _ -> throwError $ FileFormatNotSupported reqContentType

-- | Validate + upload optional refund evidence; returns the S3 path. Shared by the customer
--   create and the dashboard initiate.
uploadRefundEvidence ::
  Kernel.Prelude.Maybe Text ->
  Kernel.Prelude.Maybe S3.FileType ->
  Kernel.Prelude.Maybe Text ->
  ValidatedRefundContext ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Environment.Flow (Kernel.Prelude.Maybe Text)
uploadRefundEvidence mbEvidence mbFileType mbContentType ctx rideId =
  forM mbEvidence $ \evidence -> do
    imageExtension <- validateContentType mbFileType mbContentType
    path <- createPath ctx.booking.merchantId ctx.booking.riderId rideId ctx.refundPurpose imageExtension
    fork "S3 Put Image" do
      Redis.withWaitAndLockRedis (imageS3Lock path) 5 50000 $
        S3.put (Text.unpack path) evidence
    pure path

refundRequestProccessingKey :: Kernel.Types.Id.Id DPaymentOrder.PaymentOrder -> Text
refundRequestProccessingKey = SPayment.refundRequestProccessingKey

imageS3Lock :: Text -> Text
imageS3Lock path = "image-s3-lock-" <> path

buildRefundRequestRow ::
  ValidatedRefundContext ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  DRefundRequest.RefundRequestCode ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney ->
  Kernel.Prelude.Int ->
  DRefundRequest.RefundRequestStatus ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe [DRefundRequest.RefundComponentAmount] ->
  Kernel.Prelude.Maybe [DRefundRequest.RefundComponentAmount] ->
  Environment.Flow DRefundRequest.RefundRequest
buildRefundRequestRow ctx evidenceS3Path code description requestedAmount refundsAmount refundsTries status deductFromDriver requestedRefundComponents approvedRefundedComponents = do
  newId <- generateGUID
  now <- getCurrentTime
  pure
    DRefundRequest.RefundRequest
      { id = newId,
        orderId = ctx.orderId,
        transactionId = ctx.transaction.id,
        transactionAmount = ctx.transaction.amount,
        currency = ctx.transaction.currency,
        refundPurpose = ctx.refundPurpose,
        personId = ctx.booking.riderId,
        merchantId = ctx.booking.merchantId,
        merchantOperatingCityId = ctx.booking.merchantOperatingCityId,
        requestedAmount,
        refundsAmount,
        refundsTries,
        status,
        code,
        description,
        deductFromDriver,
        requestedRefundComponents,
        approvedRefundedComponents,
        evidenceS3Path,
        responseDescription = Nothing,
        refundsId = Nothing,
        createdAt = now,
        updatedAt = now
      }

-- | Build per-component refund splits from the row's approved components, each split into fare + VAT
--   by the ride's breakup ratio. Throws if approved components are absent (approve always sets them).
computeRefundSplits ::
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  DRefundRequest.RefundRequest ->
  FinanceCtx ->
  Environment.Flow [RidePaymentFinance.RefundComponentSplit]
computeRefundSplits rideId refundRequest ctx = do
  componentAmounts <- refundableAmounts rideId ctx
  case refundRequest.approvedRefundedComponents of
    Just comps@(_ : _) -> pure (map (splitComponent componentAmounts) comps)
    _ -> throwError (InternalError $ "Refund splits require approved components; refundRequest for ride " <> rideId.getId <> " has none")
  where
    splitComponent componentAmounts comp =
      let (fareTot, vatTot) = componentAmounts comp.component
          tot = fareTot + vatTot
          fareAmt = if tot > 0 then comp.amount * fareTot / tot else comp.amount
          share = if tot > 0 then comp.amount / tot else 0
       in RidePaymentFinance.RefundComponentSplit comp.component fareAmt (comp.amount - fareAmt) share

refundableAmounts ::
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  FinanceCtx ->
  Environment.Flow (Domain.Types.FareBreakup.RefundFareComponent -> (Kernel.Types.Common.HighPrecMoney, Kernel.Types.Common.HighPrecMoney))
refundableAmounts rideId ctx = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  if ride.status == Domain.Types.RideStatus.CANCELLED
    then do
      settledEntries <- filter (\e -> e.status == LE.SETTLED) <$> RidePaymentFinance.findRidePaymentEntries rideId.getId
      pure $ \case
        Domain.Types.FareBreakup.CANCELLATION_FEE -> (RidePaymentFinance.sumByRefType RidePaymentFinance.ridePaymentRefCancellationFee settledEntries, sum [RidePaymentFinance.sumByRefType (RidePaymentFinance.ridePaymentRefCancellationGST taxRegime) settledEntries | taxRegime <- RidePaymentFinance.taxRegimes])
        _ -> (0, 0)
    else do
      booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
      mbOfferEntity <- QOfferEntity.findByEntityIdAndEntityType rideId.getId DOfferEntity.RIDE
      fareBreakups <-
        SFareBreakupInfo.getFareBreakupsWithFallback
          rideId.getId
          Domain.Types.FareBreakup.RIDE
          (QFareBreakup.findAllByEntityIdAndEntityType rideId.getId Domain.Types.FareBreakup.RIDE)
      let li = SPayment.buildLedgerInfoFromBreakups booking.riderTaxRates booking.fareSettlementType (maybe booking.estimatedFare.amount (.amount) ride.totalFare) fareBreakups (maybe 0 (.discountAmount) mbOfferEntity) (SOffer.offerEntityIncludedCharges mbOfferEntity) 0 0 ctx
          (platformFeeBase, platformFeeTax) = (FB.componentLines ((\fb -> FB.BreakupLine fb.description fb.amount.amount) <$> fareBreakups)).platformFee
          rideFareGross = li.rideFare + li.gstAmount
          netOfDiscount = if rideFareGross > 0 then (rideFareGross - (li.offerDiscountAmount - FB.chargesDiscountTotal li.offerChargesDiscount)) / rideFareGross else 1
      when (li.airportEntryFee + li.airportEntryFeeTax > 0) $
        throwError (InvalidRequest "Refund is not available for this ride as it includes an airport entry fee")
      when (platformFeeBase + platformFeeTax > 0) $
        throwError (InvalidRequest "Refund is not available for this ride as it includes a platform fee")
      pure $ \case
        Domain.Types.FareBreakup.RIDE_FARE -> (li.rideFare * netOfDiscount, li.gstAmount * netOfDiscount)
        Domain.Types.FareBreakup.TOLL -> (li.tollFare - fst li.offerChargesDiscount.toll, li.tollVatAmount - snd li.offerChargesDiscount.toll)
        Domain.Types.FareBreakup.PARKING -> (li.parkingCharge - fst li.offerChargesDiscount.parking, li.parkingChargeVat - snd li.offerChargesDiscount.parking)
        Domain.Types.FareBreakup.CANCELLATION_FEE -> (li.cancellationCharge - fst li.offerChargesDiscount.cancellationFee, li.cancellationTax - snd li.offerChargesDiscount.cancellationFee)

-- | Build the per-component refund DTOs the BPP consumes (FareComponent → its Text tag).
mkRefundLedgerComponents :: [RidePaymentFinance.RefundComponentSplit] -> [CallBPPInternal.RefundLedgerComponent]
mkRefundLedgerComponents =
  map (\s -> CallBPPInternal.RefundLedgerComponent {component = s.component, fareAmount = s.fareAmount, taxAmount = s.vatAmount, refundShare = s.refundShare})

createPath ::
  (MonadTime m, MonadReader r m, HasField "s3Env" r (S3Env m)) =>
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  DRefundRequest.RefundPurpose ->
  Text ->
  m Text
createPath merchantId personId rideId refundPurpose imageExtension = do
  pathPrefix <- asks (.s3Env.pathPrefix)
  now <- getCurrentTime
  let fileName = Text.replace (Text.singleton ':') (Text.singleton '-') (Text.pack $ iso8601Show now)
  return
    ( pathPrefix <> "/payment-refunds/" <> "org-" <> merchantId.getId <> "/"
        <> personId.getId
        <> "/"
        <> rideId.getId
        <> "/"
        <> show refundPurpose
        <> "/"
        <> fileName
        <> "."
        <> imageExtension
    )

getPaymentRefundRequest ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
    Environment.Flow API.Types.UI.RidePayment.RefundRequestListResp
  )
getPaymentRefundRequest (mbPersonId, _merchantId) rideId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  -- Cash/offline rides have no payment order — legitimately no refunds, not a 500.
  SPayment.getOrderIdForRide rideId >>= \case
    Nothing -> pure $ API.Types.UI.RidePayment.RefundRequestListResp {refundRequests = []}
    Just orderId -> do
      rows <- QRefundRequest.findAllByOrderId orderId
      forM_ rows $ \rr ->
        unless (rr.personId == personId) $
          throwError $ InvalidRequest "Person is not the owner of the ride"
      mbPerson <- if any (isJust . defaultRefundDescriptionOf . (.description)) rows then QPerson.findById personId else pure Nothing
      items <- forM (sortOn (Down . (.createdAt)) rows) $ \rr -> do
        evidence <- fetchEvidenceFromS3 rr
        description <- case mbPerson of
          Just person -> refundDescriptionText person.merchantOperatingCityId person.language rr.description
          Nothing -> pure (textAsReceived rr.description)
        mbRefunds <- join <$> mapM HQRefunds.findById rr.refundsId
        pure $ mkRefundRequestResp rideId rr description evidence (refundSupportReferences <$> mbRefunds)
      pure $ API.Types.UI.RidePayment.RefundRequestListResp {refundRequests = items}

-- | The description an admin- or agent-initiated refund is saved with when none is typed, and the key
-- the refund screens read it by.
defaultRefundDescription :: Bool -> (RiderTranslationKey, Text)
defaultRefundDescription autoApprove =
  if autoApprove
    then (Refund_Description_AdminInitiated, "Admin-initiated refund")
    else (Refund_Description_AgentInitiated, "Agent-initiated refund")

-- | The key and English of a stored description that reads as one of the defaults; Nothing for any other.
defaultRefundDescriptionOf :: Text -> Maybe (RiderTranslationKey, Text)
defaultRefundDescriptionOf description = find ((== description) . snd) (map defaultRefundDescription [True, False])

-- | A refund's description as the translatable text of an API field: a default one by its key in the
-- reader's language, a typed one as typed.
refundDescriptionText :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> Maybe Language -> Text -> Environment.Flow TranslatedText
refundDescriptionText merchantOperatingCityId mbLanguage description = case defaultRefundDescriptionOf description of
  Just (key, english) -> translatedTextWithFallback english <$> CQTranslations.findTextByKey merchantOperatingCityId mbLanguage key
  Nothing -> pure (textAsReceived description)

-- | Per-component fare+tax breakdown for a ride — the refundable options feeding
--   refundRequest/create. Reuses 'buildLedgerInfoFromBreakups' with appFee=0, so RideFare is the
--   FULL customer-paid fare (commission embedded); 'components = Nothing' for legacy rides
--   whose breakup has no structured tags.
getPaymentFareBreakup ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
    Environment.Flow API.Types.UI.RidePayment.FareBreakupRes
  )
getPaymentFareBreakup (mbPersonId, _merchantId) rideId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  unless (booking.riderId == personId) $ throwError $ InvalidRequest "Person is not the owner of the ride"
  getFareBreakupForRide rideId booking

-- | Auth-free core of 'getPaymentFareBreakup'. Callers own the access check:
--   the rider endpoint verifies ride ownership, the dashboard endpoint
--   (Domain.Action.Dashboard.AppManagement.Payment) verifies merchant/city.
getFareBreakupForRide ::
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Domain.Types.Booking.Booking ->
  Environment.Flow API.Types.UI.RidePayment.FareBreakupRes
getFareBreakupForRide rideId booking = do
  let currency = booking.estimatedFare.currency
  let ctx =
        RidePaymentFinance.buildRiderFinanceCtx
          booking.merchantId.getId
          booking.merchantOperatingCityId.getId
          currency
          True
          booking.riderId.getId
          rideId.getId
          Nothing
          Nothing
          (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city])
  componentAmounts <- refundableAmounts rideId ctx
  let toPrice amt = mkRoundedPriceAPIEntity (mkPrice (Just currency) amt)
      refundable = [(c, componentAmounts c) | c <- [minBound .. maxBound]]
  pure $
    API.Types.UI.RidePayment.FareBreakupRes
      { components =
          Just
            [ API.Types.UI.RidePayment.FareBreakupComponent {component = c, exclTax = toPrice excl, tax = toPrice tax, total = toPrice (excl + tax)}
              | (c, (excl, tax)) <- refundable,
                excl + tax > 0
            ],
        totalAmount = toPrice (sum [excl + tax | (_, (excl, tax)) <- refundable])
      }

mkRefundRequestResp ::
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  DRefundRequest.RefundRequest ->
  TranslatedText ->
  Maybe Text ->
  Maybe SupportReferences ->
  API.Types.UI.RidePayment.RefundRequestResp
mkRefundRequestResp rideId DRefundRequest.RefundRequest {..} translatedDescription evidence supportReferences =
  API.Types.UI.RidePayment.RefundRequestResp
    { rideId = rideId,
      description = translatedDescription,
      refundsAmount = mkRoundedPriceAPIEntity . mkPrice (Just currency) <$> refundsAmount,
      requestedAmount = mkRoundedPriceAPIEntity . mkPrice (Just currency) <$> requestedAmount,
      transactionAmount = mkRoundedPriceAPIEntity (mkPrice (Just currency) transactionAmount),
      ..
    }

data RefundRequestInfoHandler resp = RefundRequestInfoHandler
  { validateRefundRequestOwner :: DRefundRequest.RefundRequest -> Environment.Flow (),
    mkRefundRequestInfoResp :: DRefundRequest.RefundRequest -> Maybe Text -> Maybe PaymentInterface.RefundStatus -> Maybe Text -> Maybe SupportReferences -> resp,
    fetchRefunds :: Kernel.Types.Id.Id DRefunds.Refunds -> Environment.Flow (Maybe DRefunds.Refunds) -- required only for error code and status
  }

-- | Caller resolves which refund_request row to refresh (dashboard does this by refundRequestId).
--   Lock per-orderId so concurrent siblings serialize on the cumulative-budget reads.
fetchPaymentRefundRequestInfo ::
  forall resp.
  RefundRequestInfoHandler resp ->
  Maybe Bool ->
  DRefundRequest.RefundRequest ->
  Environment.Flow resp
fetchPaymentRefundRequestInfo h refreshRefunds refundRequest = do
  let orderId = refundRequest.orderId
  eResult <- Redis.whenWithLockRedisAndReturnValue (refundRequestProccessingKey orderId) 60 $ do
    h.validateRefundRequestOwner refundRequest
    evidence <- fetchEvidenceFromS3 refundRequest
    if refreshRefunds == Just True
      then do
        -- refresh is possible only if refund object already created on payment gateway side
        rideId <- SPayment.getRideIdForOrder orderId >>= fromMaybeM (InternalError $ "No ride mapping found for order: " <> orderId.getId)
        ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
        booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
        mbResult <- SPayment.getRefundStatusForOrder refundRequest.merchantId refundRequest.merchantOperatingCityId booking.paymentMode refundRequest.orderId refundRequest.refundsId
        case mbResult of
          Nothing -> pure $ h.mkRefundRequestInfoResp refundRequest evidence Nothing Nothing Nothing
          Just result -> do
            let updStatus = SPayment.refundStatusToRequestStatus result.status
                refundId = Kernel.Types.Id.Id result.refundId
            processRefundResult refundRequest updStatus (Just refundId)
            let updRefundRequest = refundRequest{DRefundRequest.refundsId = Just refundId, DRefundRequest.status = updStatus}
            mbRefunds <- h.fetchRefunds refundId
            pure $ h.mkRefundRequestInfoResp updRefundRequest evidence (Just result.status) result.errorCode (refundSupportReferences <$> mbRefunds)
      else do
        mbRefunds <- case refundRequest.refundsId of
          Just refundsId -> h.fetchRefunds refundsId
          Nothing -> pure Nothing
        pure $ h.mkRefundRequestInfoResp refundRequest evidence (mbRefunds <&> (.status)) (mbRefunds >>= (.errorCode)) (refundSupportReferences <$> mbRefunds)

  case eResult of
    Left () -> do
      logError $ "Order refund locked: " <> orderId.getId
      throwError (InvalidRequest "Order refund locked")
    Right result -> return result

data ValidatedRefundContext = ValidatedRefundContext
  { orderId :: Kernel.Types.Id.Id DPaymentOrder.PaymentOrder,
    ride :: Domain.Types.Ride.Ride,
    booking :: Domain.Types.Booking.Booking,
    refundPurpose :: DRefundRequest.RefundPurpose,
    transaction :: DPaymentTransaction.PaymentTransaction,
    existingRequests :: [DRefundRequest.RefundRequest]
  }

data RefundRequestCreateHandler resp = RefundRequestCreateHandler
  { validateRefundRequester :: Domain.Types.Booking.Booking -> Environment.Flow (),
    mkRefundRequestRow :: ValidatedRefundContext -> Environment.Flow DRefundRequest.RefundRequest,
    postCreate :: DRefundRequest.RefundRequest -> Environment.Flow resp
  }

createPaymentRefundRequest ::
  forall resp.
  RefundRequestCreateHandler resp ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Environment.Flow resp
createPaymentRefundRequest h rideId = do
  orderId <- SPayment.getOrderIdForRide rideId >>= fromMaybeM (InvalidRequest $ "No payment order found for ride " <> rideId.getId <> " — cash/offline rides cannot be refunded")
  eResult <- Redis.whenWithLockRedisAndReturnValue (refundRequestProccessingKey orderId) 60 $ do
    existingRequests <- QRefundRequest.findAllByOrderId orderId
    when (any (\r -> r.status `elem` [DRefundRequest.OPEN, DRefundRequest.APPROVED]) existingRequests) $
      throwError (InvalidRequest $ "A refund request is already in process for this order; please retry after it is resolved. Order: " <> orderId.getId)
    ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
    -- Per-city kill-switch: refunds are rejected outright unless the city's rider_config enables them.
    riderConfig <-
      getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
        >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
    unless (fromMaybe False riderConfig.enablePaymentRefunds) $
      throwError (InvalidRequest "Payment refunds are not enabled for this city")
    h.validateRefundRequester booking
    refundPurpose <- case ride.status of
      Domain.Types.RideStatus.COMPLETED -> pure DRefundRequest.RIDE_FARE
      Domain.Types.RideStatus.CANCELLED -> pure DRefundRequest.CANCELLATION_FEE
      _ -> throwError $ RideInvalidStatus ("Refund request available only for COMPLETED or CANCELLED ride. Ride status: " <> show ride.status)
    unless (ride.paymentStatus == Domain.Types.Ride.Completed) $
      throwError (RideInvalidStatus $ "Ride payment is not completed yet. Payment status: " <> show ride.paymentStatus)
    unless ride.onlinePayment $ throwError (InvalidRequest "Could not refund cash ride")
    -- We need earliest transaction in case if we have more than one transaction (ride fare and ride tip)
    -- Later we can add transactions differentiation based on purpose: RIDE_FARE | RIDE_TIP | CANCELLATION_FEE
    transaction <- HQPaymentTransaction.findEarliestChargedTransactionByOrderId orderId >>= fromMaybeM (InvalidRequest "No transaction found for refund")
    let ctx = ValidatedRefundContext {orderId, ride, booking, refundPurpose, transaction, existingRequests}
    refundRequest <- h.mkRefundRequestRow ctx
    QRefundRequest.create refundRequest
    QRide.updateRefundRequestStatus (Just refundRequest.status) rideId
    h.postCreate refundRequest
  case eResult of
    Left () -> do
      logError $ "Order refund locked for ride: " <> rideId.getId
      throwError (InvalidRequest "Order refund already in progress")
    Right result -> return result

-- | Per-component ledger-driven cap check: for each requested component, already-refunded
--   (SETTLED legs) + requested must not exceed the component's total (fare + VAT) from the
--   ride fare-breakup. Used instead of the cumulative-total check for per-component requests.
validateRefundComponents ::
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Domain.Types.Booking.Booking ->
  [API.Types.UI.RidePayment.RefundComponentReq] ->
  Environment.Flow ()
validateRefundComponents rideId booking comps = do
  let ctx =
        RidePaymentFinance.buildRiderFinanceCtx
          booking.merchantId.getId
          booking.merchantOperatingCityId.getId
          booking.estimatedFare.currency
          True
          booking.riderId.getId
          rideId.getId
          Nothing
          Nothing
          (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city])
  componentAmounts <- refundableAmounts rideId ctx
  refundEntries <- RidePaymentFinance.getRefundLegEntries rideId.getId
  forM_ comps $ \c -> do
    let cap = uncurry (+) (componentAmounts c.component)
        requested = c.amount.amount
        already = RidePaymentFinance.settledRefundByComponent refundEntries c.component
    -- Compare at currency precision: the app only ever sees cent-rounded totals (PriceAPIEntity
    -- rounds at serialization) and echoes them back, so a raw comparison spuriously rejects a
    -- full-component refund whenever the true cap rounds up (e.g. cap 25.7953 shown as 25.80).
    when (roundAmountByCurrency booking.estimatedFare.currency (already + requested) > roundAmountByCurrency booking.estimatedFare.currency cap) $
      throwError
        ( InvalidRequest $
            "Refund for " <> show c.component <> " (already " <> show already <> " + requested " <> show requested
              <> ") exceeds the refundable cap "
              <> show cap
        )

-- | Side-effects for the OPEN→APPROVED transition. Called from Dashboard /respond
--   and /initiate after the row's status flip.
processRefundRaised :: DRefundRequest.RefundRequest -> Environment.Flow ()
processRefundRaised refundRequest = do
  rideId <- SPayment.getRideIdForOrder refundRequest.orderId >>= fromMaybeM (InternalError $ "No ride mapping found for order: " <> refundRequest.orderId.getId)
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  let amount = fromMaybe refundRequest.transactionAmount refundRequest.refundsAmount
      ctx =
        RidePaymentFinance.buildRiderFinanceCtx
          booking.merchantId.getId
          booking.merchantOperatingCityId.getId
          refundRequest.currency
          True
          refundRequest.personId.getId
          rideId.getId
          Nothing
          Nothing
          (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city])
  splits <- computeRefundSplits rideId refundRequest ctx
  discountRecovery <-
    if refundRequest.deductFromDriver == Just True
      then RidePaymentFinance.refundDiscountRecovery splits <$> RidePaymentFinance.findRidePaymentEntries rideId.getId
      else pure 0
  RidePaymentFinance.createRefundRaisedLedger ctx (RidePaymentFinance.ledgerTaxRegime booking.riderTaxRates [] ctx) refundRequest.id splits discountRecovery >>= \case
    Left err -> throwError $ InternalError $ "Failed to write refund raise ledger for refund request " <> refundRequest.id.getId <> ": " <> show err
    Right _ -> pure ()
  merchant <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantNotFound booking.merchantId.getId)
  CallBPPInternal.refundLedger merchant.driverOfferApiKey merchant.driverOfferBaseUrl ride.bppRideId.getId $
    CallBPPInternal.RefundLedgerReq
      { refundRequestId = refundRequest.id.getId,
        refundsAmount = amount,
        deductFromDriver = refundRequest.deductFromDriver,
        refundRequestStatus = CallBPPInternal.APPROVED,
        refundComponents = Just (mkRefundLedgerComponents splits)
      }

-- | Side-effects for the APPROVED→REFUNDED transition. Dispatched by processRefundResult
--   when Stripe confirms success.
processRefundSucceeded :: DRefundRequest.RefundRequest -> Environment.Flow ()
processRefundSucceeded refundRequest = do
  rideId <- SPayment.getRideIdForOrder refundRequest.orderId >>= fromMaybeM (InternalError $ "No ride mapping found for order: " <> refundRequest.orderId.getId)
  -- Re-fire guard: the 3 status-refresh hooks can re-enter this REFUNDED transition, and the
  -- cumulative refund invoice would double-count, so gate the one-shot side-effects (invoice,
  -- BPP call) on the ledger dedup signal. The settle+zero-out is NOT gated: it is internally
  -- idempotent, so a re-fire heals a crash between the settle and the zero-out reversal.
  alreadyRecorded <- RidePaymentFinance.refundSucceededAlreadyRecorded refundRequest.id
  when alreadyRecorded $
    logInfo $ "processRefundSucceeded: refundRequest " <> refundRequest.id.getId <> " already has settled legs; skipping invoice + BPP REFUNDED call"
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  let amount = fromMaybe refundRequest.transactionAmount refundRequest.refundsAmount
      ctx =
        RidePaymentFinance.buildRiderFinanceCtx
          booking.merchantId.getId
          booking.merchantOperatingCityId.getId
          refundRequest.currency
          True
          refundRequest.personId.getId
          rideId.getId
          Nothing
          Nothing
          (listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city])
  void $ RidePaymentFinance.createRefundSucceededLedger refundRequest.id
  unless alreadyRecorded $ do
    splits <- computeRefundSplits rideId refundRequest ctx
    refundInvoiceCreated <- RidePaymentFinance.createRefundInvoice rideId.getId refundRequest.id.getId splits
    when refundInvoiceCreated $
      SInvoiceEmailSchedule.scheduleInvoiceEmail booking.merchantId booking.merchantOperatingCityId rideId DET.REFUND_INVOICE (Just refundRequest.id.getId)
    merchant <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantNotFound booking.merchantId.getId)
    CallBPPInternal.refundLedger merchant.driverOfferApiKey merchant.driverOfferBaseUrl ride.bppRideId.getId $
      CallBPPInternal.RefundLedgerReq
        { refundRequestId = refundRequest.id.getId,
          refundsAmount = amount,
          deductFromDriver = refundRequest.deductFromDriver,
          refundRequestStatus = CallBPPInternal.REFUNDED,
          refundComponents = Just (mkRefundLedgerComponents splits) -- BPP builds its per-component refund + negative Commission invoices from these
        }

-- | APPROVED→FAILED: void the pending refund legs on both BAP and BPP (no invoice — none until
--   success). Idempotent; processRefundResult only calls this on a genuine status transition.
processRefundFailed :: DRefundRequest.RefundRequest -> Environment.Flow ()
processRefundFailed refundRequest = do
  rideId <- SPayment.getRideIdForOrder refundRequest.orderId >>= fromMaybeM (InternalError $ "No ride mapping found for order: " <> refundRequest.orderId.getId)
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  let amount = fromMaybe refundRequest.transactionAmount refundRequest.refundsAmount
  RidePaymentFinance.voidRefundRaisedLedger refundRequest.id
  merchant <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantNotFound booking.merchantId.getId)
  CallBPPInternal.refundLedger merchant.driverOfferApiKey merchant.driverOfferBaseUrl ride.bppRideId.getId $
    CallBPPInternal.RefundLedgerReq
      { refundRequestId = refundRequest.id.getId,
        refundsAmount = amount,
        deductFromDriver = refundRequest.deductFromDriver,
        refundRequestStatus = CallBPPInternal.FAILED,
        refundComponents = Nothing
      }

-- | Apply an async Stripe result to an APPROVED refund_request: update status + notify, then
--   dispatch side-effects — REFUNDED settles + invoices, FAILED voids (BAP + BPP). Idempotent
--   (re-fire with same status is a no-op). Shared by all 3 hooks (approve/retry, webhook, /info).
processRefundResult ::
  DRefundRequest.RefundRequest ->
  DRefundRequest.RefundRequestStatus ->
  Maybe (Kernel.Types.Id.Id DRefunds.Refunds) ->
  Environment.Flow ()
processRefundResult refundRequest updStatus mbRefundsId =
  if refundRequest.status /= updStatus || (isJust mbRefundsId && refundRequest.refundsId /= mbRefundsId)
    then do
      case mbRefundsId of
        Just rid -> QRefundRequest.updateRefundIdAndStatus (Just rid) updStatus refundRequest.id
        Nothing -> QRefundRequest.updateRefundStatus updStatus refundRequest.id
      rideId <- SPayment.getRideIdForOrder refundRequest.orderId >>= fromMaybeM (InternalError $ "No ride mapping found for order: " <> refundRequest.orderId.getId)
      QRide.updateRefundRequestStatus (Just updStatus) rideId
      let updRefundRequest = refundRequest{DRefundRequest.status = updStatus, DRefundRequest.refundsId = mbRefundsId <|> refundRequest.refundsId}
      Notify.notifyRefunds updRefundRequest
      -- Canonical money status on the kernel transfer row (keyed by the Refunds attempt
      -- id); the refund ledger legs below are unchanged. Missing row = pre-migration.
      whenJust ((,) <$> updRefundRequest.refundsId <*> FinanceRails.refundRequestStatusToTransferStatus updStatus) $ \(rid, transferStatus) ->
        FinanceRails.updateRideRefundTransferStatus rid.getId Nothing transferStatus
      when (updStatus == DRefundRequest.REFUNDED) $ processRefundSucceeded updRefundRequest
      when (updStatus == DRefundRequest.FAILED) $ processRefundFailed updRefundRequest
    else logInfo $ "processRefundResult: no-op for refundRequest " <> refundRequest.id.getId <> " — status already " <> show updStatus <> "; side-effects (BAP settle/invoice, BPP call) not re-fired"

fetchEvidenceFromS3 :: DRefundRequest.RefundRequest -> Environment.Flow (Maybe Text)
fetchEvidenceFromS3 refundRequest = forM refundRequest.evidenceS3Path $ \evidenceS3Path -> do
  eImage <-
    Redis.whenWithLockRedisAndReturnValue (imageS3Lock evidenceS3Path) 60 $
      S3.get $ Text.unpack evidenceS3Path
  case eImage of
    Left _err -> do
      logError $ "Evidence image locked: " <> refundRequest.orderId.getId
      throwError (InvalidRequest "Evidence image locked")
    Right image -> pure image

-- | Internal data type for single pending ride payment info
-- Note: With the new approach, only one ride can have pending payment at a time
-- because we capture pending payments before allowing a new ride
-- | SIMPLIFIED: Get pending dues for authenticated rider using invoice-based approach
-- Returns dues from FAILED invoices on most recent ride, excluding TIP and already-settled invoices
getPaymentGetDueAmount ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Environment.Flow API.Types.UI.RidePayment.GetDueAmountResp
  )
getPaymentGetDueAmount (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  duesResp <- SPayment.getDuesForPerson person
  pure $ maybe duesResp (`roundPriceByCurrency` duesResp) duesResp.currency

-- | SIMPLIFIED: Clear pending dues by creating NEW payment order and DEBT_SETTLEMENT invoice
-- Creates a new order for the total due amount and settles parent invoices on success
postPaymentClearDues ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    API.Types.UI.RidePayment.ClearDuesReq ->
    Environment.Flow API.Types.UI.RidePayment.ClearDuesResp
  )
postPaymentClearDues (mbPersonId, _merchantId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  duesResp <- SPayment.getDuesForPerson person
  duesPaymentService <- TPayment.resolvePaymentServiceByMode (.createPaymentIntent) person.merchantOperatingCityId Nothing
  when (maybe True (\currency -> not (PaymentInterface.isChargeableAmount duesPaymentService currency duesResp.totalDueAmount)) duesResp.currency || null duesResp.rides) $
    throwError $ InvalidRequest "No pending dues to clear"
  paymentMethodId <- case req.paymentMethodId of
    Just pmId ->
      findCustomerCard person pmId >>= \case
        Nothing -> throwError $ InvalidRequest "Payment method doesn't belong to Customer"
        Just _ -> return pmId
    Nothing -> SPayment.getDefaultPaymentMethodForDues person
  SPayment.clearDuesForPerson person paymentMethodId

-- | Capture PENDING payment for a ride. Settles ledger entries and updates ride status.
--   Returns error if no pending entries found or caller is not the ride owner.
postPaymentRideCapture ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
    Environment.Flow APISuccess
  )
postPaymentRideCapture (mbPersonId, _merchantId) rideId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  Redis.withWaitAndLockRedisWithTimeout (SPayment.paymentJobExecLockKey rideId.getId) 10 20 50000 $ do
    pendingEntries <- RidePaymentFinance.findUnsettledRidePaymentEntries rideId.getId
    when (null pendingEntries) $
      throwError $ InvalidRequest "No pending payment found for this ride"
    ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
    unless (booking.riderId == personId) $
      throwError $ InvalidRequest "Person is not the owner of the ride"
    orderId <- SPayment.getOrderIdForRide rideId >>= fromMaybeM (InvalidRequest "No payment order found for this ride")
    paymentOrder <- QPaymentOrder.findById orderId >>= fromMaybeM (InvalidRequest "Payment order not found")
    let paymentIntentId = paymentOrder.paymentServiceOrderId
    offerStatsInput <- SPayment.buildOfferStatsInput person
    paymentCharged <-
      SPayment.chargePaymentIntent
        booking.merchantId
        booking.merchantOperatingCityId
        booking.paymentMode
        DOrder.RideHailing
        paymentIntentId
        ride.id
        RidePaymentFinance.settledReasonRidePayment
        booking.riderId
        offerStatsInput
    if paymentCharged
      then do
        -- Settlement already done inside chargePaymentIntent
        QRide.markPaymentStatus Domain.Types.Ride.Completed ride.id
      else do
        QRide.markPaymentStatus Domain.Types.Ride.Failed ride.id
        throwError $ InvalidRequest "Payment capture failed. Please try again."
  pure Success

postPaymentVerifyVpa ::
  ( ( Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Prelude.Text ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postPaymentVerifyVpa (mbPersonId, _merchantId) vpa = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  -- let verifyVPAReq =
  --       VerifyVPAReq
  --         { orderId = Nothing,
  --           customerId = Nothing,
  --           vpa = vpa
  --         }
  --     verifyVpaCall = TPayment.verifyVpa merchantId person.merchantOperatingCityId Nothing TPayment.Normal (Just person.id.getId) person.clientSdkVersion
  -- resp <- withTryCatch "verifyVPAService:vpaVerificationForOffers" $ DPayment.verifyVPAService verifyVPAReq verifyVpaCall
  -- case resp of
  --   Left e -> throwError $ InvalidRequest $ "VPA Verification Failed: " <> show e
  --   Right response -> do
  --     if response.status == "VALID"
  --       then do
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  QPerson.updatePayoutVpa (Just vpa) personId
  when (isNothing person.payoutVpa) $ do
    triggerPendingCashRideCashbackPayoutJob person{Domain.Types.Person.payoutVpa = Just vpa}
  pure Success

-- else throwError $ InvalidRequest $ "VPA Verification Failed with status: " <> response.status

getPaymentVpaFromNumber ::
  ( ( Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Environment.Flow API.Types.UI.RidePayment.VpaFromNumberResp
  )
getPaymentVpaFromNumber (mbPersonId, merchantId) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mobileNumber <- person.mobileNumber & fromMaybeM (InvalidRequest "Mobile number not found")
  decryptedMobileNumber <- decrypt mobileNumber
  let vpaReqString = decryptedMobileNumber <> "@mapper.npci"
  let verifyVPAReq =
        VerifyVPAReq
          { orderId = Nothing,
            customerId = Nothing,
            vpa = vpaReqString
          }
      verifyVpaCall = TPayment.verifyVpa merchantId person.merchantOperatingCityId Nothing TPayment.Normal (Just person.id.getId) person.clientSdkVersion
  resp <- withTryCatch "verifyVPAService:vpaRetrievalForOffers" $ DPayment.verifyVPAService verifyVPAReq verifyVpaCall
  vpa <-
    case resp of
      Left e -> throwError $ InvalidRequest $ "VPA retrieval failed: " <> show e
      Right response -> do
        if response.status == "VALID"
          then do
            let updatedPerson = person{Domain.Types.Person.payoutVpa = Just response.vpa}
            QPerson.updateByPrimaryKey updatedPerson
            when (isNothing person.payoutVpa) $
              triggerPendingCashRideCashbackPayoutJob updatedPerson
            pure response.vpa
          else throwError $ InvalidRequest $ "VPA Verification Failed with status: " <> response.status
  pure $ API.Types.UI.RidePayment.VpaFromNumberResp {vpa = vpa}

triggerPendingCashRideCashbackPayoutJob ::
  Domain.Types.Person.Person ->
  Environment.Flow ()
triggerPendingCashRideCashbackPayoutJob person = do
  let lockKey = "CashRideCashbackPayout:CreateJob:" <> person.id.getId
  Redis.whenWithLockRedisAndReturnValue lockKey 120 schedulePayoutJob >>= \case
    Left _ ->
      logInfo $
        "Skipped cashback payout job trigger; lock already held for person: "
          <> person.id.getId
    Right _ -> pure ()
  where
    schedulePayoutJob = do
      mbPayoutConfig <- getOneConfig (PayoutConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId, vehicleCategory = Just DV.CAR, isPayoutEnabled = Nothing, payoutEntity = Nothing}) Nothing
      case mbPayoutConfig of
        Nothing ->
          logError $ "No payout config found for cashback payout trigger; person=" <> person.id.getId
        Just payoutConfig -> do
          let cashbackPayoutJobData = ExecuteCashRideCashbackPayoutJobData {personId = person.id}
              scheduleAfter = secondsToNominalDiffTime (fromIntegral payoutConfig.scheduleCashbackPayoutAfter)
          createJobIn @_ @'ExecuteCashRideCashbackPayout
            (Just person.merchantId)
            (Just person.merchantOperatingCityId)
            scheduleAfter
            cashbackPayoutJobData
          logInfo $ "Scheduled cashback payout catch-up job after VPA update for person: " <> person.id.getId

getPaymentStripePublishableKey ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Environment.Flow API.Types.UI.RidePayment.StripePublishableKeyResp
getPaymentStripePublishableKey (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  (publishableKey, publishableKeyVersion) <- TPayment.getStripePublishableKey person.merchantId person.merchantOperatingCityId person.paymentMode
  pure API.Types.UI.RidePayment.StripePublishableKeyResp {publishableKey, publishableKeyVersion}
