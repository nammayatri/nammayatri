{-
  SharedLogic.RiderPayment.Charge

  A Charge is anything the rider is collected for: the fare, the booking deposit, a cancellation
  fee, a tip. It is a finance-kernel Charge (Lib.Finance.Charge: an INTERNAL transfer row on the
  rider's wallet account that is held, then settled or released) with the rider app's purposes,
  policies and funding on top. There is no table of its own: the kernel transfer row is the
  process record, the ledger entries are the facts, and the payment orders the top-ups minted are
  found through their domain entity (the booking or the ride).

        plan ──► authorize ──► settle            (collect = authorize, then settle now or by the
                   │  (hold)      │               deadline job, as the policy says)
                   ├──► unwind    └──► (refund: the purpose's own flow)
                   └──► awaiting funds ──► top-up lands ──► authorize again

    authorize   the kernel holds the money (PENDING entries on the wallet; the balance does not move,
                what is spendable shrinks). A shortfall the policy funds on the saved card is
                authorized here too, from the purpose's 'FundingTerms'.
    settle      the holds settle; the money leaves the wallet. A wallet that cannot cover them goes
                negative: that negative balance is the rider's dues (SharedLogic.RiderPayment.Wallet).
    unwind      the booking will not collect: decided from the booking's and its rides' state. The
                in-flight top-up is cancelled, the holds are voided and, per policy, unspent top-ups
                go back to source as kernel OUTBOUND transfers on the refund rail.

  Funding is decided here and nowhere else. A hold the wallet cannot cover is a SHORTFALL, and the
  Charge's policy (SharedLogic.RiderPayment.Policy) says what happens:
    TopUpBeforeHold      no hold yet; the Charge waits for a pay-now top-up (deposits, booth prepay)
    TopUpAlongsideHold   hold now; the shortfall is authorized on the saved card (CardIntent), and
                         captured at once when the purpose collects on the event
    AllowNegative        hold now; the shortfall becomes dues when the hold settles

  Where a Charge is anchored (the kernel row's reference):
    BookingDeposit                 the booking          hold  OwnerLiability -> SellerRevenue (BOOKING_DEPOSIT_HOLD)
    RideFare, BeforeConfirm        the booking          hold  OwnerLiability -> SellerRevenue (RIDE_FARE_PREPAID_HOLD),
                                                        the booth rider's prepaid slice; adopted by the ride at assign
    RideFare                       the ride             the fare lines (SharedLogic.Finance.RidePayment)
    CancellationFee, Tip           the ride             the fee lines, the tip line
  A booking-owned Charge is funded before confirm (SharedLogic.RiderPayment.BeforeConfirm) and follows
  the booking to its next ride or its replacement; a ride-owned Charge ends with its ride.

  Cash fares are not Charges: nothing is owed to the wallet. SharedLogic.RiderPayment.Purpose.RideFare
  writes their memo lines directly.
-}
module SharedLogic.RiderPayment.Charge
  ( Charge (..),
    ChargeFlow,
    FundFlow,
    ScheduleFlow,
    RefundFlow,

    -- * Finding a Charge
    chargesOf,
    findForBooking,
    findForRide,
    fromRow,
    ordersOf,

    -- * Planning
    PlanInput (..),
    plan,
    setAmount,

    -- * The holds behind a Charge
    HoldSpec (..),
    depositHoldRefType,
    prepaidFareHoldRefType,
    HoldState (..),
    holdStateOf,
    everHeld,
    State (..),
    currentStatus,
    shortfallFor,

    -- * Lifecycle verbs
    FundingTerms (..),
    AuthorizeInput (..),
    AuthorizeOutcome (..),
    TopUpStarted (..),
    AuthorizeResult (..),
    authorize,
    SettleWhen (..),
    settleSchedule,
    collect,
    settle,
    scheduleDeadline,
    rekey,

    -- * Money landing
    onTopUpCharged,

    -- * The booking will not collect
    isUnpaidAbandon,
    unwind,

    -- * Giving money back
    refundSettled,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as Aeson
import Data.List (nub)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RefundRequest as DRefundRequest
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Types.Version (Version)
import Kernel.Utils.Common
import qualified Lib.Finance.Balance as FinanceBalance
import qualified Lib.Finance.Charge as Kernel
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Domain.Types.Account (Account)
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Domain.Types.Transfer as DT hiding (CoveredRef (..))
import Lib.Finance.Error.Types (FinanceError)
import Lib.Finance.FinanceM (AccountRole (..), FinanceCtx (..), runFinance)
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.Transfer as QT
import qualified Lib.Finance.Storage.Queries.TransferExtra as QTE
import Lib.Finance.Transfer.Outbound (OutboundAccrual (..), OutboundSpec (..), initiateTransferOutWithAccrual)
import Lib.Finance.Transfer.Rail
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.PaymentTransaction as Fields
import qualified Lib.Payment.Domain.Types.Refunds as Fields
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as QPaymentTransaction
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.Finance.Rails as FinanceRails
import qualified SharedLogic.Finance.RidePayment as RidePayment
import SharedLogic.JobScheduler
import qualified SharedLogic.Payment as SPayment
import SharedLogic.RiderPayment.Policy (ChargePolicy (..))
import qualified SharedLogic.RiderPayment.Policy as Policy
import qualified SharedLogic.RiderPayment.Refund as Refund
import qualified SharedLogic.RiderPayment.TopUp as TopUp
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RefundRequest as QRefundRequest
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Notifications as Notify

type ChargeFlow m r = (CacheFlow m r, EsqDBFlow m r, Finance.HasActorInfo m r, MonadMask m)

-- | 'authorize' may start a card top-up for the shortfall.
type FundFlow m r c = (ChargeFlow m r, TopUp.CardIntentConstraints m r c)

-- | 'collect' and 'settleSchedule' may schedule the deadline job.
type ScheduleFlow m r c = (FundFlow m r c, SchedulerFlow r, HasField "blackListedJobs" r [Text])

-- | 'unwind' may send unspent top-ups back to source.
type RefundFlow m r c =
  ( ChargeFlow m r,
    Refund.FullFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r
  )

-- | A rider Charge: the kernel row read through the rider's vocabulary.
data Charge = Charge
  { id :: Id DT.Transfer,
    row :: DT.Transfer,
    purpose :: RC.ChargePurpose,
    bookingId :: Id DRB.Booking,
    -- | the ride the Charge is keyed on, or the ride that adopted a booking-owned Charge
    rideId :: Maybe (Id DRide.Ride),
    amount :: HighPrecMoney,
    currency :: Currency,
    -- | anchored on the booking: funded before confirm, follows the booking to its next ride
    bookingOwned :: Bool
  }

-- | The same Charge on another row, amount or ride. Field by field, because a Charge shares its
--   field names with 'PlanInput' and 'FundingTerms' and a record update cannot tell them apart.
rebuild :: Charge -> DT.Transfer -> HighPrecMoney -> Id DRB.Booking -> Maybe (Id DRide.Ride) -> Charge
rebuild charge row amount bookingId rideId =
  Charge
    { id = row.id,
      row,
      purpose = charge.purpose,
      bookingId,
      rideId,
      amount,
      currency = charge.currency,
      bookingOwned = charge.bookingOwned
    }

-- ---------------------------------------------------------------------------
-- Reference vocabulary
-- ---------------------------------------------------------------------------

purposeRef :: RC.ChargePurpose -> Text
purposeRef = \case
  RC.RideFare -> "RIDE_FARE"
  RC.BookingDeposit -> "BOOKING_DEPOSIT"
  RC.CancellationFee -> "CANCELLATION_FEE"
  RC.Tip -> "TIP"

purposeOfRef :: Text -> Maybe RC.ChargePurpose
purposeOfRef = \case
  "RIDE_FARE" -> Just RC.RideFare
  "BOOKING_DEPOSIT" -> Just RC.BookingDeposit
  "CANCELLATION_FEE" -> Just RC.CancellationFee
  "TIP" -> Just RC.Tip
  _ -> Nothing

depositHoldRefType :: Text
depositHoldRefType = "BOOKING_DEPOSIT_HOLD"

prepaidFareHoldRefType :: Text
prepaidFareHoldRefType = "RIDE_FARE_PREPAID_HOLD"

-- ---------------------------------------------------------------------------
-- Finding a Charge
-- ---------------------------------------------------------------------------

-- | 'toCharge' knowing only the ride ids: a booking-owned Charge is not attributed to a live ride.
toChargeIds :: DRB.Booking -> [Id DRide.Ride] -> DT.Transfer -> Maybe Charge
toChargeIds booking rideIds row = do
  purpose <- purposeOfRef row.referenceType
  let onRide = find ((== row.referenceId) . (.getId)) rideIds
      ownedByBooking = row.referenceId == booking.id.getId
  guard (ownedByBooking || isJust onRide)
  pure
    Charge
      { id = row.id,
        row,
        purpose,
        bookingId = booking.id,
        rideId = onRide,
        amount = row.amount,
        currency = row.currency,
        bookingOwned = ownedByBooking
      }

-- | A kernel row as a rider Charge, given the booking and its rides.
toCharge :: DRB.Booking -> [DRide.Ride] -> DT.Transfer -> Maybe Charge
toCharge booking rides row = do
  purpose <- purposeOfRef row.referenceType
  let onRide = find ((== row.referenceId) . (.id.getId)) rides
      ownedByBooking = row.referenceId == booking.id.getId
      -- a booking-owned Charge is the live ride's once one exists
      adoptedBy = find ((/= DRide.CANCELLED) . (.status)) rides
  guard (ownedByBooking || isJust onRide)
  pure
    Charge
      { id = row.id,
        row,
        purpose,
        bookingId = booking.id,
        rideId = ((.id) <$> onRide) <|> (if ownedByBooking then (.id) <$> adoptedBy else Nothing),
        amount = row.amount,
        currency = row.currency,
        bookingOwned = ownedByBooking
      }

-- | Every Charge of a booking: the booking's own and its rides'.
chargesOf :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m [Charge]
chargesOf booking = chargesWith booking []

-- | 'chargesOf', also knowing these rides of the booking: the ride a handler is in the middle of
--   creating is not yet in the booking's ride list, but its Charge is still the booking's.
chargesWith :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> [DRide.Ride] -> m [Charge]
chargesWith booking known = do
  stored <- QRide.findAllByRBId booking.id
  let rides = known <> filter (\r -> r.id `notElem` map (.id) known) stored
  rows <- Kernel.findByReferenceIds (booking.id.getId : map (.id.getId) rides)
  pure (mapMaybe (toCharge booking rides) rows)

-- | The booking's Charge for a purpose: its own first, else the one of its live ride.
findForBooking :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> RC.ChargePurpose -> m (Maybe Charge)
findForBooking booking purpose = do
  cs <- filter ((== purpose) . (.purpose)) <$> chargesOf booking
  pure $ find (.bookingOwned) cs <|> listToMaybe cs

-- | The ride's Charge for a purpose, or the booking-owned one the ride adopted.
findForRide :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> DRide.Ride -> RC.ChargePurpose -> m (Maybe Charge)
findForRide booking ride purpose = do
  cs <- filter ((== purpose) . (.purpose)) <$> chargesWith booking [ride]
  pure $ find (\c -> c.rideId == Just ride.id && not c.bookingOwned) cs <|> find (.bookingOwned) cs

-- | A kernel row (the deadline job's input) resolved to its Charge and booking.
fromRow :: (CacheFlow m r, EsqDBFlow m r) => DT.Transfer -> m (Maybe (Charge, DRB.Booking))
fromRow row = do
  mbBooking <-
    QRB.findById (Id row.referenceId) >>= \case
      Just b -> pure (Just b)
      Nothing -> QRide.findById (Id row.referenceId) >>= maybe (pure Nothing) (QRB.findById . (.bookingId))
  case mbBooking of
    Nothing -> pure Nothing
    Just booking -> do
      rides <- QRide.findAllByRBId booking.id
      pure $ (,booking) <$> toCharge booking rides row

-- | Every top-up order ever minted for the Charge, newest first: under the booking (a Charge planned
--   before its ride existed) and under the ride, on the gateway configuration its purpose and the
--   rider's instrument select.
ordersOf :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> Charge -> m [DOrder.PaymentOrder]
ordersOf booking charge = do
  byBooking <- QOrder.findAllByDomainEntityId booking.id.getId
  byRide <- maybe (pure []) (QOrder.findAllByDomainEntityId . (.getId)) charge.rideId
  let serviceType = TopUp.serviceTypeFor charge.purpose booking.paymentInstrument
  pure $ filter (\o -> o.paymentServiceType == Just serviceType) (byBooking <> byRide)

-- ---------------------------------------------------------------------------
-- The wallet account and its context
-- ---------------------------------------------------------------------------

walletCtx :: DRB.Booking -> Currency -> Text -> FinanceCtx
walletCtx booking = Wallet.mkWalletCtx booking.riderId booking.merchantId booking.merchantOperatingCityId

-- | The rider's wallet account, created on first use.
walletAccount :: (ChargeFlow m r) => DRB.Booking -> Currency -> m Account
walletAccount booking currency =
  Wallet.ensureWalletAccount (walletCtx booking currency "") >>= fromMaybeM (InternalError $ "rider wallet account unavailable for " <> booking.riderId.getId)

-- ---------------------------------------------------------------------------
-- Planning
-- ---------------------------------------------------------------------------

data PlanInput = PlanInput
  { booking :: DRB.Booking,
    rideId :: Maybe (Id DRide.Ride),
    purpose :: RC.ChargePurpose,
    amount :: HighPrecMoney,
    currency :: Currency,
    policy :: ChargePolicy,
    -- | BeforeConfirm: the booking ends if the Charge is still unfunded by then
    expiresAt :: Maybe UTCTime
  }

-- | The Charge for a booking and purpose: created once, found afterwards. A Charge the booking owns
--   (a deposit; a fare collected before confirm) is anchored on the booking and is the ride's Charge
--   once the ride is known; every other purpose is anchored on its ride. A Charge an earlier ride
--   owned is never reused: the new ride gets its own. Nothing is posted here.
plan :: (ChargeFlow m r) => PlanInput -> m Charge
plan input = do
  let booking = input.booking
  stored <- QRide.findAllByRBId booking.id
  -- the ride being planned for may not be readable yet (it is created in the same handler)
  let rideIds = nub (maybeToList input.rideId <> map (.id) stored)
  existing <- filter ((== input.purpose) . (.purpose)) . mapMaybe (toChargeIds booking rideIds) <$> Kernel.findByReferenceIds (booking.id.getId : map (.getId) rideIds)
  let ownedByBooking = input.purpose == RC.BookingDeposit || (input.purpose == RC.RideFare && input.policy.timing == RC.BeforeConfirm)
      adoptable = find (.bookingOwned) existing
      onRide = input.rideId >>= \rid -> find (\c -> c.rideId == Just rid && not c.bookingOwned) existing
  case onRide <|> (if ownedByBooking || isJust adoptable then adoptable else Nothing) of
    Just charge -> pure (rebuild charge charge.row charge.amount charge.bookingId (input.rideId <|> charge.rideId))
    Nothing -> do
      referenceId <-
        if ownedByBooking
          then pure booking.id.getId
          else maybe (throwError (InternalError $ "a " <> show input.purpose <> " charge needs a ride")) (pure . (.getId)) input.rideId
      account <- walletAccount booking input.currency
      row <-
        Kernel.plan
          Kernel.ChargeSpec
            { account,
              referenceType = purposeRef input.purpose,
              referenceId,
              amount = input.amount,
              scheduledFor = input.expiresAt,
              merchantOperatingCityId = booking.merchantOperatingCityId.getId
            }
      pure
        Charge
          { id = row.id,
            row,
            purpose = input.purpose,
            bookingId = booking.id,
            rideId = input.rideId,
            amount = row.amount,
            currency = row.currency,
            bookingOwned = ownedByBooking
          }

-- | The Charge re-planned at a new figure (an estimate becoming a final fare). Returns it updated.
setAmount :: (ChargeFlow m r) => Charge -> HighPrecMoney -> m Charge
setAmount charge amount = do
  Kernel.setAmount charge.row amount
  pure (rebuild charge (charge.row {DT.amount = amount}) amount charge.bookingId charge.rideId)

-- ---------------------------------------------------------------------------
-- The holds behind a Charge
-- ---------------------------------------------------------------------------

-- | How a Charge reserves its money. The purpose builds the spec; this module turns it into the
--   kernel's hold recipe.
data HoldSpec
  = -- | the deposit: one hold that settles into platform revenue when forfeited
    DepositHold HighPrecMoney
  | -- | the platform's slice of a fare prepaid before confirm: one hold that settles into platform
    --   revenue when the ride does
    PrepaidFareHold HighPrecMoney
  | -- | the fare lines (toll, parking, taxes, platform fee, offer and cashback legs), re-posted at
    --   the new amounts when they change; every unsettled line of the ride is the Charge's
    FareLines SPayment.RidePaymentLedgerInfo
  | -- | the cancellation fee: base, tax, the payment charge and its tax, with its invoice
    CancellationLines SPayment.RidePaymentLedgerInfo
  | -- | a tip collected on its own after the fare settled
    TipLine FinanceCtx HighPrecMoney

recipeOf :: (ChargeFlow m r) => DRB.Booking -> Charge -> HoldSpec -> Kernel.HoldRecipe m
recipeOf booking charge = \case
  DepositHold amt -> simple depositHoldRefType amt
  PrepaidFareHold amt -> simple prepaidFareHoldRefType amt
  FareLines info ->
    Kernel.HoldRecipe
      { required = SPayment.ledgerInfoRiderTotal info,
        post = do
          res <- RidePayment.upsertCoreRidePaymentLedger info.financeCtx info.taxRegime info.gstRates info.rideFare info.gstAmount info.tollFare info.tollVatAmount info.parkingCharge info.parkingChargeVat (info.airportEntryFee, info.airportEntryFeeTax) info.platformFee info.offerDiscountAmount info.offerChargesDiscount info.fixedPriceIncludedCharges info.cashbackPayoutAmount info.cancellationCharge info.cancellationTax (info.paymentCharge, info.paymentChargeVat)
          -- the ride's every unsettled line is the fare's: a due carried into it, a tip added before capture
          pending <- RidePayment.findPendingRidePaymentEntries info.financeCtx.referenceId
          pure $ Right $ nub (res.coreEntryIds <> res.cancellationEntryIds <> map (.id) pending)
      }
  CancellationLines info ->
    Kernel.HoldRecipe
      { required = SPayment.ledgerInfoRiderTotal info,
        post = fmap snd <$> RidePayment.createPendingCancellationFeeLedger info.financeCtx info.taxRegime info.gstRates info.cancellationCharge info.cancellationTax (info.paymentCharge, info.paymentChargeVat)
      }
  TipLine ctx amt -> Kernel.HoldRecipe {required = amt, post = RidePayment.createTipLedger ctx amt}
  where
    -- one booking-keyed hold into platform revenue, written once per booking
    simple refType amt =
      Kernel.HoldRecipe
        { required = amt,
          post = do
            existing <- Wallet.findHolds refType charge.bookingId.getId
            if not (null existing)
              then pure (Right (map (.id) existing))
              else do
                when (booking.status `elem` DRB.terminalBookingStatus) $
                  throwError $ InvalidRequest $ "Booking " <> booking.id.getId <> " is terminal; refusing to place a " <> refType <> " hold"
                (Kernel.simpleHoldRecipe runFinance (walletCtx booking charge.currency charge.bookingId.getId) SellerRevenue refType amt).post
        }

data HoldState = HoldState
  { -- | a hold of this Charge settled: the money left the wallet
    settled :: Bool,
    -- | the live holds
    pending :: [LE.LedgerEntry]
  }

holdStateOf :: (FinanceBeamFlow.BeamFlow m r) => Charge -> m HoldState
holdStateOf charge = do
  entries <- Kernel.holdsOf charge.row
  pure
    HoldState
      { settled = any (\e -> e.status == LE.SETTLED && e.fromAccountId == charge.row.accountId) entries,
        pending = filter ((== LE.PENDING) . (.status)) entries
      }

-- | A hold of this Charge was ever placed.
everHeld :: Charge -> Bool
everHeld charge = not (null (fromMaybe [] charge.row.entryIds))

-- | The Charge's state as the rider app reads it.
data State = Planned | AwaitingFunds HighPrecMoney | HeldNow | Settled | Released | Refunded | Moved
  deriving (Eq, Show)

-- | The ledger first, the row second.
currentStatus :: (ChargeFlow m r) => DRB.Booking -> Charge -> m State
currentStatus booking charge = do
  account <- walletAccount booking charge.currency
  entries <- Kernel.holdsOf charge.row
  pure $ case Kernel.effectiveState account charge.row entries of
    Kernel.Planned -> Planned
    Kernel.AwaitingFundsFor s -> AwaitingFunds s
    Kernel.HeldState -> HeldNow
    Kernel.Settled -> Settled
    Kernel.Released -> Released
    Kernel.Refunded -> Refunded
    Kernel.Moved -> Moved

-- | How much of the Charge's live holds the wallet does not cover.
shortfallFor :: (ChargeFlow m r) => DRB.Booking -> Charge -> m HighPrecMoney
shortfallFor booking charge = do
  account <- walletAccount booking charge.currency
  Kernel.shortfallOf account charge.row

-- ---------------------------------------------------------------------------
-- authorize
-- ---------------------------------------------------------------------------

-- | What a purpose's card top-up carries beyond the shortfall itself. Only a policy with
--   TopUpAlongsideHold and a CardIntent shape reads it.
data FundingTerms = FundingTerms
  { rider :: DP.Person,
    driverAccountId :: Payment.AccountId,
    applicationFeeAmount :: HighPrecMoney,
    -- | what the offer takes off at the gateway: the intent is authorized for shortfall plus this
    --   and discounted back
    captureDiscount :: HighPrecMoney,
    offerId :: Maybe Text,
    -- | a payment charge the rider bears on top of the shortfall (a tip's)
    riderGrossUp :: HighPrecMoney,
    -- | collect to the platform account rather than the ride's connected account (a fee, dues)
    platformOnly :: Bool,
    rideId :: Id DRide.Ride,
    -- | the intent order's domain entity: the ride, or a reference of the purpose's own ("tip:<ride>")
    orderRef :: Id DRide.Ride,
    -- | re-size the intent already under 'orderRef' instead of minting a second
    reuseOrder :: Bool,
    -- | capture right after authorizing (a fee or a tip, collected on the event)
    captureNow :: Bool
  }

data AuthorizeInput = AuthorizeInput
  { charge :: Charge,
    policy :: ChargePolicy,
    booking :: DRB.Booking,
    holdSpec :: HoldSpec,
    -- | how a shortfall is funded on the saved card. Nothing: no card to charge (a pay-now rail the
    --   rider asks for, no connected account), so a shortfall is left as AwaitingFunds or dues
    funding :: Maybe FundingTerms
  }

data AuthorizeOutcome
  = -- | the wallet covers the Charge; the holds are placed
    Held
  | -- | the holds are placed but the wallet is short by this much
    HeldShortBy HighPrecMoney
  | -- | TopUpBeforeHold and the wallet is short: nothing is held until the top-up lands
    AwaitingFundsOf HighPrecMoney
  deriving (Eq, Show)

-- | What became of the card top-up 'authorize' started for a shortfall.
data TopUpStarted
  = TopUpNotNeeded
  | TopUpAuthorized DPayment.CreatePaymentIntentServiceResp
  | TopUpCaptured
  | TopUpDeclined
  | TopUpFailed SomeException

data AuthorizeResult = AuthorizeResult
  { outcome :: AuthorizeOutcome,
    -- | Just when a shortfall was funded on the card
    topUp :: Maybe TopUpStarted
  }

-- | Reserve the Charge's money per its policy, funding a shortfall on the card when the policy says
--   so. The kernel serialises it on the wallet account.
authorize :: (FundFlow m r c) => AuthorizeInput -> m AuthorizeResult
authorize input = do
  let charge = input.charge
      booking = input.booking
      mode = if input.policy.shortfall == RC.TopUpBeforeHold then Kernel.WaitForFunds else Kernel.HoldAnyway
  account <- walletAccount booking charge.currency
  held <- Kernel.hold account charge.row mode (recipeOf booking charge input.holdSpec)
  case held of
    Left err -> throwError $ InternalError $ "charge " <> charge.id.getId <> " (" <> show charge.purpose <> ") could not be held: " <> show err
    Right Kernel.Held -> pure AuthorizeResult {outcome = Held, topUp = Nothing}
    Right (Kernel.AwaitingFunds s) -> pure AuthorizeResult {outcome = AwaitingFundsOf s, topUp = Nothing}
    Right (Kernel.HeldShortBy s) -> do
      topUp <-
        if input.policy.shortfall == RC.TopUpAlongsideHold && input.policy.topUpShape == RC.CardIntent
          then fundShortfall input s
          else pure Nothing
      pure AuthorizeResult {outcome = HeldShortBy s, topUp}

-- | Authorize the shortfall on the saved card from the purpose's terms, and capture it at once when
--   the purpose collects on the event. The gateway's failure is recorded, never thrown.
fundShortfall :: (FundFlow m r c) => AuthorizeInput -> HighPrecMoney -> m (Maybe TopUpStarted)
fundShortfall input shortfall = forM input.funding $ \terms -> do
  let req =
        TopUp.CardIntentReq
          { amount = shortfall + terms.captureDiscount + terms.riderGrossUp,
            discountAmount = terms.captureDiscount,
            offerId = terms.offerId,
            applicationFeeAmount = terms.applicationFeeAmount,
            currency = input.charge.currency,
            driverAccountId = terms.driverAccountId,
            rideRef = terms.orderRef,
            existingOrderId = Nothing,
            platformOnly = terms.platformOnly
          }
  started <- withTryCatch "charge:fundShortfall" $ TopUp.startCardTopUp input.booking terms.rider terms.reuseOrder req
  case started of
    Left err -> TopUpFailed err <$ logError ("charge " <> input.charge.id.getId <> " (" <> show input.charge.purpose <> "): card authorization failed: " <> show err)
    Right Nothing -> pure TopUpNotNeeded
    Right (Just resp)
      | terms.captureNow -> do
        captured <- withTryCatch "charge:captureNow" $ TopUp.captureIntoWallet (Wallet.withRiderWalletLock input.booking.riderId) input.booking terms.rider resp terms.rideId
        pure $ case captured of
          Right True -> TopUpCaptured
          Right False -> TopUpDeclined
          Left err -> TopUpFailed err
      | otherwise -> pure (TopUpAuthorized resp)

-- ---------------------------------------------------------------------------
-- collect: settle now or by the deadline job
-- ---------------------------------------------------------------------------

data SettleWhen
  = SettleNow
  | SettleLater UTCTime
  deriving (Eq, Show)

-- | When the Charge settles, by its policy, with the deadline job scheduled for a later settlement.
settleSchedule :: (ScheduleFlow m r c) => Charge -> DRB.Booking -> ChargePolicy -> m SettleWhen
settleSchedule charge booking policy
  | policy.settleDelay <= 0 = pure SettleNow
  | otherwise = do
    now <- getCurrentTime
    let settleAt = addUTCTime policy.settleDelay now
    scheduleDeadline charge booking ChargeSettlement policy.settleDelay
    pure (SettleLater settleAt)

-- | Authorize, then settle now or by the deadline job as the policy says.
collect :: (ScheduleFlow m r c) => AuthorizeInput -> Text -> m (AuthorizeResult, SettleWhen)
collect input reason = do
  res <- authorize input
  when' <- settleSchedule input.charge input.booking input.policy
  when (when' == SettleNow) $ void $ settle input.charge input.booking reason
  pure (res, when')

-- | The Charge's deadline job, after this long: its expiry or its settlement. The instant is the
--   kernel row's 'scheduledFor'.
scheduleDeadline :: (ScheduleFlow m r c) => Charge -> DRB.Booking -> ChargeDeadline -> NominalDiffTime -> m ()
scheduleDeadline charge booking deadline fireIn = do
  now <- getCurrentTime
  Kernel.reschedule charge.row (Just (addUTCTime fireIn now))
  createJobIn @_ @'RiderChargeDeadline (Just booking.merchantId) (Just booking.merchantOperatingCityId) fireIn $
    RiderChargeDeadlineJobData {chargeId = charge.id, deadline}

-- ---------------------------------------------------------------------------
-- settle / release / rekey
-- ---------------------------------------------------------------------------

-- | The money leaves the wallet. Returns what the wallet was debited for, now and before. A ride-keyed
--   Charge also settles the ride's lines posted outside it (a tip added while the ride ran, lines a
--   ride carried from before its Charge existed): the ride is paid as one.
settle :: (ChargeFlow m r) => Charge -> DRB.Booking -> Text -> m HighPrecMoney
settle charge booking reason = do
  account <- walletAccount booking charge.currency
  settled <- Kernel.settle account charge.row
  stray <- settleStrayRideLines charge booking reason
  logInfo $ "settled charge " <> charge.id.getId <> " (" <> show charge.purpose <> "): " <> show settled <> " (+" <> show stray <> " outside the charge), reason " <> reason
  pure (settled + stray)

settleStrayRideLines :: (ChargeFlow m r) => Charge -> DRB.Booking -> Text -> m HighPrecMoney
settleStrayRideLines charge booking reason
  | charge.purpose == RC.BookingDeposit = pure 0
  | otherwise = case charge.rideId of
    Nothing -> pure 0
    Just rideId -> do
      pending <- filter (\e -> e.fromAccountId == charge.row.accountId) <$> RidePayment.findPendingRidePaymentEntries rideId.getId
      if null pending
        then pure 0
        else
          RidePayment.settleRidePaymentLedger (walletCtx booking charge.currency rideId.getId) (map (.id) pending) reason >>= \case
            Right () -> pure (sum (map (.amount) pending))
            Left err -> 0 <$ logError ("charge " <> charge.id.getId <> ": lines of ride " <> rideId.getId <> " outside the charge did not settle: " <> show err)

-- | The money is spendable again. Ride-keyed purposes also cancel the ride invoice.
release :: (ChargeFlow m r) => Charge -> DRB.Booking -> Text -> m ()
release charge booking reason = do
  account <- walletAccount booking charge.currency
  Kernel.release account charge.row reason
  voidRideLines charge
  logInfo $ "released charge " <> charge.id.getId <> " (" <> show charge.purpose <> "): " <> reason

-- | The ride-keyed lines of a Charge are voided and the ride invoice cancelled.
voidRideLines :: (ChargeFlow m r) => Charge -> m ()
voidRideLines charge =
  unless (charge.purpose == RC.BookingDeposit) $
    whenJust charge.rideId $ \rideId -> RidePayment.voidRidePaymentEntriesAndInvoice rideId.getId

-- | A booking-owned Charge follows its booking to the booking that replaced it (reschedule,
--   reallocation): the kernel moves the hold under the new booking and closes the old row; every
--   top-up order is re-pointed so a late payment lands on the new booking. Move, not copy.
rekey :: (ChargeFlow m r) => Charge -> DRB.Booking -> DRB.Booking -> m Charge
rekey charge oldBooking newBooking = do
  account <- walletAccount oldBooking charge.currency
  let refType = if charge.purpose == RC.BookingDeposit then depositHoldRefType else prepaidFareHoldRefType
      recipe = Kernel.simpleHoldRecipe runFinance (walletCtx newBooking charge.currency newBooking.id.getId) SellerRevenue refType charge.amount
  st <- holdStateOf charge
  moved <-
    if null st.pending
      then do
        logError $ "charge rekey: " <> charge.id.getId <> " holds nothing on " <> oldBooking.id.getId <> "; moving the row alone to " <> newBooking.id.getId
        Kernel.moveTo account charge.row newBooking.id.getId newBooking.merchantOperatingCityId.getId (Kernel.HoldRecipe {required = 0, post = pure (Right [])})
      else Kernel.moveTo account charge.row newBooking.id.getId newBooking.merchantOperatingCityId.getId recipe
  newRow <- either (\err -> throwError . InternalError $ "charge rekey of " <> charge.id.getId <> " failed: " <> show err) pure moved
  orders <- ordersOf oldBooking charge
  forM_ orders $ \order -> QOrder.updateDomainEntityId order.id newBooking.id.getId
  pure (rebuild charge newRow charge.amount newBooking.id Nothing)

-- ---------------------------------------------------------------------------
-- Money landing
-- ---------------------------------------------------------------------------

-- | A top-up order is CHARGED: credit the wallet once and re-run the hold of the Charge it was
--   minted for. Left: the booking had already ended, the credit stays in the wallet for the unwind
--   to refund. Right: how the Charge stands now (a before-confirm Charge sends its withheld confirm
--   on 'Held').
onTopUpCharged ::
  (FundFlow m r c) =>
  Charge ->
  DRB.Booking ->
  ChargePolicy ->
  HoldSpec ->
  DOrder.PaymentOrder ->
  m (Either DRB.Booking AuthorizeOutcome)
onTopUpCharged charge booking policy holdSpec order = do
  Wallet.withRiderWalletLock booking.riderId $
    TopUp.creditCharged booking.riderId booking.merchantId booking.merchantOperatingCityId order
  if booking.status `elem` DRB.terminalBookingStatus
    then pure (Left booking)
    else Right . (.outcome) <$> authorize AuthorizeInput {charge, policy, booking, holdSpec, funding = Nothing}

-- ---------------------------------------------------------------------------
-- Money going back: refunds as kernel OUTBOUND transfers (SharedLogic.RiderPayment.Refund)
-- ---------------------------------------------------------------------------

-- | How a refund reaches the gateway.
data RefundRoute
  = -- | the configuration the order was minted under (a deposit or booth pay-now order)
    ByServiceType DOrder.PaymentServiceType (Maybe Version)
  | -- | the rider's payment mode, through the driver's connected account (a card charge)
    ByMode (Maybe DMPM.PaymentMode) (Maybe Payment.AccountId)

-- | One refund attempt: a kernel OUTBOUND transfer on the refund rail, keyed on the request attempt.
--   The kernel holds the wallet (after posting the accrual, when the money has to be credited
--   first), the rail asks the gateway, and an answer the gateway gives at once is landed here; a
--   pending one lands through the webhook or the status poll job scheduled here. Returns the
--   transfer as it stands after that.
sendRefund ::
  (RefundFlow m r c) =>
  Account ->
  DRB.Booking ->
  DRefundRequest.RefundRequest ->
  DOrder.PaymentOrder ->
  RefundRoute ->
  -- | retry a failed gateway attempt of this request
  Bool ->
  -- | the transfer's reference type: the refund's kind
  Text ->
  Maybe (OutboundAccrual m) ->
  -- | the per-component split, kept on the transfer for the landing (a charge refund)
  Maybe Aeson.Value ->
  m (Either FinanceError DT.Transfer)
sendRefund account booking req order route retry refType mbAccrual mbSplits = do
  let amount = fromMaybe order.amount req.refundsAmount
      referenceId = Refund.attemptReference req
      ctx = walletCtx booking req.currency referenceId
  res <-
    initiateTransferOutWithAccrual
      runFinance
      (refundRail booking req order route retry amount)
      mbAccrual
      OutboundSpec
        { ctx,
          account,
          amount = FinanceBalance.Exact amount,
          referenceType = refType,
          referenceId,
          ledgerRefs = Refund.refundLedgerRefs,
          instant = False,
          legacyOfferHoldKeys = [],
          alwaysRedeemableRefs = [],
          -- the kernel covers the accrual it posts; loaded money going back covers nothing earned
          coveredEntryIds = if isJust mbAccrual then Nothing else Just [],
          holdLedgerMetadata = Nothing,
          metadata = DT.emptyTransferMetadata {DT.reason = Just ("refund of order " <> order.id.getId <> " for request " <> req.id.getId), DT.railExtra = mbSplits}
        }
  case res of
    Left err -> do
      logError $ "refund " <> referenceId <> " of order " <> order.id.getId <> " not started: " <> show err <> "; ops retry it from the refund queue"
      pure (Left err)
    Right t -> do
      logInfo $ "refund " <> referenceId <> " of order " <> order.id.getId <> ": transfer " <> t.id.getId <> " " <> show t.status
      case t.railOrderId of
        Just refundId -> do
          -- the gateway may have answered already (a card refund often does): land that answer now
          HQRefunds.findById (Id refundId) >>= \case
            Just attempt -> Refund.landAttempt Refund.fullAfterEffects attempt.id attempt.status (Refund.unknownRefundOutcome attempt)
            Nothing -> logError $ "refund " <> referenceId <> ": gateway attempt " <> refundId <> " has no Refunds row"
          now <- fromMaybe t <$> QT.findById t.id
          unless (now.status `elem` [DT.SUCCEEDED, DT.FAILED, DT.REVERSED]) $ do
            (pollAfter, _) <- FinanceRails.refundPollPacing booking.merchantId.getId booking.merchantOperatingCityId.getId
            createJobIn @_ @'CheckRefundStatus (Just booking.merchantId) (Just booking.merchantOperatingCityId) pollAfter $
              CheckRefundStatusJobData {refundId = refundId, numberOfRetries = 0}
          pure (Right now)
        Nothing -> do
          -- nothing reached the gateway: the request learns the row's fate (rejected, or parked for ops)
          when (t.status `elem` [DT.FAILED, DT.NEEDS_REVIEW]) $ Refund.reflect Refund.fullAfterEffects t
          pure (Right t)

-- | Send every top-up the Charge did not consume back to source: the live holds are released, then
--   one transfer per credited order. Each refund is also an auto-approved refund request, so ops
--   see and retry it. An order whose credit was re-spent on a live booking is left for ops (the
--   kernel refuses: insufficient balance). Idempotent: run again after a late top-up, it refunds
--   that order and leaves the others alone.
refundToSource :: (RefundFlow m r c) => Charge -> DRB.Booking -> m ()
refundToSource charge booking = do
  account <- walletAccount booking charge.currency
  st <- holdStateOf charge
  if st.settled
    then logError $ "charge " <> charge.id.getId <> " already settled; refusing to refund to source"
    else do
      Kernel.release account charge.row "booking ended; top-up returned to source"
      voidRideLines charge
      orders <- ordersOf booking charge
      rider <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
      let serviceType = TopUp.serviceTypeFor charge.purpose booking.paymentInstrument
      forM_ orders $ \order -> do
        credited <- or <$> mapM (`Wallet.hasCreditFor` order.id.getId) TopUp.topUpLedgerRefTypes
        if not credited
          then logDebug $ "order " <> order.id.getId <> " was never credited; nothing to refund from the wallet"
          else do
            mbReq <- findOrCreateRequest order
            forM_ mbReq $ \req -> do
              res <- sendRefund account booking req order (ByServiceType serviceType rider.clientSdkVersion) False Refund.topUpRefundRefType Nothing Nothing
              case res of
                Left _ -> pure ()
                Right t ->
                  unless (t.status `elem` [DT.SUCCEEDED, DT.FAILED, DT.REVERSED]) $
                    fork "riderWallet:refundInitiatedPN" $
                      Notify.notifyPaymentFulfillment Notification.REFUND_PENDING order.id booking.riderId serviceType
  where
    -- one auto-approved refund request per order; a live row is reused, a closed one is not re-filed
    requestPurpose = case charge.purpose of
      RC.BookingDeposit -> DRefundRequest.BOOKING_DEPOSIT
      RC.CancellationFee -> DRefundRequest.CANCELLATION_FEE
      _ -> DRefundRequest.RIDE_FARE
    findOrCreateRequest order = do
      existing <- filter (\r -> r.refundPurpose == requestPurpose) <$> QRefundRequest.findAllByOrderId (Just order.id)
      case find (\r -> r.status `elem` [DRefundRequest.OPEN, DRefundRequest.APPROVED]) existing of
        Just live -> pure (Just live)
        Nothing
          | not (null existing) -> Nothing <$ logInfo ("refund request for order " <> order.id.getId <> " already closed; not re-filing")
          | otherwise -> do
            mbTxn <- listToMaybe <$> QPaymentTransaction.findAllByOrderId order.id
            case mbTxn of
              Nothing -> Nothing <$ logError ("refund to source: no payment transaction for order " <> order.id.getId <> "; cannot file a refund request")
              Just txn -> do
                reqId <- generateGUID
                now <- getCurrentTime
                let reqRow =
                      DRefundRequest.RefundRequest
                        { id = reqId,
                          requestType = Just DRefundRequest.STANDARD,
                          stage = Nothing,
                          subjectId = Nothing,
                          raisedById = Nothing,
                          currentPool = Nothing,
                          currentDeadline = Nothing,
                          supportDetails = Nothing,
                          orderId = Just order.id,
                          transactionId = Just txn.id,
                          transactionAmount = order.amount,
                          currency = order.currency,
                          refundPurpose = requestPurpose,
                          personId = booking.riderId,
                          requestedAmount = Just order.amount,
                          requestedRefundComponents = Nothing,
                          approvedRefundedComponents = Nothing,
                          status = DRefundRequest.APPROVED,
                          code = DRefundRequest.RefundRequestCode "WALLET_TOPUP_REFUND_TO_SOURCE",
                          description = "Wallet top-up refund to source (" <> show charge.purpose <> ")",
                          responseDescription = Nothing,
                          evidenceS3Path = Nothing,
                          deductFromDriver = Nothing,
                          refundsAmount = Just order.amount,
                          refundsId = Nothing,
                          refundsTries = 1,
                          merchantId = booking.merchantId,
                          merchantOperatingCityId = booking.merchantOperatingCityId,
                          createdAt = now,
                          updatedAt = now
                        }
                QRefundRequest.create reqRow
                pure (Just reqRow)

-- | Part of a settled Charge goes back to the rider, as ops approved it (the refund request carries
--   the approved components): the per-component credits land in the wallet as the transfer's
--   accrual and the same transfer sends them to the card. A gateway rejection takes the credits
--   back; a failure after submit leaves them in the wallet for the retry.
refundSettled ::
  (RefundFlow m r c) =>
  DRB.Booking ->
  DRide.Ride ->
  DRefundRequest.RefundRequest ->
  [RidePayment.RefundComponentSplit] ->
  -- | the platform-funded discount recovered from the driver's side (0 when absorbed)
  HighPrecMoney ->
  -- | retry a failed gateway attempt
  Bool ->
  m (Either FinanceError DT.Transfer)
refundSettled booking ride req splits discountRecovery retry = do
  orderId <- QRefundRequest.orderIdOf req
  order <- QOrder.findById orderId >>= fromMaybeM (PaymentOrderNotFound orderId.getId)
  account <- walletAccount booking req.currency
  let creditCtx = RidePayment.applyBookingProviderFieldsToCtx booking (walletCtx booking req.currency ride.id.getId)
      taxRegime = RidePayment.ledgerTaxRegime booking.riderTaxRates [] creditCtx
      accrual = OutboundAccrual {postAccrual = RidePayment.createRefundCreditLegs creditCtx taxRegime req.id splits discountRecovery}
  sendRefund account booking req order (ByMode booking.paymentMode ride.driverAccountId) retry Refund.chargeRefundRefType (Just accrual) (Refund.storeSplits splits)

-- | The refund rail: submit asks the gateway for the refund and records the attempt on the request;
--   the gateway's refund status is classified by the one mapping in SharedLogic.RiderPayment.Refund.
--   Polling reads the Refunds row the attempt wrote (the CheckRefundStatus job keeps it fresh).
refundRail :: (RefundFlow m r c) => DRB.Booking -> DRefundRequest.RefundRequest -> DOrder.PaymentOrder -> RefundRoute -> Bool -> HighPrecMoney -> TransferRail m
refundRail booking req order route retry amount =
  TransferRail
    { railKey = DT.JUSPAY_REFUND,
      submit = \submission -> do
        let gwReq =
              DPayment.RefundPaymentServiceReq
                { orderId = order.id,
                  merchantOpCityId = cast booking.merchantOperatingCityId,
                  driverAccountId = case route of
                    ByMode _ acc -> acc
                    ByServiceType _ _ -> Nothing,
                  email = Nothing,
                  amount = Just amount,
                  retryIfFailed = retry,
                  -- targets this request's own attempt, so the payment lib does not answer for a
                  -- sibling refund of the same order
                  refundsId = req.refundsId
                }
            call = case route of
              ByServiceType serviceType sdk -> SPayment.makeRefundPaymentByServiceType booking.merchantId booking.merchantOperatingCityId serviceType sdk gwReq
              ByMode mode _ -> SPayment.makeRefundPayment booking.merchantId booking.merchantOperatingCityId mode gwReq
        res <- withTryCatch "refund:gateway" call
        case res of
          -- the payment library answers a gateway refusal with a FAILURE attempt (below); an
          -- exception here is ours or the network's, and the gateway may still have the refund
          Left err -> pure (RailAmbiguous (show err))
          Right Nothing -> pure (RailRejected "the gateway did not raise the refund (another attempt of this order is pending or already succeeded)")
          Right (Just resp) -> do
            QRefundRequest.updateRefundIdAndStatus (Just (Id resp.refundId)) DRefundRequest.APPROVED req.id
            attempt <- HQRefunds.findById (Id resp.refundId)
            case attempt of
              Just a
                | Refund.unknownRefundOutcome a -> do
                  -- the gateway's late answer finds a charge refund's transfer by the attempt's id
                  when (submission.referenceType == Refund.chargeRefundRefType) $
                    QTE.stampSubmissionById (Just resp.refundId) 1 submission.transferId
                  pure $ RailAmbiguous ("gateway call failed without an id: " <> show resp.errorCode)
                -- the payment library records a decline as a FAILURE attempt and returns it: nothing was sent
                | a.status == Payment.REFUND_FAILURE && a.isApiCallSuccess == Just False ->
                  pure $ RailRejected ("gateway refused the refund: " <> fromMaybe (show resp.errorCode) (a.errorMessage <|> a.errorCode))
              _ -> pure RailAccepted {railOrderId = resp.refundId, railStatus = show resp.status},
      pollStatus = \t -> case t.railOrderId of
        Nothing -> pure Nothing
        Just refundId -> fmap (\(r :: Fields.Refunds) -> show r.status) <$> HQRefunds.findById (Id refundId),
      classifyStatus = Refund.classifyRefundStatus,
      collectPayload = Nothing
    }

-- ---------------------------------------------------------------------------
-- Unwinding: the booking will not collect
-- ---------------------------------------------------------------------------

-- | A rider who cancels while a Charge funded before confirm is still unpaid simply left the pay
--   screen: no fee, no push.
isUnpaidAbandon :: (ChargeFlow m r) => DRB.Booking -> SBCR.CancellationSource -> m Bool
isUnpaidAbandon booking source
  | source /= SBCR.ByUser || not booking.requiresPaymentBeforeConfirm || booking.status /= DRB.NEW = pure False
  | otherwise = do
    cs <- filter (.bookingOwned) <$> chargesOf booking
    if null cs then pure False else or <$> mapM unfunded cs
  where
    unfunded c =
      currentStatus booking c <&> \case
        Planned -> True
        AwaitingFunds _ -> True
        _ -> False

data Verdict = Return | Detach | Keep deriving (Eq, Show)

-- | Return whatever this booking will not collect, decided from the booking's and its rides' state
--   (re-read, so the caller's row may be stale), never from a flag the caller passes:
--
--     ended without its ride (cancelled, replaced, never confirmed)  every Charge
--     completed                                                      the deposit only
--     waiting for another driver (one of its rides was cancelled)    that ride's own Charges; a Charge
--                                                                    the booking owns stays for the next ride
--
--   Each Charge returned has its in-flight top-up cancelled (a card authorisation, a booth terminal
--   order), then its holds released or, per policy, its unspent top-ups sent back to source. A
--   deposit a fee-bearing cancellation keeps was settled before this ('Purpose.Deposit.forfeit') and
--   is skipped as settled. A cancelled ride with no Charge of its own (a cash ride, a ride a
--   booking-owned Charge just left) has its lines and invoice voided and its intent cancelled.
--   Idempotent: run again after a top-up landed late, it refunds that too.
unwind :: (RefundFlow m r c) => DRB.Booking -> m ()
unwind booking0 = do
  booking <- fromMaybe booking0 <$> QRB.findById booking0.id
  rides <- QRide.findAllByRBId booking.id
  cs <- mapMaybe (toCharge booking rides) <$> Kernel.findByReferenceIds (booking.id.getId : map (.id.getId) rides)
  let ended = booking.status `elem` DRB.terminalBookingStatus && booking.status /= DRB.COMPLETED
      rideOf charge = charge.rideId >>= \rideId -> find ((== rideId) . (.id)) rides
      rideCancelled charge = maybe False ((== DRide.CANCELLED) . (.status)) (rideOf charge)
      verdict charge
        | ended = Return
        | booking.status == DRB.COMPLETED = if charge.purpose == RC.BookingDeposit then Return else Keep
        | rideCancelled charge = if charge.bookingOwned then Detach else Return
        | otherwise = Keep
      ownsFare ride charge = charge.purpose == RC.RideFare && charge.rideId == Just ride.id && not charge.bookingOwned
  forM_ cs $ \charge -> case verdict charge of
    Return -> unwindOne booking charge
    -- the row stays anchored on the booking; the next ride adopts it by being the live one
    Detach -> logInfo $ "charge " <> charge.id.getId <> " (" <> show charge.purpose <> ") stays with booking " <> booking.id.getId <> " for its next ride"
    Keep -> pure ()
  forM_ [r | r <- rides, r.status == DRide.CANCELLED, not (any (ownsFare r) cs)] $ \ride -> do
    when ride.onlinePayment $
      TopUp.cancelCardIntent booking.merchantId booking.merchantOperatingCityId booking.paymentMode ride.id
    void $ RidePayment.voidRidePaymentEntriesAndInvoice ride.id.getId

unwindOne :: (RefundFlow m r c) => DRB.Booking -> Charge -> m ()
unwindOne booking charge = do
  status <- currentStatus booking charge
  let returnedBefore = status `elem` [Released, Refunded]
  if status `elem` [Settled, Moved]
    then logDebug ("charge " <> charge.id.getId <> " (" <> show charge.purpose <> ") already " <> show status <> "; nothing to unwind")
    else do
      res <- withTryCatch ("charge:unwind:" <> show charge.purpose) $ do
        policy <- policyOf booking charge
        unless returnedBefore $ cancelInFlight booking charge policy
        if policy.autoRefundUnspentTopUp
          then refundToSource charge booking
          else unless returnedBefore $ release charge booking "booking ended; charge returned to the wallet"
      case res of
        Left err -> logError $ "charge " <> charge.id.getId <> " (" <> show charge.purpose <> ") of booking " <> booking.id.getId <> " could not be unwound; settle it manually: " <> show err
        Right () -> pure ()

-- | Cancel the top-up a Charge still has in flight. A card authorisation is keyed on the ride, a
--   booth terminal order on the booking; a pay-now order on the app's sheet simply expires at the
--   gateway, and a payment landing after this returns through the webhook's terminal-booking path.
cancelInFlight :: (RefundFlow m r c) => DRB.Booking -> Charge -> ChargePolicy -> m ()
cancelInFlight booking charge policy
  | TopUp.serviceTypeFor charge.purpose booking.paymentInstrument == DOrder.RideBooking = TopUp.abortBoothOrder booking.id
  | policy.topUpShape == RC.CardIntent =
    whenJust charge.rideId $ TopUp.cancelCardIntent booking.merchantId booking.merchantOperatingCityId booking.paymentMode
  | otherwise = pure ()

-- | The policy a Charge was planned under, resolved again now. A Charge is always wallet-funded.
policyOf :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> Charge -> m ChargePolicy
policyOf booking charge = Policy.resolve $ Policy.inputFor booking charge.purpose True
