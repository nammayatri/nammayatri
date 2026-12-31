{-
  SharedLogic.RiderPayment.Policy

  How a city collects a Charge: the per-(city, purpose) RiderChargePolicy row, resolved on top of
  defaults that reproduce the behaviour from before the table existed. Every payment knob a city
  has lives in that table; RiderConfig carries none. A city with no rows keeps:

    * deposit:      scheduled rides only; wallet first, funded before confirm, shortfall paid on a
                    Juspay sheet, 20 min to pay, hold kept 10 min past start for a never-staffed
                    booking, unspent top-ups refunded
    * fare:         wallet when the merchant takes online payment and the rider did not choose cash,
                    held at assignment, settled 60 s after ride end, shortfall authorized on the saved
                    card, no refund requests (dues blocking the next ride is the wallet class's own
                    setting: finance_account_config.enforceMinBalance)
    * booth fare:   a rider paying at a booth terminal (instrument BoothOnline) prepays the platform's
                    slice of the fare BEFORE confirm, on the terminal; 5 min to pay, unspent money
                    refunded. The instrument is a policy dimension, so a city may change this per row.
    * cancellation: wallet, settled 60 s after the event, shortfall captured on the card whoever
                    cancelled; when an old BPP sends no collection mode the platform does not collect
    * tip:          wallet, settled on the event, card

  'riderChargePolicyErrors' is the one place a row's rules live; the dashboard runs it on create
  and on verify so an inconsistent policy cannot be saved.
-}
module SharedLogic.RiderPayment.Policy
  ( ChargePolicy (..),
    PolicyInput (..),
    inputFor,
    resolve,
    resolveForCity,
    defaultPolicy,
    applyRow,
    withFundingMode,
    riderChargePolicyErrors,
    bookingPaysOnline,
    instrumentDecidesFunding,
    refundsEnabledFor,
    capturesNow,
  )
where

import qualified BecknV2.OnDemand.Utils.Common as Utils
import Data.List (sortOn)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderChargePolicy as DT
import qualified Domain.Types.VehicleCategory as DVC
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.RiderChargePolicy (RiderChargePolicyDimensions (..))

data ChargePolicy = ChargePolicy
  { -- | the purpose is charged at all. For CancellationFee: the platform collects the fee when the
    --   BPP's on_cancel carries no collection mode (a modern BPP's mode is always authoritative)
    enabled :: Bool,
    fundingMode :: RC.FundingMode,
    timing :: RC.ChargeTiming,
    -- | what happens when the wallet cannot cover the hold. For CancellationFee: when the rider cancelled
    shortfall :: RC.ShortfallPolicy,
    -- | CancellationFee only: the shortfall policy when the driver (or the system) cancelled
    driverCancelShortfall :: RC.ShortfallPolicy,
    topUpShape :: RC.TopUpShape,
    -- | BeforeConfirm: how long an unfunded Charge may wait before its booking is cancelled
    graceSeconds :: Int,
    -- | BeforeConfirm: how long after the ride's start a never-staffed booking keeps its hold
    holdGraceSeconds :: Int,
    -- | AtRideEnd / OnEvent: how long after the event the hold settles and the top-up is captured
    settleDelay :: NominalDiffTime,
    orderExpiryMinutes :: Int,
    autoRefundUnspentTopUp :: Bool,
    -- | riders (and ops) may raise refund requests against settled Charges of this purpose
    refundsEnabled :: Bool
  }
  deriving (Eq, Show, Generic)

data PolicyInput = PolicyInput
  { merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    purpose :: RC.ChargePurpose,
    vehicleCategory :: Maybe DVC.VehicleCategory,
    isScheduled :: Maybe Bool,
    -- | how the rider chose to pay (card, cash, booth terminal); a dimension because a booth rider
    --   prepays before confirm where a card rider is charged at assign
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    -- | the merchant takes online payment and the rider did not pick cash: today's isOnlinePayment
    onlineByInstrument :: Bool
  }

-- | The input for a Charge of this booking: the booking's facts, plus whether the platform collects
--   it (for the fare, what the merchant and the rider's instrument say; True for anything collected
--   before confirm and for a fee, which the platform always owns).
inputFor :: DRB.Booking -> RC.ChargePurpose -> Bool -> PolicyInput
inputFor booking purpose onlineByInstrument' =
  PolicyInput
    { merchantOperatingCityId = booking.merchantOperatingCityId,
      purpose,
      vehicleCategory = Just (Utils.castVehicleCategoryToDomain (Utils.mapServiceTierToCategory booking.vehicleServiceTierType)),
      isScheduled = Just booking.isScheduled,
      paymentInstrument = booking.paymentInstrument,
      onlineByInstrument = onlineByInstrument'
    }

-- | The policy for one Charge: the most specific matching row applied on top of the defaults.
resolve :: (CacheFlow m r, EsqDBFlow m r) => PolicyInput -> m ChargePolicy
resolve input = do
  rows <- rowsFor input.merchantOperatingCityId input.purpose input.vehicleCategory input.isScheduled input.paymentInstrument
  let base = defaultPolicy input.purpose input.onlineByInstrument input.isScheduled input.paymentInstrument
  pure $ maybe base (applyRow base) (listToMaybe (sortOn (negate . specificity) rows))

-- | The city-wide policy of a purpose, for decisions made without a booking to hand (a refund
--   request, the Beckn payment terms at select): the row with no narrowing, else the defaults.
resolveForCity :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> RC.ChargePurpose -> m ChargePolicy
resolveForCity mocId purpose = do
  rows <- rowsFor mocId purpose Nothing Nothing Nothing
  let base = defaultPolicy purpose True Nothing Nothing
  pure $ maybe base (applyRow base) (listToMaybe (sortOn specificity rows))

rowsFor :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> RC.ChargePurpose -> Maybe DVC.VehicleCategory -> Maybe Bool -> Maybe DMPM.PaymentInstrument -> m [DT.RiderChargePolicy]
rowsFor mocId purpose vehicleCategory isScheduled paymentInstrument =
  getConfig
    ( RiderChargePolicyDimensions
        { merchantOperatingCityId = mocId.getId,
          purpose = Just purpose,
          vehicleCategory = vehicleCategory,
          isScheduled = isScheduled,
          paymentInstrument = paymentInstrument
        }
    )
    Nothing

specificity :: DT.RiderChargePolicy -> Int
specificity row = length (filter (== True) [isJust row.vehicleCategory, isJust row.isScheduled, isJust row.paymentInstrument])

-- | The behaviour a city had before RiderChargePolicy existed, for a booking with these facts.
defaultPolicy :: RC.ChargePurpose -> Bool -> Maybe Bool -> Maybe DMPM.PaymentInstrument -> ChargePolicy
defaultPolicy purpose onlineByInstrument isScheduled paymentInstrument = case purpose of
  RC.BookingDeposit ->
    ChargePolicy
      { -- a deposit was ever taken on scheduled rides only
        enabled = isScheduled == Just True,
        fundingMode = RC.ViaWallet,
        timing = RC.BeforeConfirm,
        shortfall = RC.TopUpBeforeHold,
        driverCancelShortfall = RC.TopUpBeforeHold,
        topUpShape = RC.PayNowOrder,
        graceSeconds = 1200,
        holdGraceSeconds = 600,
        settleDelay = 0,
        orderExpiryMinutes = 30,
        autoRefundUnspentTopUp = True,
        refundsEnabled = False
      }
  -- the platform's slice of a booth-paid fare is collected on the terminal before the confirm goes
  RC.RideFare
    | paymentInstrument == Just DMPM.BoothOnline ->
      ChargePolicy
        { enabled = True,
          fundingMode = RC.ViaWallet,
          timing = RC.BeforeConfirm,
          shortfall = RC.TopUpBeforeHold,
          driverCancelShortfall = RC.TopUpBeforeHold,
          topUpShape = RC.PayNowOrder,
          graceSeconds = 300,
          holdGraceSeconds = 600,
          settleDelay = 0,
          orderExpiryMinutes = 30,
          autoRefundUnspentTopUp = True,
          refundsEnabled = False
        }
  RC.RideFare ->
    ChargePolicy
      { enabled = True,
        fundingMode = if onlineByInstrument then RC.ViaWallet else RC.Cash,
        timing = RC.AtAssign,
        shortfall = RC.TopUpAlongsideHold,
        driverCancelShortfall = RC.TopUpAlongsideHold,
        topUpShape = RC.CardIntent,
        graceSeconds = 0,
        holdGraceSeconds = 0,
        settleDelay = 60,
        orderExpiryMinutes = 30,
        autoRefundUnspentTopUp = False,
        refundsEnabled = False
      }
  RC.CancellationFee ->
    ChargePolicy
      { -- the platform collected nothing when an old BPP left the collection mode open
        enabled = False,
        fundingMode = if onlineByInstrument then RC.ViaWallet else RC.Cash,
        timing = RC.OnEvent,
        shortfall = RC.TopUpAlongsideHold,
        driverCancelShortfall = RC.TopUpAlongsideHold,
        topUpShape = RC.CardIntent,
        graceSeconds = 0,
        holdGraceSeconds = 0,
        settleDelay = 60,
        orderExpiryMinutes = 30,
        autoRefundUnspentTopUp = False,
        refundsEnabled = False
      }
  RC.Tip ->
    ChargePolicy
      { enabled = True,
        fundingMode = if onlineByInstrument then RC.ViaWallet else RC.Cash,
        timing = RC.OnEvent,
        shortfall = RC.TopUpAlongsideHold,
        driverCancelShortfall = RC.TopUpAlongsideHold,
        topUpShape = RC.CardIntent,
        graceSeconds = 0,
        holdGraceSeconds = 0,
        settleDelay = 0,
        orderExpiryMinutes = 30,
        autoRefundUnspentTopUp = False,
        refundsEnabled = False
      }

-- | A row overrides the fields it sets; its Maybe fields fall through to the base.
applyRow :: ChargePolicy -> DT.RiderChargePolicy -> ChargePolicy
applyRow base row =
  ChargePolicy
    { enabled = row.enabled,
      fundingMode = fromMaybe base.fundingMode row.fundingMode,
      timing = row.timing,
      shortfall = row.shortfall,
      driverCancelShortfall = fromMaybe row.shortfall row.driverCancelShortfall,
      topUpShape = fromMaybe base.topUpShape row.topUpShape,
      graceSeconds = fromMaybe base.graceSeconds row.graceSeconds,
      holdGraceSeconds = fromMaybe base.holdGraceSeconds row.holdGraceSeconds,
      settleDelay = maybe base.settleDelay fromIntegral row.settleDelaySec,
      orderExpiryMinutes = fromMaybe base.orderExpiryMinutes row.orderExpiryMinutes,
      autoRefundUnspentTopUp = row.autoRefundUnspentTopUp,
      refundsEnabled = row.refundsEnabled
    }

-- | The policy for the way this fare is really paid. A cash fare has nothing to capture later, so it
--   settles at ride end whatever the row's settle delay says: the cashback payout job reads only
--   settled entries and does not come back for one that settles after it ran.
withFundingMode :: RC.FundingMode -> ChargePolicy -> ChargePolicy
withFundingMode fundingMode policy = case fundingMode of
  RC.Cash -> policy {fundingMode, settleDelay = 0}
  RC.ViaWallet -> policy {fundingMode}

-- | Every rule a policy row has to satisfy. Pure, so the dashboard can run it on the staged row and
--   unit tests can pin it.
riderChargePolicyErrors :: DT.RiderChargePolicy -> [Text]
riderChargePolicyErrors row =
  catMaybes
    [ guardErr (row.fundingMode == Just RC.Cash && isJust row.topUpShape) "a Cash policy cannot carry a top-up shape: cash never tops the wallet up",
      guardErr (row.timing == RC.BeforeConfirm && row.shortfall /= RC.TopUpBeforeHold) "a BeforeConfirm policy must use TopUpBeforeHold: the confirm waits for the money",
      guardErr (row.timing == RC.BeforeConfirm && maybe True (<= 0) row.graceSeconds) "a BeforeConfirm policy needs a positive graceSeconds: how long the booking may wait for the money",
      guardErr (row.timing /= RC.BeforeConfirm && row.shortfall == RC.TopUpBeforeHold) "TopUpBeforeHold only makes sense before confirm; later charges hold first and top up alongside",
      guardErr (row.purpose == RC.BookingDeposit && row.shortfall == RC.AllowNegative) "a booking deposit is a stake the rider puts down; it cannot be lent by letting the wallet go negative",
      guardErr (row.purpose == RC.BookingDeposit && row.timing /= RC.BeforeConfirm) "a booking deposit is held before confirm: that is what the BPP is told it holds",
      guardErr (row.purpose `elem` [RC.CancellationFee, RC.Tip] && row.timing /= RC.OnEvent) "cancellation fees and tips are charged when they happen (OnEvent)",
      guardErr (row.purpose == RC.RideFare && row.timing == RC.BeforeConfirm && row.fundingMode == Just RC.Cash) "a fare collected before confirm is prepaid to the platform; it cannot be Cash",
      guardErr (row.purpose /= RC.CancellationFee && isJust row.driverCancelShortfall) "driverCancelShortfall only applies to a CancellationFee policy: who cancelled matters for no other charge",
      guardErr (row.driverCancelShortfall == Just RC.TopUpBeforeHold) "a cancellation fee is charged after the event; driverCancelShortfall cannot wait for a top-up first",
      guardErr (row.purpose `elem` [RC.BookingDeposit, RC.Tip] && row.refundsEnabled) "refund requests exist for fares and cancellation fees; an unspent deposit goes back through autoRefundUnspentTopUp and a tip is not refundable",
      guardErr (maybe False (< 0) row.graceSeconds) "graceSeconds cannot be negative",
      guardErr (maybe False (< 0) row.holdGraceSeconds) "holdGraceSeconds cannot be negative",
      guardErr (maybe False (< 0) row.settleDelaySec) "settleDelaySec cannot be negative",
      guardErr (maybe False (<= 0) row.orderExpiryMinutes) "orderExpiryMinutes must be positive",
      guardErr (row.topUpShape == Just RC.CardIntent && row.timing == RC.BeforeConfirm) "a card intent is authorized and captured later; before confirm the rider pays an order now"
    ]
  where
    guardErr cond msg = if cond then Just msg else Nothing

-- | Whether this booking is paid online as far as the instrument goes: the input to the fare default.
--   Kept here so every caller derives it the same way.
bookingPaysOnline :: Maybe DM.Merchant -> DRB.Booking -> Bool
bookingPaysOnline mbMerchant booking = maybe False (.onlinePayment) mbMerchant && booking.paymentInstrument /= Just DMPM.Cash

-- | The city lets the rider's payment instrument decide how the fare is funded: its RideFare row
--   leaves fundingMode open. Select and init then tell the BPP that a cash or booth rider is not
--   collected by the platform. A city with no RideFare row, or one that forces a funding mode,
--   sends the platform's payment terms whatever the instrument (the behaviour before the table).
instrumentDecidesFunding :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> m Bool
instrumentDecidesFunding mocId = do
  rows <- rowsFor mocId RC.RideFare Nothing Nothing Nothing
  pure $ maybe False (isNothing . (.fundingMode)) (listToMaybe (sortOn specificity rows))

-- | Riders and ops may raise refund requests against this purpose in this city.
refundsEnabledFor :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> RC.ChargePurpose -> m Bool
refundsEnabledFor mocId purpose = (.refundsEnabled) <$> resolveForCity mocId purpose

-- | A cancellation fee's shortfall is captured on the card now rather than left as dues, for the
--   party that cancelled. Only consulted when the BPP sent no collection mode.
capturesNow :: ChargePolicy -> DBCR.CancellationSource -> Bool
capturesNow policy source =
  let rule = case source of
        DBCR.ByUser -> policy.shortfall
        _ -> policy.driverCancelShortfall
   in rule /= RC.AllowNegative
