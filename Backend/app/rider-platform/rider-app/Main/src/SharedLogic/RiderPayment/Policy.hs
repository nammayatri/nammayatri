{-
  SharedLogic.RiderPayment.Policy

  How a city collects a Charge: the per-(city, purpose) RiderChargePolicy row, resolved on top of
  defaults that reproduce the behaviour from before the table existed. A city with no rows keeps:

    * deposit:      wallet first, funded before confirm, shortfall paid on a Juspay sheet, 20 min to pay,
                    hold kept 10 min past start for a never-staffed booking, unspent top-ups refunded
    * fare:         wallet when the merchant takes online payment and the rider did not choose cash,
                    held at assignment, settled at ride end after RiderConfig.executePaymentDelay,
                    shortfall authorized on the saved card, a negative wallet blocks the next ride
    * cancellation: wallet, settled on the event after RiderConfig.cancellationPaymentDelay, card
    * tip:          wallet, settled on the event, card

  'riderChargePolicyErrors' is the one place a row's rules live; the dashboard runs it on create
  and on verify so an inconsistent policy cannot be saved.
-}
module SharedLogic.RiderPayment.Policy
  ( ChargePolicy (..),
    PolicyInput (..),
    resolve,
    defaultPolicy,
    applyRow,
    riderChargePolicyErrors,
    onlineByInstrument,
  )
where

import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderChargePolicy as DT
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.VehicleCategory as DVC
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.RiderChargePolicy (RiderChargePolicyDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))

data ChargePolicy = ChargePolicy
  { enabled :: Bool,
    fundingMode :: RC.FundingMode,
    timing :: RC.ChargeTiming,
    shortfall :: RC.ShortfallPolicy,
    topUpShape :: RC.TopUpShape,
    -- | BeforeConfirm: how long an unfunded Charge may wait before its booking is cancelled
    graceSeconds :: Int,
    -- | BeforeConfirm: how long after the ride's start a never-staffed booking keeps its hold
    holdGraceSeconds :: Int,
    -- | AtRideEnd / OnEvent: how long after the event the hold settles and the top-up is captured
    settleDelay :: NominalDiffTime,
    orderExpiryMinutes :: Int,
    autoRefundUnspentTopUp :: Bool,
    blockNewRidesWhenNegative :: Bool
  }
  deriving (Eq, Show, Generic)

data PolicyInput = PolicyInput
  { merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    purpose :: RC.ChargePurpose,
    vehicleCategory :: Maybe DVC.VehicleCategory,
    isScheduled :: Maybe Bool,
    -- | the merchant takes online payment and the rider did not pick cash: today's isOnlinePayment
    onlineByInstrument :: Bool
  }

-- | The policy for one Charge: the most specific matching row applied on top of the defaults.
resolve :: (CacheFlow m r, EsqDBFlow m r) => PolicyInput -> m ChargePolicy
resolve input = do
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = input.merchantOperatingCityId.getId}) Nothing
  rows <-
    getConfig
      ( RiderChargePolicyDimensions
          { merchantOperatingCityId = input.merchantOperatingCityId.getId,
            purpose = Just input.purpose,
            vehicleCategory = input.vehicleCategory,
            isScheduled = input.isScheduled
          }
      )
      Nothing
  let base = defaultPolicy input.purpose input.onlineByInstrument riderConfig
  pure $ maybe base (applyRow base) (mostSpecific rows)
  where
    mostSpecific = listToMaybe . sortOn (negate . specificity)
    specificity row = length (filter id [isJust row.vehicleCategory, isJust row.isScheduled])

-- | The behaviour a city had before RiderChargePolicy existed.
defaultPolicy :: RC.ChargePurpose -> Bool -> Maybe DRC.RiderConfig -> ChargePolicy
defaultPolicy purpose onlineByInstrument riderConfig = case purpose of
  RC.BookingDeposit ->
    ChargePolicy
      { enabled = True,
        fundingMode = RC.ViaWallet,
        timing = RC.BeforeConfirm,
        shortfall = RC.TopUpBeforeHold,
        topUpShape = RC.PayNowOrder,
        graceSeconds = 1200,
        holdGraceSeconds = 600,
        settleDelay = 0,
        orderExpiryMinutes = 30,
        autoRefundUnspentTopUp = True,
        blockNewRidesWhenNegative = False
      }
  RC.RideFare ->
    ChargePolicy
      { enabled = True,
        fundingMode = if onlineByInstrument then RC.ViaWallet else RC.Cash,
        timing = RC.AtAssign,
        shortfall = RC.TopUpAlongsideHold,
        topUpShape = RC.CardIntent,
        graceSeconds = 0,
        holdGraceSeconds = 0,
        settleDelay = maybe 60 (.executePaymentDelay) riderConfig,
        orderExpiryMinutes = 30,
        autoRefundUnspentTopUp = False,
        blockNewRidesWhenNegative = True
      }
  RC.CancellationFee ->
    ChargePolicy
      { enabled = True,
        fundingMode = if onlineByInstrument then RC.ViaWallet else RC.Cash,
        timing = RC.OnEvent,
        shortfall = RC.TopUpAlongsideHold,
        topUpShape = RC.CardIntent,
        graceSeconds = 0,
        holdGraceSeconds = 0,
        settleDelay = maybe 60 (.cancellationPaymentDelay) riderConfig,
        orderExpiryMinutes = 30,
        autoRefundUnspentTopUp = False,
        blockNewRidesWhenNegative = True
      }
  RC.Tip ->
    ChargePolicy
      { enabled = True,
        fundingMode = if onlineByInstrument then RC.ViaWallet else RC.Cash,
        timing = RC.OnEvent,
        shortfall = RC.TopUpAlongsideHold,
        topUpShape = RC.CardIntent,
        graceSeconds = 0,
        holdGraceSeconds = 0,
        settleDelay = 0,
        orderExpiryMinutes = 30,
        autoRefundUnspentTopUp = False,
        blockNewRidesWhenNegative = False
      }

-- | A row overrides the fields it sets; its Maybe fields fall through to the base.
applyRow :: ChargePolicy -> DT.RiderChargePolicy -> ChargePolicy
applyRow base row =
  ChargePolicy
    { enabled = row.enabled,
      fundingMode = fromMaybe base.fundingMode row.fundingMode,
      timing = row.timing,
      shortfall = row.shortfall,
      topUpShape = fromMaybe base.topUpShape row.topUpShape,
      graceSeconds = fromMaybe base.graceSeconds row.graceSeconds,
      holdGraceSeconds = fromMaybe base.holdGraceSeconds row.holdGraceSeconds,
      settleDelay = maybe base.settleDelay fromIntegral row.settleDelaySec,
      orderExpiryMinutes = fromMaybe base.orderExpiryMinutes row.orderExpiryMinutes,
      autoRefundUnspentTopUp = row.autoRefundUnspentTopUp,
      blockNewRidesWhenNegative = row.blockNewRidesWhenNegative
    }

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
onlineByInstrument :: Maybe DM.Merchant -> DRB.Booking -> Bool
onlineByInstrument mbMerchant booking = maybe False (.onlinePayment) mbMerchant && booking.paymentInstrument /= Just DMPM.Cash
