{-
  Domain.Types.Extra.RiderCharge

  The vocabulary of a rider Charge, shared by the Charge row (booking_payment) and the
  per-city RiderChargePolicy config table. See SharedLogic.RiderPayment.Charge for the model.
-}
module Domain.Types.Extra.RiderCharge where

import Kernel.Prelude
import qualified Tools.Beam.UtilsTH as UtilsTH

-- | What the rider is being charged for. A booking (or its ride) carries at most one Charge per
--   purpose.
data ChargePurpose
  = -- | the fare of the ride, with every line the BPP priced (toll, parking, taxes, platform fee)
    RideFare
  | -- | refundable stake on a scheduled ride; forfeited only on a fee-bearing cancellation
    BookingDeposit
  | -- | the fee a cancellation leaves the rider owing
    CancellationFee
  | -- | a tip added after the ride ended and its fare was already collected
    Tip
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

-- | When the Charge is authorized and settled.
data ChargeTiming
  = -- | must be funded before the Beckn confirm leaves (deposit, booth prepay)
    BeforeConfirm
  | -- | hold when a driver is assigned, settle when the ride ends
    AtAssign
  | -- | hold and settle when the ride ends
    AtRideEnd
  | -- | whenever the event happens (cancellation, tip, dues)
    OnEvent
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

-- | Whether the money passes through the rider's wallet at all.
data FundingMode
  = -- | every rupee is a wallet top-up, every collection a wallet debit
    ViaWallet
  | -- | the rider pays the driver directly; BAP keeps a memo ledger only
    Cash
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

-- | The two shapes a gateway top-up can take. Both are kernel INBOUND transfers into the wallet.
data TopUpShape
  = -- | a Juspay / Paytm order the rider pays on a sheet or a booth device, credited when CHARGED
    PayNowOrder
  | -- | authorize on a saved card now, capture when the debit settles (Stripe, Juspay intents)
    CardIntent
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

-- | What to do when the wallet cannot cover a hold.
data ShortfallPolicy
  = -- | the hold waits until the top-up lands (BeforeConfirm charges)
    TopUpBeforeHold
  | -- | the hold posts now and the top-up runs alongside it (AtAssign / AtRideEnd charges)
    TopUpAlongsideHold
  | -- | post the debit, let the wallet go negative: the rider owes dues
    AllowNegative
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

-- | Lifecycle of a Charge. The hold ledger entries and the top-up transfer rows are the
--   authoritative records; this is the one-word summary a status endpoint or a job reads.
data ChargeStatus
  = -- | planned, nothing posted yet
    CHARGE_PLANNED
  | -- | the wallet could not cover the hold; a top-up for the shortfall is awaited
    CHARGE_HOLD_PENDING_FUNDS
  | -- | the hold is placed; the money is reserved against this Charge
    CHARGE_HELD
  | -- | the hold is settled; the money left the wallet
    CHARGE_SETTLED
  | -- | the hold was voided; the money is spendable again
    CHARGE_RELEASED
  | -- | a settled Charge was reversed into the wallet (and possibly sent back to source)
    CHARGE_REFUNDED
  | -- | the Charge could not be funded in time and its booking ended
    CHARGE_FAILED
  | -- | the Charge moved to a replacement booking (reschedule, reallocation)
    CHARGE_REKEYED
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(UtilsTH.mkBeamInstancesForEnumAndList ''ChargePurpose)
$(UtilsTH.mkBeamInstancesForEnumAndList ''ChargeTiming)
$(UtilsTH.mkBeamInstancesForEnumAndList ''FundingMode)
$(UtilsTH.mkBeamInstancesForEnumAndList ''TopUpShape)
$(UtilsTH.mkBeamInstancesForEnumAndList ''ShortfallPolicy)
$(UtilsTH.mkBeamInstancesForEnumAndList ''ChargeStatus)
