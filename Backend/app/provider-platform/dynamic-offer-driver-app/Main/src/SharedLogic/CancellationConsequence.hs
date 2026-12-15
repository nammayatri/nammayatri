{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Phase D of the cancellation unification (docs/backend/design/cancellation-consequence-matrix-plan.md):
-- ONE dimensioned table decides every consequence of a cancellation — customer money,
-- driver coins, driver penalty, collection mode, side effects — keyed on the fault
-- verdict and its rule name. The matrix is AUTHORITATIVE: no matching row means no
-- consequences (logged); there is no fallback to the old JsonLogic amount rules.
--
-- Resolution is most-specific-wins over nullable dimensions (null = wildcard) with fixed
-- weights so ties are impossible between rows with different dimension sets; equal-score
-- rows (a validation failure) resolve deterministically by lowest id.
module SharedLogic.CancellationConsequence where

import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import Data.List (sortOn)
import Data.Ord (Down (..))
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.CancellationConsequenceMatrix as DCCM
import qualified Domain.Types.Common as DTC
import qualified Domain.Types.ConsequenceCollectionMode as CollectionMode
import qualified Domain.Types.DriverStats as Fields
import qualified Domain.Types.Extra.CancellationConsequenceMatrix as DExtra
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.TransporterConfig as DTransporterConfig
import Kernel.Beam.Functions (createWithKV, updateOneWithKV)
import Kernel.Beam.Lib.UtilsTH (HasSchemaName)
import Kernel.Prelude
import qualified Kernel.Storage.Beam.SystemConfigs as BeamSC
import qualified Kernel.Storage.Queries.SystemConfigs as KSQS
import Kernel.Types.Id
import qualified Kernel.Types.SystemConfigs as KTSC
import qualified Kernel.Types.TimeBound as TB
import Kernel.Utils.Common
import qualified Lib.DriverCoins.Types as DCT2
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.Types.SpecialLocation as SL
import qualified Sequelize as Se
import qualified SharedLogic.CancellationFault as CancellationFault
import qualified SharedLogic.CancellationSignals as CancellationSignals
import qualified Storage.CachedQueries.CancellationConsequenceMatrix as CQCCM
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import qualified Storage.Queries.DriverStats as QDriverStats
import Tools.Error

data ConsequenceInput = ConsequenceInput
  { merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    faultVerdict :: Maybe CancellationFault.FaultVerdict,
    cancelledBy :: DCT2.CancellationType,
    tripCategory :: DTC.TripCategory,
    scheduledAcceptanceMode :: Maybe DRide.ScheduledAcceptanceMode,
    isAutoAccepted :: Maybe Bool,
    vehicleServiceTier :: DTC.ServiceTierType,
    driverCohortJourneyMappingIds :: [Id DCJM.CohortJourneyMapping],
    area :: Maybe SL.Area,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    isDashboardBooking :: Bool,
    -- city-LOCAL wall-clock time of the cancellation (UTC + transporterConfig
    -- timeDiffFromUtc) — timeBounds windows are authored in local time
    localTime :: UTCTime,
    -- DriverStats.rating of the assigned driver; Nothing (unrated / stats missing)
    -- only matches rows without a rating band
    driverRating :: Maybe Centesimal
  }
  deriving (Generic, Show)

-- | Resolve against an already-loaded matrix row set. The cancel path fetches the city's
-- rows once (one cached read) and reuses that same list for both the cohort-gate check
-- (cityRowsHaveCohort) and resolution, instead of fetching twice.
resolveConsequenceFromRows :: (CacheFlow m r, EsqDBFlow m r) => [DCCM.CancellationConsequenceMatrix] -> ConsequenceInput -> m (Maybe DCCM.CancellationConsequenceMatrix)
resolveConsequenceFromRows rows input = do
  let eventVerdict = input.faultVerdict <&> \v -> show v.atFault
      eventRule = (.rule) <$> input.faultVerdict
      matches row =
        row.active
          && dimMatches row.faultVerdict eventVerdict
          && dimMatches row.faultRule eventRule
          && dimMatches row.cancelledBy (Just input.cancelledBy)
          && dimMatches row.tripCategory (Just input.tripCategory)
          && dimMatches row.scheduledAcceptanceMode input.scheduledAcceptanceMode
          && dimMatches row.isAutoAccepted input.isAutoAccepted
          && dimMatches row.vehicleServiceTier (Just input.vehicleServiceTier)
          && cohortMatches row.cohortJourneyMappingId input.driverCohortJourneyMappingIds
          && dimMatches row.area input.area
          && dimMatches row.paymentInstrument input.paymentInstrument
          && ratingBandMatches row input.driverRating
          && timeBoundMatches row input.localTime
      candidates = filter matches rows
      mbWinner = listToMaybe $ sortOn (\r -> (Down (specificity r), r.id.getId)) candidates
  case mbWinner of
    Nothing -> do
      logError $ "CancellationConsequenceMatrix miss: no row matched for city " <> input.merchantOperatingCityId.getId <> ", verdict=" <> show eventVerdict <> ", rule=" <> show eventRule <> ", cancelledBy=" <> show input.cancelledBy <> " — NO consequences applied"
      pure Nothing
    Just row
      | input.isDashboardBooking && row.exemptDashboardBookings -> do
        logInfo $ "CancellationConsequenceMatrix: row " <> row.id.getId <> " exempts dashboard bookings — no consequences applied"
        pure Nothing
      | otherwise -> pure (Just row)

-- null dimension on the row = wildcard; a set dimension requires the event value to match
-- (an absent event value does NOT match a set dimension)
dimMatches :: Eq a => Maybe a -> Maybe a -> Bool
dimMatches Nothing _ = True
dimMatches (Just rowVal) (Just eventVal) = rowVal == eventVal
dimMatches (Just _) Nothing = False

cohortMatches :: Maybe (Id DCJM.CohortJourneyMapping) -> [Id DCJM.CohortJourneyMapping] -> Bool
cohortMatches Nothing _ = True
cohortMatches (Just cjmId) driverCjmIds = cjmId `elem` driverCjmIds

-- No band (both bounds null) = wildcard. min is INCLUSIVE, max is EXCLUSIVE, so
-- adjacent bands ("< 4.5" / ">= 4.5") tile the rating scale without overlap. An
-- unrated driver does NOT match a row with a band (absent event value vs set dimension).
ratingBandMatches :: DCCM.CancellationConsequenceMatrix -> Maybe Centesimal -> Bool
ratingBandMatches row mbRating
  | isNothing row.minDriverRating && isNothing row.maxDriverRating = True
  | otherwise = case mbRating of
    Nothing -> False
    Just r -> maybe True (<= r) row.minDriverRating && maybe True (r <) row.maxDriverRating

-- Unbounded = wildcard; a bounded row applies only when the city-local time falls inside
-- one of its windows (findBoundedDomain semantics: per-weekday/per-day windows, midnight
-- wrap split, strict interval ends). NOTE: a BoundedByWeekday and a BoundedByDay row can
-- both match the same instant — that tie resolves by lowest id like any equal-score pair.
timeBoundMatches :: DCCM.CancellationConsequenceMatrix -> UTCTime -> Bool
timeBoundMatches row localTime =
  row.timeBounds == TB.Unbounded || not (null (TB.findBoundedDomain [row] localTime))

-- fixed precedence: cohortJourneyMappingId > faultRule > faultVerdict > cancelledBy
-- > tripCategory > scheduledAcceptanceMode > isAutoAccepted > vehicleServiceTier
-- > area/paymentInstrument > driverRating band > timeBounds. Rating band and time are least significant: they override an
-- otherwise-identical row, never trump a more specific dimension match.
specificity :: DCCM.CancellationConsequenceMatrix -> (Bool, Bool, Bool, Bool, Bool, Bool, Bool, Bool, Int, Bool, Bool)
specificity row =
  ( isJust row.cohortJourneyMappingId,
    isJust row.faultRule,
    isJust row.faultVerdict,
    isJust row.cancelledBy,
    isJust row.tripCategory,
    isJust row.scheduledAcceptanceMode,
    isJust row.isAutoAccepted,
    isJust row.vehicleServiceTier,
    fromEnum (isJust row.area) + fromEnum (isJust row.paymentInstrument),
    isJust row.minDriverRating || isJust row.maxDriverRating,
    row.timeBounds /= TB.Unbounded
  )

-- | Build the resolver input from a full booking — the ONE place the dimension values
-- come from, so every resolution site (charge calc, side effects, coin fork when it has
-- the full booking) produces identical inputs and the per-ride cache stays coherent.
-- transporterConfig's timeDiffFromUtc localises timeBounds windows; its
-- scheduledRideOpenToAllThresholdMinutes also feeds effectiveAcceptanceMode. driverId is
-- the ride's assigned driver — their DriverStats.rating feeds the rating-band dimension
-- (missing stats/rating just means band rows don't match; never an error).
buildConsequenceInputFromBooking :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => SRB.Booking -> DRide.Ride -> Maybe CancellationFault.FaultVerdict -> DCT2.CancellationType -> DTransporterConfig.TransporterConfig -> Id DP.Person -> [Id DCJM.CohortJourneyMapping] -> m ConsequenceInput
buildConsequenceInputFromBooking booking ride mbFaultVerdict cancelledBy transporterConfig driverId driverCohortJourneyMappingIds = do
  mbPaymentMethod <- forM booking.paymentMethodId $ \pmId ->
    CQMPM.findByIdAndMerchantOpCityId pmId booking.merchantOperatingCityId
      >>= fromMaybeM (MerchantPaymentMethodNotFound pmId.getId)
  localTime <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  driverRating <- QDriverStats.findById (cast driverId) <&> (>>= (.rating))
  -- a booking without a payment method is treated as Cash
  let bookingPaymentInstrument = maybe DMPM.Cash (.paymentInstrument) mbPaymentMethod
  pure
    ConsequenceInput
      { merchantOperatingCityId = booking.merchantOperatingCityId,
        faultVerdict = mbFaultVerdict,
        cancelledBy = cancelledBy,
        tripCategory = booking.tripCategory,
        scheduledAcceptanceMode = CancellationSignals.effectiveAcceptanceMode booking ride transporterConfig,
        isAutoAccepted = booking.isAutoAccepted,
        vehicleServiceTier = booking.vehicleServiceTier,
        driverCohortJourneyMappingIds = driverCohortJourneyMappingIds,
        area = booking.area,
        paymentInstrument = Just bookingPaymentInstrument,
        isDashboardBooking = booking.isDashboardRequest,
        localTime = localTime,
        driverRating = driverRating
      }

data CustomerChargeBreakup = CustomerChargeBreakup
  { fee :: Maybe HighPrecMoney,
    feeTax :: Maybe Tax.TaxBreakup,
    commission :: Maybe HighPrecMoney,
    commissionTax :: Maybe Tax.TaxBreakup
  }
  deriving (Generic, Show)

-- | Customer money from the row's customerDeduction. Direction is explicit in the
-- constructor (amounts always positive):
--
--   * MoneyDeduction — charge: FixedMoney carries the amount; PercentageMoney is % of estimated fare clamped to [minAmount, maxAmount]
--     (max cap wins a misconfigured min > max). Tax is always a percentage of the base;
--     commission is fixed or a percentage of the base.
--   * MoneyAddition — credit: reduces the customer's outstanding cancellation dues
--     (clamped at zero downstream, no dues row is created). Internally represented as a
--     negative fee; tax/commission never apply to credits.
--   * Coin variants on the customer side are meaningless (riders have no coin wallet)
--     and yield no charge.
computeCustomerCharge :: DCCM.CancellationConsequenceMatrix -> HighPrecMoney -> Maybe HighPrecMoney -> CustomerChargeBreakup
computeCustomerCharge row fareBasis mbBookingDeposit =
  case row.customerDeduction of
    Just (DExtra.MoneyDeduction money) ->
      let deduction = moneyDeductionAmount money fareBasis mbBookingDeposit
          commissionAndTax = row.customerCommissionAndTax
          taxWith mbConfig taxable = mbConfig >>= \config -> Tax.taxOn (Tax.chargeRegime config) (Just config) taxable
          feeTaxOf = taxWith (customerFeeTaxConfig row)
          commissionTaxOf = taxWith (commissionAndTax >>= (.commissionTax)) . Tax.Inclusive
          inclusive = amountsAreInclusiveOfTax row
          toTaxable amount = if inclusive then Tax.Inclusive amount else Tax.Exclusive amount
          baseOf taxable amount = if inclusive then amount - Tax.taxTotal (feeTaxOf taxable) else amount
          feeTaxable = toTaxable deduction
          base = baseOf feeTaxable deduction
          baseCommission = customerCommission row base
       in CustomerChargeBreakup
            { fee = Just base,
              feeTax = feeTaxOf feeTaxable,
              commission = baseCommission,
              commissionTax = commissionTaxOf =<< baseCommission
            }
    Just (DExtra.MoneyAddition money) ->
      let credit = moneyDeductionAmount money fareBasis mbBookingDeposit
       in CustomerChargeBreakup (Just (negate (abs credit))) Nothing Nothing Nothing
    _ -> CustomerChargeBreakup Nothing Nothing Nothing Nothing

shouldCarryForwardDues :: Maybe DCCM.CancellationConsequenceMatrix -> Bool
shouldCarryForwardDues mbRow = (mbRow >>= (.collectionMode)) `notElem` [Just CollectionMode.ImmediateCapture, Just CollectionMode.PayBeforeNextRide]

customerFeeTaxConfig :: DCCM.CancellationConsequenceMatrix -> Maybe Tax.TaxConfig
customerFeeTaxConfig row =
  let asPct = fromRational . (.getHighPrecMoney)
   in row.customerCommissionAndTax >>= \c -> (\pct -> Tax.TaxConfig {tax = asPct pct, cgst = asPct <$> c.cgstPercentage, sgst = asPct <$> c.sgstPercentage, igst = asPct <$> c.igstPercentage}) <$> c.taxPercentage

amountsAreInclusiveOfTax :: DCCM.CancellationConsequenceMatrix -> Bool
amountsAreInclusiveOfTax row = fromMaybe False ((.amountsInclusiveOfTax) =<< row.customerCommissionAndTax)

customerIsCharged :: DCCM.CancellationConsequenceMatrix -> Bool
customerIsCharged row = case row.customerDeduction of
  Just (DExtra.MoneyDeduction _) -> True
  _ -> False

customerCommission :: DCCM.CancellationConsequenceMatrix -> HighPrecMoney -> Maybe HighPrecMoney
customerCommission row base
  | not (customerIsCharged row) = Nothing
  | otherwise =
    ((.commission) =<< row.customerCommissionAndTax) <&> \case
      DExtra.FixedRate {amount} -> amount
      DExtra.PercentageRate {percentage} -> base * percentage / 100

moneyDeductionAmount :: DExtra.MoneyDeduction -> HighPrecMoney -> Maybe HighPrecMoney -> HighPrecMoney
moneyDeductionAmount money fareBasis mbBookingDeposit = case money of
  DExtra.FixedMoney {amount} -> amount
  DExtra.PercentageMoney {percentage, minAmount, maxAmount} ->
    let raw = percentage * fareBasis / 100
        floored = maybe raw (max raw) minAmount
     in maybe floored (min floored) maxAmount
  -- No deposit on the booking resolves to 0, which dropZeroCharge downstream turns into
  -- "no charge" -- a fee-less booking is never charged by a MatchBookingDeposit row.
  DExtra.MatchBookingDeposit -> fromMaybe 0 mbBookingDeposit

-- | Driver coins from the row (Nothing when the driver consequence is money or absent).
-- The matrix stores a POSITIVE count with the direction in the constructor; the coin
-- engine takes a signed delta, so this adapter negates deductions. abs() guards against
-- any row that slipped past validation with a signed count.
driverCoinDeduction :: DCCM.CancellationConsequenceMatrix -> Maybe (Int, Maybe Int)
driverCoinDeduction row =
  row.driverDeduction >>= \case
    DExtra.CoinDeduction {coins, expirySeconds} -> Just (negate (abs coins), expirySeconds)
    DExtra.CoinAddition {coins, expirySeconds} -> Just (abs coins, expirySeconds)
    _ -> Nothing

-- | Could a driver-initiated cancel in this city cost the driver money? Used for overlay
-- copy (FEE_APPLIES vs FREE_CANCEL) at pickup-progress time, where the fault verdict is
-- not known yet: True when ANY active row a driver cancel could match (cancelledBy
-- wildcard or CancellationByDriver) carries a positive MONEY driver deduction. Replaces
-- the retired farePolicy.driverCancellationPenaltyAmount fare-params snapshot.
-- timeBounds are deliberately IGNORED here: a row that only charges at peak still makes
-- FEE_APPLIES the honest overlay copy, since the cancel may land inside the window.
cityHasDriverCancelMoneyPenalty :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> HighPrecMoney -> m Bool
cityHasDriverCancelMoneyPenalty merchantOpCityId fareBasis = do
  rows <- CQCCM.findAllByMerchantOpCityId merchantOpCityId
  pure $ any (\r -> r.active && dimMatches r.cancelledBy (Just DCT2.CancellationByDriver) && maybe False (> 0) (driverMoneyDeduction r fareBasis)) rows

-- | Does this city have ANY active matrix row keyed on a cohort? Used to short-circuit the
-- per-driver incentive-journey assignment lookup on the cancel hot path: unless a
-- cohort-targeted row exists, the driver's cohort ids can never change the resolution, so
-- we skip the lookup entirely (the common case for merchants not using cohort rows). Reads
-- the same Redis-cached row set resolveConsequence uses, so it adds no extra DB hit.
-- | True when the city has any active cohort-targeted matrix row — the gate for doing the
-- per-driver cohort lookup. Pure over an already-loaded row set so the cancel hot path can
-- fetch the city's matrix rows once and reuse them (see resolveConsequenceFromRows).
cityRowsHaveCohort :: [DCCM.CancellationConsequenceMatrix] -> Bool
cityRowsHaveCohort = any (\r -> r.active && isJust r.cohortJourneyMappingId)

-- | Driver money from the row (Nothing when the driver consequence is coins or absent).
-- The matrix stores POSITIVE amounts with the direction in the constructor; downstream
-- (DriverCancellationPenalty) takes a signed amount, so this adapter emits positive for
-- a penalty (DriverFee/wallet debit) and negative for an addition (wallet credit; the
-- legacy DriverFee path cannot pay out and skips with a log).
driverMoneyDeduction :: DCCM.CancellationConsequenceMatrix -> HighPrecMoney -> Maybe HighPrecMoney
driverMoneyDeduction row fareBasis =
  -- Deposit is a customer-side concept: MatchBookingDeposit resolves to 0 here (no deposit
  -- passed), so a misconfigured driver-side row charges nothing rather than something.
  row.driverDeduction >>= \case
    DExtra.MoneyDeduction money -> Just (abs (moneyDeductionAmount money fareBasis Nothing))
    DExtra.MoneyAddition money -> Just (negate (abs (moneyDeductionAmount money fareBasis Nothing)))
    _ -> Nothing

driverRideCreditDeduction :: DCCM.CancellationConsequenceMatrix -> HighPrecMoney -> Maybe HighPrecMoney
driverRideCreditDeduction row earnedBasis =
  row.driverDeduction >>= \case
    DExtra.RideCreditDeduction money -> Just (abs (moneyDeductionAmount money earnedBasis Nothing))
    _ -> Nothing

--------------------------------------------------------------------------------------
-- Global fault-rule name registry, stored as a JSON list in system_configs under
-- 'cancellation_fault_rule_registry' (NOT per city). Dashboard validation joins fault
-- rule outputs and matrix rows against it so a typo cannot silently fall through to
-- wildcard rows.

data FaultRuleRegistryEntry = FaultRuleRegistryEntry
  { name :: Text,
    description :: Text,
    active :: Bool
  }
  deriving (Generic, Show, FromJSON, ToJSON)

faultRuleRegistryConfigId :: Text
faultRuleRegistryConfigId = "cancellation_fault_rule_registry"

getFaultRuleRegistry :: (CacheFlow m r, EsqDBFlow m r, HasSchemaName BeamSC.SystemConfigsT) => m [FaultRuleRegistryEntry]
getFaultRuleRegistry = KSQS.findById faultRuleRegistryConfigId <&> maybe [] (fromMaybe [] . decodeFromText)

isRegisteredFaultRule :: (CacheFlow m r, EsqDBFlow m r, HasSchemaName BeamSC.SystemConfigsT) => Text -> m Bool
isRegisteredFaultRule ruleName = any (\entry -> entry.active && entry.name == ruleName) <$> getFaultRuleRegistry

-- | Replace the whole registry list (dashboard upsert does read-modify-write).
putFaultRuleRegistry :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, HasSchemaName BeamSC.SystemConfigsT) => [FaultRuleRegistryEntry] -> m ()
putFaultRuleRegistry entries = do
  let encoded = encodeToText entries
  mbExisting <- KSQS.findById faultRuleRegistryConfigId
  case mbExisting of
    Just _ -> updateOneWithKV [Se.Set BeamSC.configValue encoded] [Se.Is BeamSC.id $ Se.Eq faultRuleRegistryConfigId]
    Nothing -> createWithKV KTSC.SystemConfigs {id = faultRuleRegistryConfigId, configValue = encoded}
