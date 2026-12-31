module SharedLogic.FRFSPassOverride
  ( OverrideBenefitConfig (..),
    OverrideBenefitEntry (..),
    PassTicketBenefitConfig (..),
    PassPricingConfig (..),
    PointsBenefitConfig (..),
    entryPoints,
    pointsCoverageBenefit,
    validateTopUpAmount,
    entryVehicleTypes,
    isPointsCandidate,
    isPointsPass,
    canonicalPointsTerm,
    withPointsBalances,
    pointsPassIds,
    OverrideBenefit (..),
    PercentageSaving (..),
    FixedSaving (..),
    benefitForPayment,
    entryForPayment,
    pointsConfigForPayment,
    isPointsTerm,
    entryFromPass,
    validateEntry,
    bonusPercentageCap,
    grantBonusPercentage,
    ApplicablePass (..),
    LegStops (..),
    requiresStopMatch,
    hasPurchasedStops,
    coversStopPair,
    PassOption (..),
    mkPassOptionAPIEntity,
    passOptionsForQuote,
    resolvePassOverride,
    refundPassOverrideTrip,
    hasPendingTripRefund,
    claimPendingPointsRefund,
    clearPendingPointsRefund,
    hasPendingPointsRefund,
    hasReleasedTrip,
    hasUnreleasedDebit,
    releasePassOverrideTripOnFailure,
    maxTripCountFromPass,
    isUnlimitedPass,
    registerHasPass,
    checkHasPass,
    getFRFSOverrideApplicablePassesByPersonId,
    applyOverrideBenefit,
    benefitForOverrideAppliedEntity,
    passForOverrideAppliedEntity,
    paymentForOverrideAppliedEntity,
    isFullyPassCovered,
    fullyCoveredByPass,
    passCoveredBankRef,
    isOndcConfig,
    passOfferAllowed,
    PassCandidate (..),
    loadPassCandidates,
    filterCandidatesForLeg,
    localTripDay,
    localTripDayForCity,
    bookingTripDay,
    ticketQuantityForBooking,
    withinQuantityCap,
    categorySelectionCost,
    ConsumeResult (..),
    remainingTrips,
    benefitFromPass,
    isUnlimitedBenefit,
    seededRemainingTrips,
    consumeTrip,
    consumeTripOnce,
    TripDebitResult (..),
    spendTripForBooking,
    passLegsNotCoverable,
    refundTrip,
    adjustTrips,
    revertTripAdjustment,
    passPaymentEntityType,
    zeroTrips,
    breakoffTripCountFor,
    settleableAmountFor,
    netTripAdjustment,
    tripCapacity,
    tryWithTripCountLock,
    BookedTripWindow (..),
    checkOverlappingBookingLimit,
    recordBookedTrip,
    recordAndDetectOverLimit,
    releaseBookedTrip,
    migrateTripDebitMarker,
  )
where

import qualified API.Types.UI.FRFSTicketService as FRFSTicketServiceAPI
import qualified BecknV2.FRFS.Enums as Spec
import Control.Applicative ((<|>))
import Data.List (nub, nubBy, sortOn)
import qualified Data.Time as T
import qualified Domain.Types.EntityValueLog as DEntityValueLog
import qualified Domain.Types.FRFSConfig as DFRFSConfig
import qualified Domain.Types.FRFSQuote as DFRFSQuote
import qualified Domain.Types.FRFSQuoteCategory as Fields
import qualified Domain.Types.FRFSSearch as DFRFSSearch
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBooking
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Pass as DPass
import Domain.Types.PassOverrideConfig
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPPP
import qualified Domain.Types.RiderConfig as Fields
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.FRFSPassTicketStatistics as FRFSPassTicketStatistics
import qualified SharedLogic.Finance.PassPoints as PassPoints
import qualified Storage.CachedQueries.Pass as CQPass
import Storage.ConfigPilot.Config.FRFSConfig (FRFSConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.EntityValueLog as QEntityValueLog
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PersonExtra as QPersonExtra
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import Tools.Error

isFullyPassCovered :: Maybe HighPrecMoney -> Bool
isFullyPassCovered = maybe False (<= 0)

fullyCoveredByPass :: DFRFSTicketBooking.FRFSTicketBooking -> Bool
fullyCoveredByPass booking =
  booking.overrideType == Just DFRFSTicketBooking.PassOverride
    && isJust booking.overrideAppliedEntityId
    && isFullyPassCovered booking.overriddenAmount

passCoveredBankRef :: DFRFSTicketBooking.FRFSTicketBooking -> Maybe Text
passCoveredBankRef booking
  | fullyCoveredByPass booking = booking.overrideAppliedEntityId
  | otherwise = Nothing

withinQuantityCap :: Int -> Maybe Int -> Bool
withinQuantityCap totalQuantity mbCap = totalQuantity <= fromMaybe 1 mbCap

-- | Price of a category selection against its quote's categories -- shared so two pre-booking
-- affordability checks can never drift apart on the formula.
categorySelectionCost :: [FRFSTicketServiceAPI.FRFSCategorySelectionReq] -> [Fields.FRFSQuoteCategory] -> HighPrecMoney
categorySelectionCost selection quoteCategories =
  sum [category.price.amount * fromIntegral sel.quantity | sel <- selection, category <- quoteCategories, category.id == sel.quoteCategoryId]

data ApplicablePass = ApplicablePass
  { purchasedPassPayment :: DPPP.PurchasedPassPayment,
    pass :: DPass.Pass,
    benefit :: OverrideBenefit,
    availableTripCount :: Maybe Int,
    unlimitedTripCount :: Bool,
    -- | Set only for a One Pass purse, which is what makes it a purse rather than a trip meter.
    pointsConfig :: Maybe PointsBenefitConfig,
    -- | One Pass only: the purse's spendable balance. 'Nothing' for every other kind of pass, whose
    -- meter is its trip count.
    availablePoints :: Maybe HighPrecMoney,
    -- | Modes this pass may be used for; a single-mode pass carries just its catalog mode.
    applicableVehicleTypes :: [Spec.VehicleCategory]
  }

data LegStops = LegStops
  { fromStopCode :: Text,
    toStopCode :: Text
  }
  deriving (Show, Eq)

requiresStopMatch :: ApplicablePass -> Bool
requiresStopMatch applicablePass =
  applicablePass.benefit.enforceStopPair == Just True && hasPurchasedStops applicablePass

hasPurchasedStops :: ApplicablePass -> Bool
hasPurchasedStops applicablePass =
  isJust applicablePass.purchasedPassPayment.sourceStopCode || isJust applicablePass.purchasedPassPayment.destinationStopCode

coversStopPair :: Maybe LegStops -> Price -> ApplicablePass -> Bool
coversStopPair mbLegStops adultBaseUnitPrice applicablePass
  | onPurchasedPair = True
  | not withinFareCap = False
  | not (requiresStopMatch applicablePass) = True
  | otherwise = coveredAsCheaper
  where
    payment = applicablePass.purchasedPassPayment
    withinFareCap = maybe True (adultBaseUnitPrice.amount <=) payment.maximumOverrideableFarePerTicket
    coveredAsCheaper =
      applicablePass.benefit.allowCheaperStopPairs == Just True
        && isJust payment.maximumOverrideableFarePerTicket
    onPurchasedPair = case (mbLegStops, payment.sourceStopCode, payment.destinationStopCode) of
      (Just legStops, Just sourceStopCode, Just destinationStopCode) ->
        (legStops.fromStopCode == sourceStopCode && legStops.toStopCode == destinationStopCode)
          || ( applicablePass.benefit.allowRoundTrip == Just True
                 && legStops.fromStopCode == destinationStopCode
                 && legStops.toStopCode == sourceStopCode
             )
      _ -> False

coverageSupported :: DIBC.IntegratedBPPConfig -> Price -> Bool
coverageSupported integratedBPPConfig overriddenTotal =
  not (isOndcConfig integratedBPPConfig && isFullyPassCovered (Just overriddenTotal.amount))

passOfferAllowed :: DIBC.IntegratedBPPConfig -> Maybe Bool -> Bool
passOfferAllowed integratedBPPConfig mbEnforceFRFSPass =
  integratedBPPConfig.passOverrideApplicable == Just True
    && (integratedBPPConfig.autoEnforceFRFSPass /= Just False || mbEnforceFRFSPass == Just True)

isOndcConfig :: DIBC.IntegratedBPPConfig -> Bool
isOndcConfig integratedBPPConfig = case integratedBPPConfig.providerConfig of
  DIBC.ONDC _ -> True
  _ -> False

validateEntry :: OverrideBenefitEntry -> Either Text OverrideBenefit
validateEntry (TicketBenefit benefit) = validateBenefitWith True benefit
validateEntry (PointsBenefit config) = do
  void $ validatePoints config
  -- The synthesized benefit is ours, not ops', so this only guards the derivation itself.
  validateBenefitWith False (pointsCoverageBenefit config)
validateEntry (PassTicketBenefit config) = do
  void $ validatePricing config.pricing
  when (isUnlimitedBenefit config.benefit) $ do
    when (config.pricing.variableTripCount == Just True) $
      Left "an unlimited route priced pass cannot have variable_trip_count"
    unless (maybe False (> 0) config.pricing.unlimitedPricedTripCount) $
      Left "an unlimited route priced pass needs a positive pricing.unlimited_priced_trip_count"
  validateBenefitWith (config.pricing.variableTripCount /= Just True) config.benefit

-- | A points purse has no saving and no trip count to check; what it does have is a mode list it
-- cannot be used without, and caps that are meaningless at zero or below.
validatePoints :: PointsBenefitConfig -> Either Text PointsBenefitConfig
validatePoints config
  | null config.applicableVehicleTypes =
    Left "points: applicable_vehicle_types is empty, so this pass could never buy a ticket"
  | maybe False (< 0) config.bonusPercentage =
    Left "points: bonus_percentage cannot be negative, a grant is never less than what was paid"
  | maybe False (<= 0) config.maxFarePerTicket =
    Left "points: max_fare_per_ticket must be positive"
  | maybe False (<= 0) config.maxTicketsPerBooking =
    Left "points: max_tickets_per_booking must be positive"
  | maybe False (any (<= 0)) config.topUpRecommendations =
    Left "points: top_up_recommendations amounts must be positive"
  | maybe False (\amounts -> length (nub amounts) /= length amounts) config.topUpRecommendations =
    Left "points: top_up_recommendations amounts must be distinct"
  | maybe False null config.applicableTicketCategories =
    Left "points: applicable_ticket_categories is empty, so this pass could never buy a ticket"
  | maybe False (/= 100) config.percentageCovered =
    -- The purse's own debit always reserves the full fare regardless of this value, so below 100 it
    -- would drain the purse at full price while charging the rider a discounted one.
    Left "points: percentage_covered must be 100 (partial coverage is not wired into the purse debit yet)"
  | config.unlimitedTripCount == Just False =
    -- A purse tracks no trip count of its own -- balance is its only meter -- so there is nothing
    -- for a numeric trip cap to count against.
    Left "points: unlimited_trip_count cannot be false, a purse has no trip count of its own to cap"
  | otherwise = Right config

-- | The most bonus a grant gives outside a city set up for FRFS testing; above it a value is taken for a typo.
maxBonusPercentage :: HighPrecMoney
maxBonusPercentage = 100

-- | 'Nothing' in a city set up for FRFS testing, where a small payment has to fund many test bookings.
bonusPercentageCap :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> m (Maybe HighPrecMoney)
bonusPercentageCap cityId = do
  mbFrfsConfig <- getConfig (FRFSConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  pure $ if maybe False DFRFSConfig.isFRFSTestingEnabled mbFrfsConfig then Nothing else Just maxBonusPercentage

-- | The bonus a grant uses, whatever the row says: never negative, and never above the city's cap.
grantBonusPercentage :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> PointsBenefitConfig -> m HighPrecMoney
grantBonusPercentage cityId config = do
  let configured = max 0 (fromMaybe 0 config.bonusPercentage)
  bonusPercentageCap cityId <&> \case
    Just cap | configured > cap -> cap
    _ -> configured

-- | A purse purchase/top-up at a rider-chosen amount, not the catalog's fixed price. No requested
-- amount leaves the catalog's own grant behaviour untouched (the existing first-purchase path, a
-- plain @amount &times; (1 + bonusPercentage \/ 100)@ grant same as any other).
-- 'topUpRecommendations' is a UI hint only -- any positive amount is accepted whether or not it
-- matches one.
validateTopUpAmount :: MonadFlow m => Maybe HighPrecMoney -> m (Maybe HighPrecMoney)
validateTopUpAmount Nothing = pure Nothing
validateTopUpAmount (Just requestedAmount) = do
  when (requestedAmount <= 0) $ throwError (InvalidRequest "topUpAmount must be positive")
  pure (Just requestedAmount)

validatePricing :: PassPricingConfig -> Either Text PassPricingConfig
validatePricing pricing
  | savingEnabled pricing.percentageSaving (.enabled) && savingEnabled pricing.fixedSaving (.enabled) =
    Left "pricing: both percentage_saving and fixed_saving are enabled; only one may be"
  | Just p <- pricing.percentageSaving,
    p.enabled == Just True,
    p.applicableValue <= 0 || p.applicableValue >= 100 =
    Left $ "pricing.percentage_saving.applicable_value must be in (0, 100), got " <> show p.applicableValue
  | Just f <- pricing.fixedSaving,
    f.enabled == Just True,
    f.applicableValue <= 0 =
    Left $ "pricing.fixed_saving.applicable_value must be positive, got " <> show f.applicableValue
  | pricing.maximumPurchaseableTripCount <= 0 =
    Left "pricing.maximum_purchaseable_trip_count must be positive"
  | otherwise = Right pricing

validateBenefitWith :: Bool -> OverrideBenefit -> Either Text OverrideBenefit
validateBenefitWith requireTripCount benefit
  | not (savingEnabled benefit.percentageSaving (.enabled)) && not (savingEnabled benefit.fixedSaving (.enabled)) =
    Left "no enabled saving: exactly one of percentage_saving or fixed_saving must have enabled=true"
  | savingEnabled benefit.percentageSaving (.enabled) && savingEnabled benefit.fixedSaving (.enabled) =
    Left "both percentage_saving and fixed_saving are enabled; only one may be"
  | Just p <- benefit.percentageSaving,
    p.enabled == Just True,
    p.applicableValue <= 0 || p.applicableValue > 100 =
    Left $ "percentage_saving.applicable_value must be in (0, 100], got " <> show p.applicableValue
  | Just f <- benefit.fixedSaving,
    f.enabled == Just True,
    f.applicableValue <= 0 =
    Left $ "fixed_saving.applicable_value must be positive, got " <> show f.applicableValue
  | requireTripCount && not (isUnlimitedBenefit benefit) && isNothing benefit.maximumTripCount =
    Left "benefit is metered but has no maximum_trip_count"
  | maybe False (<= 0) benefit.maximumTripCount =
    Left "maximum_trip_count must be positive"
  | maybe False (<= 0) benefit.maxTicketQuantityPerOverride =
    Left "max_ticket_quantity_per_override must be positive"
  | maybe False (<= 0) benefit.breakoffTripCount =
    Left "breakoff_trip_count must be positive"
  | otherwise = Right benefit

savingEnabled :: Maybe a -> (a -> Maybe Bool) -> Bool
savingEnabled mbSaving getEnabled = maybe False ((== Just True) . getEnabled) mbSaving

benefitFromPass :: (Log m, MonadFlow m) => DPass.Pass -> m (Maybe OverrideBenefit)
benefitFromPass pass = fmap entryBenefit <$> entryFromPass pass

entryFromPass :: (Log m, MonadFlow m) => DPass.Pass -> m (Maybe OverrideBenefitEntry)
entryFromPass pass = entryFromConfig ("passId=" <> pass.id.getId) pass.overrideBenefitConfigJson

benefitForPayment :: (Log m, MonadFlow m) => DPPP.PurchasedPassPayment -> DPass.Pass -> m (Maybe OverrideBenefit)
benefitForPayment payment pass = fmap entryBenefit <$> entryForPayment payment pass

entryForPayment :: (Log m, MonadFlow m) => DPPP.PurchasedPassPayment -> DPass.Pass -> m (Maybe OverrideBenefitEntry)
entryForPayment payment pass = case payment.overrideBenefitConfigJson of
  Just config -> entryFromConfig ("paymentId=" <> payment.id.getId) (Just config)
  Nothing -> entryFromPass pass

-- | The One Pass config of a term, only once it validates -- for callers that need its values (e.g.
-- a grant's multiplier). 'Nothing' here does NOT mean "not points"; use 'isPointsTerm' for that.
pointsConfigForPayment :: (CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> m (Maybe PointsBenefitConfig)
pointsConfigForPayment payment = case payment.passId of
  Nothing -> pure Nothing
  Just passId -> CQPass.findById passId >>= maybe (pure Nothing) (fmap (entryPoints =<<) . entryForPayment payment)

-- | Whether a term's pass is tagged as a points purse, read straight off the stored config with no
-- validation gate -- so a row that fails 'validatePoints' still gets its purse settled/released.
isPointsTerm :: (CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> m Bool
isPointsTerm payment = case payment.passId of
  Nothing -> pure False
  Just passId ->
    CQPass.findById passId <&> \case
      Nothing -> False
      Just pass -> maybe False (isJust . entryPoints) (firstEntry =<< (payment.overrideBenefitConfigJson <|> pass.overrideBenefitConfigJson))

entryFromConfig :: (Log m, MonadFlow m) => Text -> Maybe OverrideBenefitConfig -> m (Maybe OverrideBenefitEntry)
entryFromConfig ref = \case
  Nothing -> do
    logError $ "FRFSPassOverride: no benefit config, or it did not parse " <> ref
    pure Nothing
  Just config -> do
    when (length config.overrideBenefits > 1) $
      logError $ "FRFSPassOverride: override_benefits has " <> show (length config.overrideBenefits) <> " entries, only the first is applied " <> ref
    case firstEntry config of
      Nothing -> do
        logError $ "FRFSPassOverride: empty override_benefits " <> ref
        pure Nothing
      Just entry -> case validateEntry entry of
        Left reason -> do
          logError $ "FRFSPassOverride: invalid benefit config, disqualifying " <> ref <> " reason=" <> reason
          pure Nothing
        Right _ -> pure (Just entry)

isUnlimitedBenefit :: OverrideBenefit -> Bool
isUnlimitedBenefit benefit = benefit.unlimitedTripCount == Just True

data PassCandidate = PassCandidate
  { payment :: DPPP.PurchasedPassPayment,
    pass :: DPass.Pass,
    benefit :: OverrideBenefit,
    availableTripCount :: Maybe Int,
    pointsConfig :: Maybe PointsBenefitConfig,
    -- | Filled by 'withPointsBalances' after loading, not by 'toCandidate': reading a purse is a
    -- finance-ledger call, and keeping it out of this module's constraints keeps every FRFS caller
    -- unchanged. 'Nothing' on a points candidate means "balance not read yet", which
    -- 'passOptionsForQuote' treats as unaffordable rather than unlimited.
    --
    -- Named apart from 'ApplicablePass.availablePoints' deliberately: this is the one of the three
    -- that gets record-updated, and under DuplicateRecordFields a shared field name makes the update
    -- ambiguous.
    purseBalance :: Maybe HighPrecMoney,
    applicableVehicleTypes :: [Spec.VehicleCategory]
  }

loadPassCandidates ::
  (CacheFlow m r, EsqDBFlow m r) =>
  DP.Person ->
  Maybe Bool ->
  T.Day ->
  m [PassCandidate]
loadPassCandidates person mbKnownHasPass tripDay = do
  hasPass <- maybe (checkHasPass person tripDay) pure mbKnownHasPass
  if not hasPass
    then pure []
    else do
      payments <-
        QPurchasedPassPayment.findAllByPersonIdAndStatuses
          Nothing
          Nothing
          person.id
          [DPurchasedPass.Active, DPurchasedPass.PreBooked]
      dedupePointsCandidates <$> (catMaybes <$> mapM toCandidate payments)
  where
    -- Several live terms of one purse (a top-up alongside the original purchase) would otherwise
    -- become several independent candidates all sharing one balance via 'withPointsBalances',
    -- leaving which one's caps/modes govern a leg arbitrary. Keep only the canonical term per
    -- purse; a trip-metered candidate is untouched, since those don't share a balance across terms.
    dedupePointsCandidates candidates = ordinaryCandidates <> mapMaybe canonicalCandidateFor purseIds
      where
        ordinaryCandidates = filter (not . isPointsCandidate) candidates
        pointsCandidates = filter isPointsCandidate candidates
        purseIds = nub (map (.payment.purchasedPassId) pointsCandidates)
        canonicalCandidateFor purseId =
          let group = filter (\c -> c.payment.purchasedPassId == purseId) pointsCandidates
              -- An ended first top-up stays Active until the pass list is read, and must not hide a purse a later one keeps live.
              coveringTripDay = filter (\c -> c.payment.startDate <= tripDay && c.payment.endDate >= tripDay) group
              eligible = if null coveringTripDay then group else coveringTripDay
           in canonicalPointsTerm (map (.payment) eligible) >>= \canonicalPayment -> find (\c -> c.payment.id == canonicalPayment.id) eligible

toCandidate :: (CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> m (Maybe PassCandidate)
toCandidate payment = case payment.passId of
  Nothing -> pure Nothing
  Just passId ->
    CQPass.findById passId >>= \case
      Nothing -> pure Nothing
      Just pass
        | pass.frfsPriceOverrideApplicable /= Just True -> pure Nothing
        | otherwise ->
          benefitForPayment payment pass >>= \case
            Nothing -> pure Nothing
            Just benefit
              | benefit.enforceStopPair == Just True && isJust payment.sourceStopCode /= isJust payment.destinationStopCode -> do
                logError $ "FRFSPassOverride: pass enforces its stop pair but the purchase has only one stop code, not offering it paymentId=" <> payment.id.getId
                pure Nothing
            Just benefit -> do
              entry <- entryForPayment payment pass
              let mbPointsConfig = entryPoints =<< entry
              availableTripCount <- remainingTrips payment benefit
              pure . Just $
                PassCandidate
                  { payment = payment,
                    pass = pass,
                    benefit = benefit,
                    availableTripCount = availableTripCount,
                    pointsConfig = mbPointsConfig,
                    purseBalance = Nothing,
                    applicableVehicleTypes = maybe [pass.vehicleType] (entryVehicleTypes pass.vehicleType) entry
                  }

remainingTrips :: (MonadFlow m, Redis.HedisFlow m r) => DPPP.PurchasedPassPayment -> OverrideBenefit -> m (Maybe Int)
remainingTrips payment benefit
  | isUnlimitedBenefit benefit = pure Nothing
  | otherwise = Just <$> seededRemainingTrips payment (allowanceFor payment benefit)

allowanceFor :: DPPP.PurchasedPassPayment -> OverrideBenefit -> Int
allowanceFor payment benefit = fromMaybe (fromMaybe 0 benefit.maximumTripCount) payment.availableTripCount

filterCandidatesForLeg :: [PassCandidate] -> Spec.VehicleCategory -> T.Day -> [ApplicablePass]
filterCandidatesForLeg candidates vehicleType tripDay =
  [ ApplicablePass
      { purchasedPassPayment = candidate.payment,
        pass = candidate.pass,
        benefit = candidate.benefit,
        availableTripCount = candidate.availableTripCount,
        unlimitedTripCount = isUnlimitedBenefit candidate.benefit,
        pointsConfig = candidate.pointsConfig,
        availablePoints = candidate.purseBalance,
        applicableVehicleTypes = candidate.applicableVehicleTypes
      }
    | candidate <- candidates,
      -- Membership, not equality: One Pass spans bus, metro and subway. A single-mode pass carries
      -- just its catalog mode, so this is exactly the previous behaviour for every existing pass.
      vehicleType `elem` candidate.applicableVehicleTypes,
      candidate.payment.startDate <= tripDay,
      candidate.payment.endDate >= tripDay,
      not (maybe False (<= 0) candidate.availableTripCount)
  ]

-- | Active first, then any other spendable status, then earliest start: the one term whose config
-- snapshot governs a purse when several of its terms could otherwise disagree (a renewal/top-up
-- keeps its own snapshot, and an unordered pick can hand back a stale one). Shared by the purse
-- view and the booking/quote path's candidate loading, so the two can never resolve a different
-- "current" config for the same purse.
canonicalPointsTerm :: [DPPP.PurchasedPassPayment] -> Maybe DPPP.PurchasedPassPayment
canonicalPointsTerm =
  listToMaybe
    . sortOn (\payment -> (if payment.status == DPurchasedPass.Active then 0 else if PassPoints.isTermSpendable payment.status then 1 else 2 :: Int, payment.startDate))

-- | Whether this candidate is a One Pass purse rather than a trip-metered pass.
isPointsCandidate :: PassCandidate -> Bool
isPointsCandidate = isJust . (.pointsConfig)

-- | Whether this applicable pass is a One Pass purse.
isPointsPass :: ApplicablePass -> Bool
isPointsPass = isJust . (.pointsConfig)

-- | The passes whose purses need reading. Separated so the caller can batch the finance reads.
pointsPassIds :: [PassCandidate] -> [Id DPurchasedPass.PurchasedPass]
pointsPassIds candidates = nub [candidate.payment.purchasedPassId | candidate <- candidates, isPointsCandidate candidate]

-- | Attach purse balances the caller has read. A points candidate with no balance in the list keeps
-- 'Nothing' and is therefore never offered, which is the safe direction: a purse whose balance could
-- not be read must not hand out free tickets.
withPointsBalances :: [(Id DPurchasedPass.PurchasedPass, HighPrecMoney)] -> [PassCandidate] -> [PassCandidate]
withPointsBalances balances = map attach
  where
    attach candidate
      | isPointsCandidate candidate =
        candidate {purseBalance = lookup candidate.payment.purchasedPassId balances}
      | otherwise = candidate

getFRFSOverrideApplicablePassesByPersonId ::
  (CacheFlow m r, EsqDBFlow m r) =>
  DIBC.IntegratedBPPConfig ->
  DP.Person ->
  Spec.VehicleCategory ->
  UTCTime ->
  Maybe Bool ->
  m [ApplicablePass]
getFRFSOverrideApplicablePassesByPersonId integratedBPPConfig person vehicleType tripTime mbClientHasPasses
  | integratedBPPConfig.passOverrideApplicable /= Just True = pure []
  | otherwise = do
    tripDay <- localTripDay person tripTime
    candidates <- loadPassCandidates person mbClientHasPasses tripDay
    pure $ filterCandidatesForLeg candidates vehicleType tripDay

localTripDay :: (CacheFlow m r, EsqDBFlow m r) => DP.Person -> UTCTime -> m T.Day
localTripDay person = localTripDayForCity person.merchantOperatingCityId

bookingTripDay :: (CacheFlow m r, EsqDBFlow m r) => DFRFSTicketBooking.FRFSTicketBooking -> m T.Day
bookingTripDay booking = localTripDayForCity booking.merchantOperatingCityId (fromMaybe booking.createdAt booking.startTime)

localTripDayForCity :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> UTCTime -> m T.Day
localTripDayForCity cityId tripTime = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  pure . T.utctDay $ addUTCTime (fromIntegral timeDiffFromUtc.getSeconds) tripTime

toApplicablePass ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Spec.VehicleCategory ->
  T.Day ->
  DPPP.PurchasedPassPayment ->
  m (Maybe ApplicablePass)
toApplicablePass vehicleType tripDay payment = do
  mbCandidate <- toCandidate payment
  pure $ case mbCandidate of
    Nothing -> Nothing
    Just candidate -> listToMaybe (filterCandidatesForLeg [candidate] vehicleType tripDay)

isUnlimitedPass :: (Log m, MonadFlow m) => DPass.Pass -> m Bool
isUnlimitedPass pass
  | pass.frfsPriceOverrideApplicable /= Just True = pure False
  | otherwise = maybe False isUnlimitedBenefit <$> benefitFromPass pass

maxTripCountFromPass :: (Log m, MonadFlow m) => DPass.Pass -> m (Maybe Int)
maxTripCountFromPass pass
  | pass.frfsPriceOverrideApplicable /= Just True = pure Nothing
  | otherwise =
    benefitFromPass pass <&> \mbBenefit -> do
      benefit <- mbBenefit
      guard (not (isUnlimitedBenefit benefit))
      benefit.maximumTripCount

data PassOption = PassOption
  { purchasedPassPaymentId :: Id DPPP.PurchasedPassPayment,
    passId :: Id DPass.Pass,
    passName :: Maybe Text,
    overriddenUnitPrice :: Price,
    overriddenTotalPrice :: Price,
    availableTripCount :: Maybe Int,
    unlimitedTripCount :: Bool,
    maxTicketQuantityPerOverride :: Maybe Int,
    -- | One Pass: what the purse can still spend, so the client can show it next to the fare.
    availablePoints :: Maybe HighPrecMoney,
    -- | One Pass: what this leg would take out of the purse — the fare the rider would otherwise
    -- have paid. 'overriddenTotalPrice' is zero for a purse, so the cost has to be carried
    -- separately; the journey-level check sums these across the legs a rider selected.
    pointsCost :: Maybe HighPrecMoney
  }
  deriving (Show, Generic)

passOptionsForQuote :: DIBC.IntegratedBPPConfig -> Maybe LegStops -> [ApplicablePass] -> Maybe Spec.ServiceTierType -> Price -> Price -> [(Price, Int)] -> [PassOption]
passOptionsForQuote integratedBPPConfig mbLegStops applicablePasses mbServiceTier adultBaseUnitPrice adultUnitPrice priceItems =
  [ PassOption
      { purchasedPassPaymentId = applicablePass.purchasedPassPayment.id,
        passId = applicablePass.pass.id,
        passName = applicablePass.purchasedPassPayment.passName,
        overriddenUnitPrice = applyOverrideBenefit applicablePass.benefit adultUnitPrice,
        overriddenTotalPrice = overriddenTotal,
        availableTripCount = applicablePass.availableTripCount,
        unlimitedTripCount = applicablePass.unlimitedTripCount,
        maxTicketQuantityPerOverride = applicablePass.benefit.maxTicketQuantityPerOverride,
        availablePoints = applicablePass.availablePoints,
        pointsCost = if isPointsPass applicablePass then Just baseTotal.amount else Nothing
      }
    | applicablePass <- applicablePasses,
      coversTier applicablePass,
      coversQuantity applicablePass,
      hasTripsForQuantity applicablePass,
      affordsQuote applicablePass,
      withinFarePerTicketCap applicablePass,
      coversStopPair mbLegStops adultBaseUnitPrice applicablePass,
      let overriddenTotal = totalWith (applyOverrideBenefit applicablePass.benefit),
      overriddenTotal.amount < baseTotal.amount,
      coverageSupported integratedBPPConfig overriddenTotal
  ]
  where
    totalQuantity = sum (map snd priceItems)
    totalWith :: (Price -> Price) -> Price
    totalWith f =
      mkPrice (Just adultUnitPrice.currency) . HighPrecMoney . sum $
        [(f unitPrice).amount.getHighPrecMoney * toRational quantity | (unitPrice, quantity) <- priceItems]
    baseTotal = totalWith (\unitPrice -> unitPrice)
    -- A One Pass purse is not priced against a tier: a bus fare comes from whichever vehicle the
    -- rider boards, and metro and subway have one tier each. So it covers any tier the catalog row
    -- does not explicitly restrict, and an unknown tier too.
    coversTier applicablePass
      | isPointsPass applicablePass =
        null applicablePass.pass.applicableVehicleServiceTiers
          || maybe True (`elem` applicablePass.pass.applicableVehicleServiceTiers) mbServiceTier
      | otherwise = maybe False (`elem` applicablePass.pass.applicableVehicleServiceTiers) mbServiceTier

    -- The purse is the meter, so a quote it cannot pay for in full must not be offered. A purse whose
    -- balance could not be read is treated as unaffordable, never as unlimited.
    affordsQuote applicablePass
      | isPointsPass applicablePass = maybe False (>= baseTotal.amount) applicablePass.availablePoints
      | otherwise = True

    -- Keeps a whole purse from draining into one long-distance fare. Applied to the base unit price,
    -- which is what the rider would otherwise have paid for one ticket.
    withinFarePerTicketCap applicablePass =
      case applicablePass.pointsConfig >>= (.maxFarePerTicket) of
        Just cap -> all (\(unitPrice, quantity) -> quantity <= 0 || unitPrice.amount <= cap) priceItems
        Nothing -> True
    coversQuantity applicablePass =
      withinQuantityCap totalQuantity applicablePass.benefit.maxTicketQuantityPerOverride
    -- Each ticket costs a trip, so offering a 2-trip pass on a 3-ticket quote would only get as
    -- far as confirm, where the spend fails and the booking dies.
    hasTripsForQuantity applicablePass =
      maybe True (>= totalQuantity) applicablePass.availableTripCount

applyOverrideBenefit :: OverrideBenefit -> Price -> Price
applyOverrideBenefit benefit basePrice
  | Just percentage <- benefit.percentageSaving,
    isEnabled percentage.enabled,
    percentage.applicableValue > 0 =
    discounted $ basePrice.amount * percentage.applicableValue / 100
  | Just fixed <- benefit.fixedSaving,
    isEnabled fixed.enabled,
    fixed.applicableValue > 0 =
    discounted fixed.applicableValue
  | otherwise = basePrice
  where
    isEnabled = fromMaybe False
    discounted saving = mkPrice (Just basePrice.currency) (max 0 (basePrice.amount - saving))

-- | The purchase that funded a booking. passId and passName both live on the payment row, so
-- describing which pass paid needs no Pass read -- only callers wanting pass config need that.
paymentForOverrideAppliedEntity :: (CacheFlow m r, EsqDBFlow m r) => Maybe Text -> m (Maybe DPPP.PurchasedPassPayment)
paymentForOverrideAppliedEntity Nothing = pure Nothing
paymentForOverrideAppliedEntity (Just entityId) = QPurchasedPassPayment.findByPrimaryKey (Id entityId)

passForOverrideAppliedEntity :: (CacheFlow m r, EsqDBFlow m r) => Maybe Text -> m (Maybe (DPPP.PurchasedPassPayment, DPass.Pass))
passForOverrideAppliedEntity Nothing = pure Nothing
passForOverrideAppliedEntity (Just entityId) = do
  mbPayment <- QPurchasedPassPayment.findByPrimaryKey (Id entityId)
  case mbPayment of
    Nothing -> pure Nothing
    Just payment -> case payment.passId of
      Nothing -> pure Nothing
      Just passId -> fmap (payment,) <$> CQPass.findById passId

benefitForOverrideAppliedEntity :: (CacheFlow m r, EsqDBFlow m r) => Maybe Text -> m (Maybe OverrideBenefit)
benefitForOverrideAppliedEntity Nothing = pure Nothing
benefitForOverrideAppliedEntity (Just entityId) = do
  mbPayment <- QPurchasedPassPayment.findByPrimaryKey (Id entityId)
  case mbPayment of
    Nothing -> pure Nothing
    Just payment -> case payment.passId of
      Nothing -> pure Nothing
      Just passId ->
        CQPass.findById passId >>= \case
          Nothing -> pure Nothing
          Just pass -> benefitForPayment payment pass

data ConsumeResult
  = Consumed Int
  | Unmetered
  | Exhausted
  | -- | Another booking for this same leg search already spent the trip. The caller must not stamp
    AlreadyConsumed
  deriving (Show, Eq)

-- Namespaced like every other key in this module. It holds the authoritative trip balance and is
-- mutated with raw DECRBY/INCRBY, so a bare "availableTripCount:" prefix colliding with anything
-- else would silently grant or destroy trips.
makeTripCountKey :: Id DPPP.PurchasedPassPayment -> Text
makeTripCountKey paymentId = "FRFSPassOverride:availableTripCount-" <> paymentId.getId

data BookedTripWindow = BookedTripWindow
  { bookingId :: Text,
    startTime :: UTCTime,
    endTime :: UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

makeOverlappingBookingsKey :: Id DPPP.PurchasedPassPayment -> T.Day -> Text
makeOverlappingBookingsKey paymentId day = "FRFSPassOverride:FRFSBookings-" <> paymentId.getId <> "-" <> show day

overlappingBookingsTtlBuffer :: Int
overlappingBookingsTtlBuffer = 6 * 60 * 60

bookingWindowDays :: (CacheFlow m r, EsqDBFlow m r) => DP.Person -> (UTCTime, UTCTime) -> m [T.Day]
bookingWindowDays person (startTime, endTime) = do
  startDay <- localTripDay person startTime
  endDay <- localTripDay person endTime
  pure [startDay .. max startDay endDay]

windowsOverlap :: (UTCTime, UTCTime) -> (UTCTime, UTCTime) -> Bool
windowsOverlap (aStart, aEnd) (bStart, bEnd) = aStart < bEnd && bStart < aEnd

dropWindowsFor ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DPPP.PurchasedPassPayment ->
  [T.Day] ->
  Text ->
  m ()
dropWindowsFor paymentId days ownerId =
  forM_ days $ \day -> do
    let key = makeOverlappingBookingsKey paymentId day
    recorded :: [BookedTripWindow] <- Redis.sMembers key
    let stale = filter (\w -> w.bookingId == ownerId) recorded
    unless (null stale) $ do
      void $ Redis.srem key stale
      logInfo $ "FRFSPassOverride: dropped " <> show (length stale) <> " window(s) for " <> ownerId <> " on " <> show day

releaseBookedTrip ::
  (CacheFlow m r, EsqDBFlow m r) =>
  DP.Person ->
  Id DPPP.PurchasedPassPayment ->
  Text ->
  UTCTime ->
  m ()
releaseBookedTrip person paymentId ownerId claimedAround = do
  day <- localTripDay person claimedAround
  let startKey = makeOverlappingBookingsKey paymentId day
  recorded :: [BookedTripWindow] <- Redis.sMembers startKey
  days <- case find (\w -> w.bookingId == ownerId) recorded of
    Just w -> bookingWindowDays person (w.startTime, w.endTime)
    Nothing -> pure [day, T.addDays 1 day]
  dropWindowsFor paymentId days ownerId

overlappingBookedTrips ::
  (CacheFlow m r, EsqDBFlow m r) =>
  DP.Person ->
  Id DPPP.PurchasedPassPayment ->
  (UTCTime, UTCTime) ->
  m [BookedTripWindow]
overlappingBookedTrips person paymentId window = do
  days <- bookingWindowDays person window
  recorded <- concat <$> mapM (Redis.sMembers . makeOverlappingBookingsKey paymentId) days
  let clashing = filter (\w -> windowsOverlap (w.startTime, w.endTime) window) recorded
  pure $ nubBy (\a b -> a.bookingId == b.bookingId) clashing

-- | Record the window, then report whether THIS booking took the pass past its cap.
-- The entrance check runs before the booking exists, so anything that acquires a pass afterwards --
-- a reconfirm, a payment that lands after the booking expired, two confirms racing on different
-- searches -- is recorded but was never checked. Everything reaching a live ticket passes through
-- here, so this is the one place a breach can be detected for certain.
-- Records first: sAdd is atomic, so concurrent writers each see their own entry plus everyone
-- else's, and only the one that actually crossed the line reports True.
recordAndDetectOverLimit ::
  (CacheFlow m r, EsqDBFlow m r, MonadMask m) =>
  DP.Person ->
  DPass.Pass ->
  Id DPPP.PurchasedPassPayment ->
  Text ->
  Maybe Text ->
  (UTCTime, UTCTime) ->
  m Bool
recordAndDetectOverLimit person pass paymentId ownerId mbParentId window =
  -- The limit gate sits OUTSIDE the lock deliberately. recordBookedTrip is itself a no-op when no
  -- limit is configured, so for such a pass -- every pass in the catalog today -- the locked block
  -- did nothing at all, while still costing a Redis round trip and the retry sleep on the
  -- on_confirm path of every pass-covered booking.
  case mfilter (> 0) pass.timeOverlappingFrfsBookingsLimit of
    Nothing -> pure False
    Just limit -> do
      (lockHeld, overLimit) <- withOverlapRecordLock paymentId $ do
        recordBookedTrip person pass paymentId ownerId window
        let ignored = ownerId : maybeToList mbParentId
        others <- filter (\w -> w.bookingId `notElem` ignored) <$> overlappingBookedTrips person paymentId window
        let overLimit = length others >= limit
        when overLimit $
          logWarning $
            "FRFSPassOverride: OVER LIMIT at record, " <> show (length others) <> " other overlapping trip(s) against limit "
              <> show limit
              <> " paymentId="
              <> paymentId.getId
              <> " bookingId="
              <> ownerId
              <> " clashingBookingIds="
              <> show (map (.bookingId) others)
        pure overLimit
      -- The verdict is only trustworthy if the read-modify-write was serialised. Unlocked, two
      -- racers each record first and then each see the other's window, so BOTH conclude they are
      -- over cap and BOTH get torn down -- at a limit of 1 the rider ends up with no booking at all,
      -- which is a worse outcome than the extra overlapping trip the cap exists to prevent. So an
      -- unlocked run still records the window (later bookings must be able to see it) but never
      -- convicts on it.
      if lockHeld
        then pure overLimit
        else do
          when overLimit $
            logWarning $
              "FRFSPassOverride: over-cap seen on an UNLOCKED record, not enforcing it -- a concurrent "
                <> "booking would reach the same verdict and both would be torn down. paymentId="
                <> paymentId.getId
                <> " bookingId="
                <> ownerId
          pure False

overlapRecordLockTtlSec :: Int
overlapRecordLockTtlSec = 10

overlapRecordLockRetries :: Int
overlapRecordLockRetries = 5

overlapRecordLockRetryDelayMicros :: Int
overlapRecordLockRetryDelayMicros = 100000

-- | Serialise the read-modify-write of one term's window set, for a bounded time.
-- Deliberately not Redis.withWaitAndLockRedis. That helper retries forever -- its Int argument is
-- the lock's expiry, not a retry count -- and it sleeps after EVERY attempt, including one that
-- took the lock uncontended. Both matter here: this runs on on_confirm, where an unbounded wait
-- holds open a booking the rider has already paid for, and the unconditional sleep was a flat
-- delay on every booking that reached this point.
-- Giving up FAILS OPEN, running the action unlocked, and reports which happened: the caller needs
-- to know, because a verdict reached without serialisation is not safe to act on. Refusing a paid
-- booking because a lock was busy would be the wrong trade, but so is trusting an unlocked read --
-- see recordAndDetectOverLimit, which records either way and only convicts on a locked run.
withOverlapRecordLock :: (CacheFlow m r, EsqDBFlow m r, MonadMask m) => Id DPPP.PurchasedPassPayment -> m a -> m (Bool, a)
withOverlapRecordLock paymentId act = go overlapRecordLockRetries
  where
    key = "FRFSPassOverride:OverlapRecordLock-" <> paymentId.getId
    go retriesLeft = do
      lockAcquired <- Redis.tryLockRedis key overlapRecordLockTtlSec
      if lockAcquired
        then (True,) <$> (act `finally` Redis.unlockRedis key)
        else
          if retriesLeft <= 0
            then do
              logWarning $
                "FRFSPassOverride: overlap record lock still held after " <> show overlapRecordLockRetries
                  <> " attempts, recording without it paymentId="
                  <> paymentId.getId
              (False,) <$> act
            else do
              threadDelay overlapRecordLockRetryDelayMicros
              go (retriesLeft - 1)

checkOverlappingBookingLimit ::
  (CacheFlow m r, EsqDBFlow m r) =>
  DP.Person ->
  DPass.Pass ->
  Id DPPP.PurchasedPassPayment ->
  Text ->
  (UTCTime, UTCTime) ->
  m ()
checkOverlappingBookingLimit person pass paymentId ownerId window =
  whenJust (mfilter (> 0) pass.timeOverlappingFrfsBookingsLimit) $ \limit -> do
    clashing <- filter (\w -> w.bookingId /= ownerId) <$> overlappingBookedTrips person paymentId window
    when (length clashing >= limit) $ do
      logInfo $
        "FRFSPassOverride: rejecting booking, " <> show (length clashing) <> " overlapping trip(s) already held against limit "
          <> show limit
          <> " paymentId="
          <> paymentId.getId
          <> " window="
          <> show window
          <> " clashingBookingIds="
          <> show (map (.bookingId) clashing)
      throwError (PassOverlappingFRFSBooking paymentId.getId)

recordBookedTrip ::
  (CacheFlow m r, EsqDBFlow m r) =>
  DP.Person ->
  DPass.Pass ->
  Id DPPP.PurchasedPassPayment ->
  Text ->
  (UTCTime, UTCTime) ->
  m ()
recordBookedTrip person pass paymentId ownerId window@(startTime, endTime) =
  whenJust (mfilter (> 0) pass.timeOverlappingFrfsBookingsLimit) $ \_ -> do
    now <- getCurrentTime
    days <- bookingWindowDays person window
    dropWindowsFor paymentId days ownerId
    let entry = BookedTripWindow {bookingId = ownerId, startTime = startTime, endTime = endTime}
        newTtl = max 0 (round (diffUTCTime endTime now)) + overlappingBookingsTtlBuffer
    forM_ days $ \day -> do
      let key = makeOverlappingBookingsKey paymentId day
      existingTtl <- fromInteger <$> Redis.ttl key
      Redis.sAddExp key [entry] (max newTtl existingTtl)
    logInfo $ "FRFSPassOverride: recorded booked trip window ownerId=" <> ownerId <> " paymentId=" <> paymentId.getId <> " window=" <> show window

tripCountTtl :: DPPP.PurchasedPassPayment -> UTCTime -> Int
tripCountTtl payment now =
  let secondsTillEnd = max 0 . round $ diffUTCTime (T.UTCTime (T.addDays 1 payment.endDate) 0) now
   in secondsTillEnd + (7 * 24 * 60 * 60)

seededRemainingTrips :: (MonadFlow m, Redis.HedisFlow m r) => DPPP.PurchasedPassPayment -> Int -> m Int
seededRemainingTrips payment allowance = do
  let key = makeTripCountKey payment.id
  Redis.safeGet key >>= \case
    Just remaining -> pure remaining
    Nothing -> do
      now <- getCurrentTime
      seeded <- Redis.setNxExpire key (tripCountTtl payment now) allowance
      if seeded
        then do
          logInfo $ "FRFSPassOverride: seeded tripCount paymentId=" <> payment.id.getId <> " allowance=" <> show allowance
          pure allowance
        else fromMaybe allowance <$> Redis.safeGet key

refreshTripCountTtl :: (MonadFlow m, Redis.HedisFlow m r) => DPPP.PurchasedPassPayment -> Text -> m ()
refreshTripCountTtl payment key = do
  now <- getCurrentTime
  Redis.expire key (tripCountTtl payment now)

tripMarkerKey :: Text -> Id DFRFSSearch.FRFSSearch -> Text
tripMarkerKey phase searchId = "FRFSPassOverride:" <> phase <> "-" <> searchId.getId

claimTripMarker :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Int -> Id DFRFSSearch.FRFSSearch -> m Bool
claimTripMarker phase ttl searchId =
  Redis.setNxExpire (tripMarkerKey phase searchId) ttl True

clearTripMarker :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Id DFRFSSearch.FRFSSearch -> m ()
clearTripMarker phase searchId = Redis.del (tripMarkerKey phase searchId)

-- | True when a previous trip refund for this search failed and still owes the rider a credit.
--
-- The retry gate for callers on a replay path. A replayed cancel must not simply attempt the refund
-- again: the release marker is TTL-bounded, so its absence is ambiguous -- it means either "never
-- refunded" or "refunded long ago". Only this marker distinguishes the two.
hasUnreleasedDebit :: (MonadFlow m, Redis.HedisFlow m r) => Id DFRFSSearch.FRFSSearch -> m Bool
hasUnreleasedDebit searchId = do
  mbConsumed :: Maybe Bool <- Redis.get (tripMarkerKey "TripConsumed" searchId)
  pure (isJust mbConsumed)

--
--
migrateTripDebitMarker :: (MonadFlow m, Redis.HedisFlow m r) => Id DFRFSSearch.FRFSSearch -> Id DFRFSSearch.FRFSSearch -> m ()
migrateTripDebitMarker fromSearchId toSearchId = do
  debited <- hasUnreleasedDebit fromSearchId
  if not debited
    then logInfo $ "FRFSPassOverride:migrateTripDebitMarker no debit on searchId=" <> fromSearchId.getId <> ", nothing to migrate"
    else do
      void $ claimTripMarker "TripConsumed" passMarkerTtl toSearchId
      clearTripMarker "TripReleased" toSearchId
      clearTripMarker "TripConsumed" fromSearchId
      logInfo $ "FRFSPassOverride:migrateTripDebitMarker moved the trip debit searchId=" <> fromSearchId.getId <> " -> " <> toSearchId.getId

hasReleasedTrip :: (MonadFlow m, Redis.HedisFlow m r) => Id DFRFSSearch.FRFSSearch -> m Bool
hasReleasedTrip searchId = do
  mbReleased :: Maybe Bool <- Redis.get (tripMarkerKey "TripReleased" searchId)
  pure (isJust mbReleased)

hasPendingTripRefund :: (MonadFlow m, Redis.HedisFlow m r) => Id DFRFSSearch.FRFSSearch -> m Bool
hasPendingTripRefund searchId = do
  -- Annotated on the binding, not the expression: the marker's value is never read, so nothing else
  -- pins `a` in Redis.get's `m (Maybe a)`.
  mbPending :: Maybe Bool <- Redis.get (tripMarkerKey "TripRefundPending" searchId)
  pure (isJust mbPending)

-- | Keyed by the booking, like the redemption entry the refund reverses.
pendingPointsRefundKey :: Id DFRFSTicketBooking.FRFSTicketBooking -> Text
pendingPointsRefundKey bookingId = "FRFSPassOverride:PointsRefundPending-" <> bookingId.getId

claimPendingPointsRefund :: (MonadFlow m, Redis.HedisFlow m r) => Id DFRFSTicketBooking.FRFSTicketBooking -> m ()
claimPendingPointsRefund bookingId = void $ Redis.setNxExpire (pendingPointsRefundKey bookingId) passMarkerTtl True

clearPendingPointsRefund :: (MonadFlow m, Redis.HedisFlow m r) => Id DFRFSTicketBooking.FRFSTicketBooking -> m ()
clearPendingPointsRefund bookingId = Redis.del (pendingPointsRefundKey bookingId)

hasPendingPointsRefund :: (MonadFlow m, Redis.HedisFlow m r) => Id DFRFSTicketBooking.FRFSTicketBooking -> m Bool
hasPendingPointsRefund bookingId = do
  mbPending :: Maybe Bool <- Redis.get (pendingPointsRefundKey bookingId)
  pure (isJust mbPending)

-- Long enough to outlive any realistic callback replay -- the previous two minutes did not, so a
-- retried on_confirm arriving later passed the guard again. Bounded rather than permanent, because
-- the marker is keyed by search and a search can legitimately debit again after a release.
--
-- The two markers are a toggle, which is what makes a TTL this long safe: consuming clears
-- TripReleased and releasing clears TripConsumed, so neither can strand the other and block an
-- operation that should be allowed.
passMarkerTtl :: Int
passMarkerTtl = 86400

consumeTripOnce :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DFRFSSearch.FRFSSearch -> DPPP.PurchasedPassPayment -> OverrideBenefit -> Int -> m ConsumeResult
consumeTripOnce searchId payment benefit quantity = do
  firstConsume <- claimTripMarker "TripConsumed" passMarkerTtl searchId
  if not firstConsume
    then do
      logWarning $ "FRFSPassOverride:consumeTripOnce duplicate booking for searchId=" <> searchId.getId <> ", not applying override"
      pure AlreadyConsumed
    else do
      result <- consumeTrip payment benefit quantity
      case result of
        -- Nothing was actually spent (consumeTrip puts an overspend straight back), so the claim
        -- must not stand -- otherwise it would block a later attempt that could have succeeded.
        Exhausted -> clearTripMarker "TripConsumed" searchId
        _ -> clearTripMarker "TripReleased" searchId
      pure result

-- | Spend `quantity` trips -- one per ticket, not one per booking.
--
-- The override discounts every ticket in the booking (passOptionsForQuote applies the benefit to
-- each unit price), so a 3-ticket booking that debited a single trip would be handing out two free
-- fares. maxTicketQuantityPerOverride bounds how many tickets one booking may cover; it does not
-- make them cost one trip between them.
consumeTrip :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> OverrideBenefit -> Int -> m ConsumeResult
consumeTrip payment benefit quantity
  | isUnlimitedBenefit benefit = livePayment payment <&> maybe Exhausted (const Unmetered)
  | otherwise = withTripCountLockOr payment.id spendUnlocked spend
  where
    spendUnlocked = do
      logWarning $ "FRFSPassOverride:consumeTrip trip count lock still held after waiting out its lease, debiting without it paymentId=" <> payment.id.getId
      spend
    spend =
      livePayment payment >>= \case
        Nothing -> do
          logWarning $ "FRFSPassOverride:consumeTrip payment is no longer active, not debiting paymentId=" <> payment.id.getId
          pure Exhausted
        Just current -> spendFrom current
    spendFrom current = do
      let allowance = allowanceFor current benefit
          toSpend = max 1 quantity
      void $ seededRemainingTrips current allowance
      let key = makeTripCountKey payment.id
      firstTry <- decrBySpend key toSpend
      remaining <-
        if firstTry < 0
          then do
            logWarning $ "FRFSPassOverride:consumeTrip key missing or short, reseeding paymentId=" <> payment.id.getId
            void $ seededRemainingTrips current allowance
            decrBySpend key toSpend
          else pure firstTry
      if remaining < 0
        then do
          logWarning $ "FRFSPassOverride:consumeTrip EXHAUSTED paymentId=" <> payment.id.getId <> " needed=" <> show toSpend
          pure Exhausted
        else do
          refreshTripCountTtl current key
          -- Only ever downwards: this write is outside the atomic DECRBY, so two concurrent spends
          -- can land it in the reverse order and leave the mirror above the true count, which a
          -- later reseed would hand back as a free trip. See the query's note.
          QPurchasedPassPayment.updateAvailableTripCountIfLowerById (fromIntegral remaining) payment.id
          pure $ Consumed (fromIntegral remaining)
    -- DECRBY is atomic but will happily go negative, so an overspend is put straight back. Two
    -- riders racing the last trip both see a negative and both restore it; neither is charged.
    decrBySpend key toSpend = do
      remaining <- Redis.decrby Redis.StrictCounter key (fromIntegral toSpend)
      when (remaining < 0) . void $ Redis.incrby Redis.StrictCounter key (fromIntegral toSpend)
      pure remaining

refundTrip :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> OverrideBenefit -> Int -> m ()
refundTrip payment benefit quantity = unless (isUnlimitedBenefit benefit) . withTripCountLock payment.id $ do
  mbCurrent <- QPurchasedPassPayment.findByPrimaryKey payment.id
  case mbCurrent of
    Just current
      | current.status `notElem` [DPurchasedPass.Active, DPurchasedPass.PreBooked] ->
        logInfo $ "FRFSPassOverride:refundTrip payment is " <> show current.status <> ", not crediting the trip back paymentId=" <> payment.id.getId
    _ -> do
      let live = fromMaybe payment mbCurrent
          key = makeTripCountKey payment.id
      -- Clamp to what the pass was SOLD with, not to allowanceFor -- that prefers the live remaining
      -- count, so using it here would clamp every refund straight back to the pre-refund value.
      -- The release guards are per-search, so without a ceiling a second release for a different
      -- search on the same pass leaves the rider holding more trips than the pass ever granted.
      mbCapacity <- tripCapacity payment benefit 0
      void $ seededRemainingTrips live (allowanceFor live benefit)
      credited <- Redis.incrby Redis.StrictCounter key (fromIntegral (max 1 quantity))
      remaining <- case mbCapacity of
        Just capacity
          | credited > fromIntegral capacity -> do
            logWarning $ "FRFSPassOverride:refundTrip credit exceeded the pass capacity, clamping paymentId=" <> payment.id.getId <> " credited=" <> show credited <> " capacity=" <> show capacity
            Redis.set key capacity
            pure (fromIntegral capacity)
        _ -> pure credited
      refreshTripCountTtl live key
      QPurchasedPassPayment.updateAvailableTripCountById (Just (fromIntegral remaining)) payment.id
      logInfo $ "FRFSPassOverride:refundTrip paymentId=" <> payment.id.getId <> " -> " <> show remaining

adjustTrips :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> OverrideBenefitEntry -> Int -> m (Either Text Int)
adjustTrips payment entry delta
  | isUnlimitedBenefit benefit = pure (Left "This pass has unlimited trips")
  | otherwise = do
    let key = makeTripCountKey payment.id
    void $ seededRemainingTrips payment (allowanceFor payment benefit)
    adjusted <- Redis.incrby Redis.StrictCounter key (fromIntegral delta)
    if adjusted < 0
      then do
        void $ Redis.incrby Redis.StrictCounter key (fromIntegral (negate delta))
        pure . Left $ "Only " <> show (adjusted - fromIntegral delta) <> " trips left, cannot remove " <> show (negate delta)
      else do
        let remaining = fromIntegral adjusted
        withTryCatch "FRFSPassOverride:adjustTrips:persist" (refreshTripCountTtl payment key >> QPurchasedPassPayment.updateAvailableTripCountById (Just remaining) payment.id) >>= \case
          Left err -> do
            void $ Redis.incrby Redis.StrictCounter key (fromIntegral (negate delta))
            logError $ "FRFSPassOverride:adjustTrips persisting failed, reverted the Redis count paymentId=" <> payment.id.getId <> " delta=" <> show delta <> " err=" <> show err
            throwM err
          Right () -> do
            logInfo $ "FRFSPassOverride:adjustTrips paymentId=" <> payment.id.getId <> " delta=" <> show delta <> " -> " <> show remaining
            pure (Right remaining)
  where
    benefit = entryBenefit entry

revertTripAdjustment :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> Int -> m ()
revertTripAdjustment payment delta = do
  let key = makeTripCountKey payment.id
  remaining <- Redis.incrby Redis.StrictCounter key (fromIntegral (negate delta))
  QPurchasedPassPayment.updateAvailableTripCountById (Just (fromIntegral remaining)) payment.id
  logWarning $ "FRFSPassOverride:revertTripAdjustment paymentId=" <> payment.id.getId <> " delta=" <> show delta <> " -> " <> show remaining

breakoffTripCountFor :: OverrideBenefit -> Maybe Int
breakoffTripCountFor benefit =
  mfilter (> 0) $ benefit.breakoffTripCount <|> (if isUnlimitedBenefit benefit then Nothing else benefit.maximumTripCount)

settleableAmountFor :: (CacheFlow m r, EsqDBFlow m r) => Maybe Text -> Id DFRFSQuote.FRFSQuote -> HighPrecMoney -> m (Maybe HighPrecMoney)
settleableAmountFor mbEntityId quoteId bookingTotal =
  passForOverrideAppliedEntity mbEntityId >>= \case
    Nothing -> pure Nothing
    Just (payment, pass) ->
      (benefitForPayment payment pass <&> (>>= breakoffTripCountFor)) >>= \case
        Nothing -> pure Nothing
        Just breakoff -> do
          quantity <- max 1 . sum . map (.selectedQuantity) <$> QFRFSQuoteCategory.findAllByQuoteId quoteId
          let perTripShare = payment.amount / fromIntegral breakoff
          pure . Just $ min (fromIntegral quantity * perTripShare) bookingTotal

zeroTrips :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> Maybe OverrideBenefit -> m (Maybe Int)
zeroTrips payment mbBenefit = do
  let key = makeTripCountKey payment.id
  before <- case mbBenefit of
    Just benefit | not (isUnlimitedBenefit benefit) -> Just <$> seededRemainingTrips payment (allowanceFor payment benefit)
    _ -> pure Nothing
  Redis.set key (0 :: Int)
  refreshTripCountTtl payment key
  QPurchasedPassPayment.updateAvailableTripCountById (Just 0) payment.id
  logInfo $ "FRFSPassOverride:zeroTrips paymentId=" <> payment.id.getId <> " before=" <> show before
  pure before

passPaymentEntityType :: Text
passPaymentEntityType = "PurchasedPassPayment"

netTripAdjustment :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> m Int
netTripAdjustment payment =
  sum . mapMaybe (.delta) . filter isAppliedTripAdjust <$> QEntityValueLog.findAllByEntityTypeAndEntityId passPaymentEntityType payment.id.getId
  where
    isAppliedTripAdjust logEntry =
      logEntry.operationType == DEntityValueLog.TripCountAdjust
        && logEntry.status == DEntityValueLog.APPLIED

tripCapacity :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> OverrideBenefit -> Int -> m (Maybe Int)
tripCapacity payment benefit pendingDelta =
  forM benefit.maximumTripCount $ \soldCapacity -> do
    net <- netTripAdjustment payment
    pure . max 0 . min soldCapacity $ soldCapacity + net + pendingDelta

tripCountLockKey :: Id DPPP.PurchasedPassPayment -> Text
tripCountLockKey paymentId = "FRFSPassOverride:TripCountLock-" <> paymentId.getId

tripCountLockTtlSec :: Int
tripCountLockTtlSec = 10

tripCountLockRetries :: Int
tripCountLockRetries = 5

tripCountLockRetryDelayMicros :: Int
tripCountLockRetryDelayMicros = 100000

tripCountLockLeaseRetries :: Int
tripCountLockLeaseRetries = (tripCountLockTtlSec * 1000000) `div` tripCountLockRetryDelayMicros + 10

livePayment :: (CacheFlow m r, EsqDBFlow m r) => DPPP.PurchasedPassPayment -> m (Maybe DPPP.PurchasedPassPayment)
livePayment payment = mfilter isLive <$> QPurchasedPassPayment.findByPrimaryKey payment.id
  where
    isLive current = current.status `elem` [DPurchasedPass.Active, DPurchasedPass.PreBooked]

acquireTripCountLock :: (MonadFlow m, Redis.HedisFlow m r) => Int -> Id DPPP.PurchasedPassPayment -> m Bool
acquireTripCountLock retries paymentId = go retries
  where
    go retriesLeft = do
      acquired <- Redis.tryLockRedis (tripCountLockKey paymentId) tripCountLockTtlSec
      if acquired || retriesLeft <= 0
        then pure acquired
        else threadDelay tripCountLockRetryDelayMicros >> go (retriesLeft - 1)

runHoldingTripCountLock :: (MonadFlow m, Redis.HedisFlow m r) => Id DPPP.PurchasedPassPayment -> m a -> m a
runHoldingTripCountLock paymentId act = do
  result <- withTryCatch "FRFSPassOverride:runHoldingTripCountLock" act
  Redis.unlockRedis (tripCountLockKey paymentId)
  either throwM pure result

withTripCountLockOr :: (MonadFlow m, Redis.HedisFlow m r) => Id DPPP.PurchasedPassPayment -> m a -> m a -> m a
withTripCountLockOr paymentId onContention act = do
  acquired <- acquireTripCountLock tripCountLockLeaseRetries paymentId
  if acquired
    then runHoldingTripCountLock paymentId act
    else onContention

withTripCountLock :: (MonadFlow m, Redis.HedisFlow m r) => Id DPPP.PurchasedPassPayment -> m a -> m a
withTripCountLock paymentId = withTripCountLockOr paymentId contended
  where
    contended = throwError . InternalError $ "Trip count lock still held after waiting out its lease paymentId=" <> paymentId.getId

tryWithTripCountLock :: (MonadFlow m, Redis.HedisFlow m r) => Id DPPP.PurchasedPassPayment -> m a -> m (Maybe a)
tryWithTripCountLock paymentId act = do
  acquired <- acquireTripCountLock tripCountLockRetries paymentId
  if acquired
    then Just <$> runHoldingTripCountLock paymentId act
    else pure Nothing

registerHasPass :: (CacheFlow m r, EsqDBFlow m r) => Id DP.Person -> T.Day -> m ()
registerHasPass personId endDate = do
  now <- getCurrentTime
  let expiry = T.UTCTime (T.addDays 1 endDate) 0
  if expiry <= now
    then
      logInfo $
        "FRFSPassOverride:registerHasPass skipping an expired pass personId=" <> personId.getId
          <> " endDate="
          <> show endDate
    else do
      let key = makeHasPassKey personId
          secondsTillEnd = max 0 . round $ diffUTCTime expiry now
          newTtl = secondsTillEnd + hasPassTtlBuffer
      existingTtl <- fromInteger <$> Redis.ttl key
      Redis.setExp key True (max newTtl existingTtl)
      QPersonExtra.setHasPassTillIfUnset personId endDate
      QPersonExtra.updateHasPassTill personId endDate

makeHasPassKey :: Id DP.Person -> Text
makeHasPassKey personId = "FRFSPassOverride:HasPass-" <> personId.getId

hasPassTtlBuffer :: Int
hasPassTtlBuffer = 7 * 24 * 60 * 60

checkHasPass :: (CacheFlow m r) => DP.Person -> T.Day -> m Bool
checkHasPass person today =
  Redis.safeGet (makeHasPassKey person.id) >>= \case
    Just True -> pure True
    _ -> case person.hasPassTill of
      Just till | till >= today -> do
        reseatHasPass person.id till
        pure True
      _ -> pure False

reseatHasPass :: (CacheFlow m r) => Id DP.Person -> T.Day -> m ()
reseatHasPass personId endDate = do
  now <- getCurrentTime
  let secondsTillEnd = max 0 . round $ diffUTCTime (T.UTCTime (T.addDays 1 endDate) 0) now
  Redis.setExp (makeHasPassKey personId) True (secondsTillEnd + hasPassTtlBuffer)

mkPassOptionAPIEntity :: PassOption -> FRFSTicketServiceAPI.FRFSPassOptionAPIEntity
mkPassOptionAPIEntity passOption =
  FRFSTicketServiceAPI.FRFSPassOptionAPIEntity
    { purchasedPassPaymentId = passOption.purchasedPassPaymentId,
      passId = passOption.passId,
      passName = passOption.passName,
      overriddenUnitPrice = mkPriceAPIEntity passOption.overriddenUnitPrice,
      overriddenTotalPrice = mkPriceAPIEntity passOption.overriddenTotalPrice,
      availableTripCount = passOption.availableTripCount,
      unlimitedTripCount = passOption.unlimitedTripCount,
      maxTicketQuantityPerOverride = passOption.maxTicketQuantityPerOverride
    }

resolvePassOverride ::
  (CacheFlow m r, EsqDBFlow m r) =>
  DIBC.IntegratedBPPConfig ->
  DP.Person ->
  Spec.VehicleCategory ->
  UTCTime ->
  Maybe Spec.ServiceTierType ->
  Price ->
  Price ->
  [(Price, Int)] ->
  ([ApplicablePass] -> m (Maybe LegStops, [ApplicablePass])) ->
  ([Id DPurchasedPass.PurchasedPass] -> m [(Id DPurchasedPass.PurchasedPass, HighPrecMoney)]) ->
  Id DPPP.PurchasedPassPayment ->
  m (Maybe (ApplicablePass, PassOption))
resolvePassOverride integratedBPPConfig person vehicleType tripTime mbServiceTier adultBaseUnitPrice adultUnitPrice priceItems resolveLegStops readPurseBalances paymentId
  | integratedBPPConfig.passOverrideApplicable /= Just True = pure Nothing
  | otherwise = do
    tripDay <- localTripDay person tripTime
    mbPayment <- QPurchasedPassPayment.findByPrimaryKey paymentId
    mbApplicablePass <- case mbPayment of
      Just payment
        | payment.personId == person.id
            && payment.status `elem` [DPurchasedPass.Active, DPurchasedPass.PreBooked] ->
          toCandidate payment >>= \case
            Nothing -> pure Nothing
            Just candidate -> do
              balances <- readPurseBalances (pointsPassIds [candidate])
              pure . listToMaybe $ filterCandidatesForLeg (withPointsBalances balances [candidate]) vehicleType tripDay
      _ -> pure Nothing
    case mbApplicablePass of
      Nothing -> do
        logWarning $ "FRFSPassOverride: pass not applicable paymentId=" <> paymentId.getId
        pure Nothing
      Just applicablePass -> do
        (mbLegStops, stopMatchedPasses) <- resolveLegStops [applicablePass]
        case passOptionsForQuote integratedBPPConfig mbLegStops stopMatchedPasses mbServiceTier adultBaseUnitPrice adultUnitPrice priceItems of
          [] -> do
            logWarning $
              "FRFSPassOverride: no applicable option for pass paymentId="
                <> paymentId.getId
                <> " (tier/quantity/stop pair mismatch, no longer cheaper, or full coverage on an ONDC config) ondcConfig="
                <> show (isOndcConfig integratedBPPConfig)
            pure Nothing
          (passOption : _) -> pure (Just (applicablePass, passOption))

-- | Give back the trips a booking spent. `quantity` must match what it debited -- one per ticket.
refundPassOverrideTrip :: (CacheFlow m r, EsqDBFlow m r) => DFRFSTicketBooking.FRFSTicketBooking -> Id DPPP.PurchasedPassPayment -> Int -> m ()
refundPassOverrideTrip booking paymentId quantity = do
  let searchId = booking.searchId
  mbPayment <- QPurchasedPassPayment.findByPrimaryKey paymentId
  case mbPayment of
    Nothing -> logWarning $ "FRFSPassOverride:refundPassOverrideTrip payment not found paymentId=" <> paymentId.getId
    Just payment -> do
      mbEntry <- maybe (pure Nothing) (\passId -> CQPass.findById passId >>= maybe (pure Nothing) (entryForPayment payment)) payment.passId
      let mbBenefit = entryBenefit <$> mbEntry
      case mbEntry of
        -- A purse is credited back by reversing its ledger entry, which the caller does: this
        -- module has no trip meter to give a point back to, and the markers below exist to make a
        -- trip credit idempotent, a job the ledger's own leg rule already does for a reversal.
        Just entry
          | isJust (entryPoints entry) -> do
            logInfo $ "FRFSPassOverride:refundPassOverrideTrip One Pass booking, the caller reverses the redemption searchId=" <> searchId.getId
            -- The ledger reversal is idempotent on its own, but 'releaseTickets' is a separate stats
            -- counter with no such protection -- a retried cancellation would double-release it.
            firstRelease <- claimTripMarker "TripReleased" passMarkerTtl searchId
            when firstRelease $
              void . withTryCatch "FRFSPassOverride:releaseTickets:points" $ do
                tripDay <- bookingTripDay booking
                FRFSPassTicketStatistics.releaseTickets payment tripDay (FRFSPassTicketStatistics.bookingUsage booking quantity)
        _ -> case mbBenefit of
          Nothing -> logWarning $ "FRFSPassOverride:refundPassOverrideTrip no benefit config, nothing to give back paymentId=" <> paymentId.getId
          Just benefit -> do
            firstRelease <- claimTripMarker "TripReleased" passMarkerTtl searchId
            if firstRelease
              then do
                -- The marker is claimed BEFORE the credit lands, so a throw here would leave it set
                -- and permanently block any retry -- the rider's trip stays consumed for a ride they
                -- cancelled. Release the claim on failure so a later callback can try again. Not
                -- rethrown: every caller only logs, and the marker is what makes the retry safe --
                -- one that races a successful first attempt still credits exactly once.
                withTryCatch "FRFSPassOverride:refundTrip" (refundTrip payment benefit quantity) >>= \case
                  Left err -> do
                    clearTripMarker "TripReleased" searchId
                    -- Records WHY the release marker is absent. Without it a retry cannot tell a
                    -- failed credit from one that succeeded and whose marker has since expired, and
                    -- would credit the pass twice for a single cancellation.
                    void $ claimTripMarker "TripRefundPending" passMarkerTtl searchId
                    logError $ "FRFSPassOverride:refundPassOverrideTrip credit failed, marked pending for retry searchId=" <> searchId.getId <> " err=" <> show err
                  Right () -> do
                    clearTripMarker "TripRefundPending" searchId
                    -- The trip is back on the pass, so the earlier debit no longer holds: clear it, or
                    -- a legitimate re-confirm on this search would be waved through as AlreadyConsumed
                    -- and ride free.
                    clearTripMarker "TripConsumed" searchId
                    void . withTryCatch "FRFSPassOverride:releaseTickets" $ do
                      tripDay <- bookingTripDay booking
                      FRFSPassTicketStatistics.releaseTickets payment tripDay (FRFSPassTicketStatistics.bookingUsage booking quantity)
              else logInfo $ "FRFSPassOverride:refundPassOverrideTrip already released for searchId=" <> searchId.getId

-- | Give a trip back for a failed booking -- but only if it ever spent one.
--
-- The trip is debited once the ticket exists (spendTripForBooking, called from OnConfirm), so a
-- booking that died in CONFIRMING never debited anything and must not be credited. Only CONFIRMED
-- qualifies; widening this to CONFIRMING would hand out a trip the rider never spent.
releasePassOverrideTripOnFailure :: (CacheFlow m r, EsqDBFlow m r) => DFRFSTicketBooking.FRFSTicketBooking -> m ()
releasePassOverrideTripOnFailure booking =
  whenJust booking.overrideAppliedEntityId $ \entityId ->
    if booking.status /= DFRFSTicketBooking.CONFIRMED
      then logInfo $ "FRFSPassOverride: booking never confirmed (status=" <> show booking.status <> "), no trip to give back searchId=" <> booking.searchId.getId
      else do
        debited <- hasUnreleasedDebit booking.searchId
        if not debited
          then logInfo $ "FRFSPassOverride: no unreleased debit on this search, nothing to give back searchId=" <> booking.searchId.getId
          else do
            quantity <- ticketQuantityForBooking booking
            logInfo $ "FRFSPassOverride: releasing " <> show quantity <> " trip(s) for failed booking searchId=" <> booking.searchId.getId <> " paymentId=" <> entityId
            refundPassOverrideTrip booking (Id entityId) quantity
        whenJust booking.startTime $ \startTime -> do
          mbPerson <- QPerson.findById booking.riderId
          whenJust mbPerson $ \person -> releaseBookedTrip person (Id entityId) booking.id.getId startTime

-- | Debit the pass, once, when the booking becomes CONFIRMED.
--
-- The ticket already exists by the time this runs, so it cannot refuse -- and does not need to.
-- Eligibility and trip count are settled earlier, where refusing is still free: the offer side
-- only lists passes with enough trips for the quantity, resolvePassOverride re-checks at booking
-- creation, and validatePassSelections checks trips against leg count for a whole journey.
--
-- Debiting here rather than before the BPP call is what removes the class of bug where a trip was
-- spent for a ticket that never materialised -- a thrown confirm, a pod restart, an abandoned
-- journey -- with nothing left to release it.
data TripDebitResult
  = -- | No pass on this booking, or an unlimited benefit: nothing to spend.
    TripDebitNotRequired
  | -- | A trip was taken now, or had already been taken for this search.
    TripDebited
  | -- | The pass resolved and could not cover this booking -- out of trips, or its term/tier does
    TripPassExhausted
  | -- | The pass did not resolve at all. Ambiguous -- a KV row that failed to read looks exactly
    TripPassUnusable Text
  | -- | A One Pass purse funded this booking, so the reservation taken at confirm must now be
    -- settled. The caller does it rather than this module, which stays free of finance-ledger
    -- constraints so every FRFS path that calls it keeps its current signature.
    PointsRedemptionToSettle (Id DPPP.PurchasedPassPayment) (Id DFRFSTicketBooking.FRFSTicketBooking)
  deriving (Show, Eq)

-- | Which of these bookings their pass can no longer cover, judged TOGETHER.
--
-- Two things a per-booking check gets wrong. Legs on one order can share a pass term, so each one
-- measured on its own against the same remaining count both pass, and the second then fails its
-- debit. And filterCandidatesForLeg only asks that a trip exists, while the debit takes one per
-- TICKET -- a two-ticket leg against a one-trip pass passes the individual check and is refused at
-- on_confirm. So group by term, sum the tickets, and compare that against what the term holds.
--
-- Ambiguity answers "coverable", as everywhere else: a read that failed must never refuse a booking
-- the rider has already paid for.
passLegsNotCoverable ::
  (CacheFlow m r, EsqDBFlow m r) =>
  DP.Person ->
  [DFRFSTicketBooking.FRFSTicketBooking] ->
  m [Id DFRFSTicketBooking.FRFSTicketBooking]
passLegsNotCoverable person bookings = do
  let passLegs =
        [ (entityId, booking)
          | booking <- bookings,
            isNothing booking.parentBookingId,
            Just entityId <- [booking.overrideAppliedEntityId]
        ]
      termIds = nubBy (==) (map fst passLegs)
  fmap concat . forM termIds $ \entityId -> do
    let legs = [booking | (e, booking) <- passLegs, e == entityId]
    mbPayment <- QPurchasedPassPayment.findByPrimaryKey (Id entityId)
    let riders = nubBy (==) (map (.riderId) legs)
    case mbPayment of
      -- A row that did not come back is genuinely ambiguous -- a failed read looks exactly like a
      -- missing term -- so leave it to on_confirm rather than refuse a booking the rider has paid
      -- for. The two cases below are not ambiguous: the read succeeded and the answer was no.
      Nothing -> pure []
      Just payment
        | any (/= payment.personId) riders -> do
          logError $ "FRFSPassOverride:passLegsNotCoverable term does not belong to this rider paymentId=" <> entityId
          pure (map (.id) legs)
        | payment.status `notElem` [DPurchasedPass.Active, DPurchasedPass.PreBooked] -> do
          logError $ "FRFSPassOverride:passLegsNotCoverable term is " <> show payment.status <> ", not usable paymentId=" <> entityId
          pure (map (.id) legs)
        | otherwise -> do
          mbCandidate <- toCandidate payment
          case mbCandidate of
            -- Did not resolve at all: ambiguous, leave it to on_confirm.
            Nothing -> pure []
            Just candidate -> do
              -- Applicability is per leg (vehicle type and the term's date window); capacity is shared.
              perLeg <-
                forM legs $ \booking -> do
                  tripDay <- localTripDay person (fromMaybe booking.createdAt booking.startTime)
                  let applicable = not (null (filterCandidatesForLeg [candidate] booking.vehicleType tripDay))
                  quantity <- ticketQuantityForBooking booking
                  pure (booking, applicable, quantity)
              let inapplicable = [booking.id | (booking, applicable, _) <- perLeg, not applicable]
                  neededByApplicable = sum [quantity | (_, applicable, quantity) <- perLeg, applicable]
                  shortOfCapacity = case candidate.availableTripCount of
                    Nothing -> False -- unlimited benefit
                    Just remaining -> remaining < neededByApplicable
              when shortOfCapacity $
                logError $
                  "FRFSPassOverride:passLegsNotCoverable term holds " <> show candidate.availableTripCount
                    <> " trip(s) but this order needs "
                    <> show neededByApplicable
                    <> " paymentId="
                    <> entityId
              unless (null inapplicable) $
                logError $ "FRFSPassOverride:passLegsNotCoverable leg(s) no longer applicable to this term paymentId=" <> entityId <> " legs=" <> show (map (.getId) inapplicable)
              pure $ if shortOfCapacity then map (.id) legs else inapplicable

spendTripForBooking :: (CacheFlow m r, EsqDBFlow m r) => DP.Person -> DFRFSTicketBooking.FRFSTicketBooking -> m TripDebitResult
spendTripForBooking person booking = case booking.overrideAppliedEntityId of
  Nothing -> pure TripDebitNotRequired
  Just entityId -> do
    mbPayment <- QPurchasedPassPayment.findByPrimaryKey (Id entityId)
    tripDay <- localTripDay person (fromMaybe booking.createdAt booking.startTime)
    let mbOwnedPayment = do
          payment <- mbPayment
          guard (payment.personId == booking.riderId)
          guard (payment.status `elem` [DPurchasedPass.Active, DPurchasedPass.PreBooked])
          pure payment
    case mbOwnedPayment of
      Nothing -> do
        logError $ "FRFSPassOverride:spendTripForBooking ticket issued but pass is missing or not the rider's, NOT debited paymentId=" <> entityId <> " bookingId=" <> booking.id.getId
        pure $ TripPassUnusable "pass missing or not the rider's"
      Just payment ->
        toApplicablePass booking.vehicleType tripDay payment >>= \case
          Nothing -> do
            toCandidate payment >>= \case
              Nothing -> do
                logError $ "FRFSPassOverride:spendTripForBooking pass did not resolve, NOT debited paymentId=" <> entityId <> " bookingId=" <> booking.id.getId
                pure $ TripPassUnusable "pass did not resolve"
              Just candidate -> do
                let why
                      | maybe False (<= 0) candidate.availableTripCount = "no trips left"
                      | candidate.payment.endDate < tripDay = "term ended"
                      | candidate.payment.startDate > tripDay = "term has not started"
                      | otherwise = "pass is for " <> show candidate.pass.vehicleType <> ", booking is " <> show booking.vehicleType
                logError $ "FRFSPassOverride:spendTripForBooking pass cannot cover this booking (" <> why <> "), NOT debited paymentId=" <> entityId <> " bookingId=" <> booking.id.getId
                pure TripPassExhausted
          Just applicable | isPointsPass applicable -> do
            -- No trip meter on a purse: the points were reserved at confirm and the balance moves
            -- when the caller settles that reservation.
            void . withTryCatch "FRFSPassOverride:recordTickets:points" $ do
              quantity <- ticketQuantityForBooking booking
              bookingDay <- bookingTripDay booking
              FRFSPassTicketStatistics.recordTickets applicable.purchasedPassPayment bookingDay (FRFSPassTicketStatistics.bookingUsage booking quantity)
            pure $ PointsRedemptionToSettle applicable.purchasedPassPayment.id booking.id
          Just applicable -> do
            quantity <- ticketQuantityForBooking booking
            consumeTripOnce booking.searchId applicable.purchasedPassPayment applicable.benefit quantity >>= \case
              Exhausted -> do
                logError $ "FRFSPassOverride:spendTripForBooking ticket issued on an exhausted pass paymentId=" <> entityId <> " needed=" <> show quantity
                pure TripPassExhausted
              AlreadyConsumed -> do
                logInfo $ "FRFSPassOverride:spendTripForBooking already debited for searchId=" <> booking.searchId.getId
                pure TripDebited
              _ -> do
                void . withTryCatch "FRFSPassOverride:recordTickets" $ do
                  bookingDay <- bookingTripDay booking
                  FRFSPassTicketStatistics.recordTickets applicable.purchasedPassPayment bookingDay (FRFSPassTicketStatistics.bookingUsage booking quantity)
                pure TripDebited

-- | Tickets this booking covers, and therefore trips it costs.
ticketQuantityForBooking :: (CacheFlow m r, EsqDBFlow m r) => DFRFSTicketBooking.FRFSTicketBooking -> m Int
ticketQuantityForBooking booking = do
  quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId booking.quoteId
  pure . max 1 . sum $ map (.selectedQuantity) quoteCategories
