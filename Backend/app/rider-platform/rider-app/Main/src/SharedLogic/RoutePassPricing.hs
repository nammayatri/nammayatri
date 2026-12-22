module SharedLogic.RoutePassPricing
  ( PassPurchaseSelection (..),
    RoutePassTerm (..),
    RoutePassFlow,
    resolveRoutePassTerm,
    resolveValidityDays,
    normaliseStopCode,
    stopNameForError,
  )
where

import qualified BecknV2.FRFS.Enums as Spec
import BecknV2.FRFS.Utils (frfsVehicleCategoryToBecknVehicleCategory)
import Control.Applicative ((<|>))
import Domain.Types.FRFSQuoteCategoryType (FRFSQuoteCategoryType (ADULT))
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Pass as DPass
import Domain.Types.PassOverrideConfig
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Route as DRoute
import qualified Domain.Types.Station as DStation
import qualified ExternalBPP.ExternalAPI.CallAPI as CallAPI
import qualified ExternalBPP.Flow.Fare as FlowFare
import Kernel.External.MasterCloudForward (HasMasterCloudForwarder)
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error (GenericError (..))
import Kernel.Utils.Common
import SharedLogic.FRFSUtils (stageFareBetweenStops, stationCodeForMatching)
import qualified SharedLogic.FRFSUtils as Fields
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import Tools.Error (PassError (..))
import qualified Tools.Metrics.BAPMetrics as Metrics

type RoutePassFlow m r c =
  ( MonadFlow m,
    CoreMetrics m,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    ServiceFlow m r,
    Metrics.HasBAPMetrics m r,
    HasShortDurationRetryCfg r c,
    HasMasterCloudForwarder r
  )

data PassPurchaseSelection = PassPurchaseSelection
  { sourceStopCode :: Maybe Text,
    destinationStopCode :: Maybe Text,
    tripCount :: Maybe Int,
    validityDays :: Maybe Int,
    roundTrip :: Maybe Bool,
    -- | One Pass only: the amount to top up the purse by, chosen from the pass's configured tiers.
    topUpAmount :: Maybe HighPrecMoney
  }
  deriving (Generic, Show)

data RoutePassTerm = RoutePassTerm
  { sourceStopCode :: Text,
    destinationStopCode :: Text,
    tripCount :: Int,
    unlimitedTripCount :: Bool,
    validityDays :: Maybe Int,
    serviceTier :: Spec.ServiceTierType,
    referenceFare :: HighPrecMoney,
    perTripAmount :: HighPrecMoney,
    amount :: HighPrecMoney,
    originalAmount :: HighPrecMoney,
    overrideConfig :: OverrideBenefitConfig
  }
  deriving (Generic, Show)

resolveRoutePassTerm ::
  RoutePassFlow m r c =>
  DP.Person ->
  DPass.Pass ->
  PassTicketBenefitConfig ->
  PassPurchaseSelection ->
  m RoutePassTerm
resolveRoutePassTerm person pass config selection = do
  sourceStopCode <- selection.sourceStopCode & fromMaybeM (InvalidRequest "sourceStopCode is required for this pass")
  destinationStopCode <- selection.destinationStopCode & fromMaybeM (InvalidRequest "destinationStopCode is required for this pass")
  when (sourceStopCode == destinationStopCode) $
    throwError (InvalidRequest "sourceStopCode and destinationStopCode must be different")
  when (selection.roundTrip == Just True && config.pricing.allowRoundTripPurchase /= Just True) $
    throwError (InvalidRequest "This pass does not offer round trips")
  tripCount <- resolveTripCount config selection.tripCount
  let unlimited = config.benefit.unlimitedTripCount == Just True
  validityDays <- resolveValidityDays pass selection.validityDays
  integratedBPPConfig <- SIBC.findIntegratedBPPConfig Nothing pass.merchantOperatingCityId (frfsVehicleCategoryToBecknVehicleCategory pass.vehicleType) DIBC.MULTIMODAL
  void $ normaliseStopCode integratedBPPConfig sourceStopCode
  void $ normaliseStopCode integratedBPPConfig destinationStopCode
  -- GIMS doesn't model service tiers for METRO at all, so the tier-coverage check is meaningless there.
  unless (pass.vehicleType == Spec.METRO) $
    ensureRouteServesApplicableTier integratedBPPConfig pass sourceStopCode destinationStopCode
  let serviceTier = config.pricing.primaryServiceTier
  outboundFare <- passReferenceFare person pass integratedBPPConfig serviceTier sourceStopCode destinationStopCode
  referenceFare <-
    if selection.roundTrip == Just True
      then do
        returnFare <-
          try @_ @PassError (passReferenceFare person pass integratedBPPConfig serviceTier destinationStopCode sourceStopCode) >>= \case
            Right fare -> pure fare
            -- Outbound (sourceStopCode -> destinationStopCode) already succeeded above; say which direction failed.
            Left (PassUnserviceableBetweenRequestedStops _ _) -> do
              sourceStopName <- stopNameForError integratedBPPConfig sourceStopCode
              destinationStopName <- stopNameForError integratedBPPConfig destinationStopCode
              throwError (PassRoundTripUnserviceable sourceStopName destinationStopName)
            Left e -> throwError e
        pure (max outboundFare returnFare)
      else pure outboundFare
  let perTripAmount = roundToUnits (max 0 (referenceFare - pricingSaving config.pricing referenceFare))
  when (perTripAmount <= 0) $ do
    sourceStopName <- stopNameForError integratedBPPConfig sourceStopCode
    destinationStopName <- stopNameForError integratedBPPConfig destinationStopCode
    throwError (PassUnserviceableBetweenRequestedStops sourceStopName destinationStopName)
  let soldBenefit =
        OverrideBenefit
          { percentageSaving = config.benefit.percentageSaving,
            fixedSaving = config.benefit.fixedSaving,
            unlimitedTripCount = config.benefit.unlimitedTripCount,
            maximumTripCount = if unlimited then Nothing else Just tripCount,
            breakoffTripCount = if unlimited then config.benefit.breakoffTripCount <|> config.pricing.unlimitedPricedTripCount else Just tripCount,
            maxTicketQuantityPerOverride = config.benefit.maxTicketQuantityPerOverride,
            enforceStopPair = config.benefit.enforceStopPair,
            allowRoundTrip = Just (selection.roundTrip == Just True),
            allowCheaperStopPairs = config.benefit.allowCheaperStopPairs
          }
  pure
    RoutePassTerm
      { sourceStopCode,
        destinationStopCode,
        tripCount,
        unlimitedTripCount = unlimited,
        validityDays,
        serviceTier,
        referenceFare,
        perTripAmount,
        amount = perTripAmount * fromIntegral tripCount,
        originalAmount = referenceFare * fromIntegral tripCount,
        overrideConfig = OverrideBenefitConfig [PassTicketBenefit PassTicketBenefitConfig {pricing = config.pricing, benefit = soldBenefit}]
      }

resolveTripCount :: MonadFlow m => PassTicketBenefitConfig -> Maybe Int -> m Int
resolveTripCount config mbRequested
  | config.benefit.unlimitedTripCount == Just True =
    config.pricing.unlimitedPricedTripCount & fromMaybeM (InvalidRequest "This pass has no priced trip count configured")
  | config.pricing.variableTripCount == Just True = do
    tripCount <- (mbRequested <|> config.benefit.maximumTripCount) & fromMaybeM (InvalidRequest "tripCount is required for this pass")
    let maxTrips = config.pricing.maximumPurchaseableTripCount
    unless (tripCount >= 1 && tripCount <= maxTrips) $
      throwError (InvalidRequest $ "tripCount must be between 1 and " <> show maxTrips)
    pure tripCount
  | otherwise = do
    fixedTripCount <- config.benefit.maximumTripCount & fromMaybeM (InvalidRequest "This pass has no trip count configured")
    whenJust mbRequested $ \requested ->
      when (requested /= fixedTripCount) $
        throwError (InvalidRequest $ "This pass has a fixed trip count of " <> show fixedTripCount)
    pure fixedTripCount

resolveValidityDays :: MonadFlow m => DPass.Pass -> Maybe Int -> m (Maybe Int)
resolveValidityDays pass mbRequested
  | pass.dynamicDayCount == Just True = case mbRequested of
    Nothing -> pure pass.maxValidDays
    Just days -> do
      maxDays <- pass.maxValidDays & fromMaybeM (InvalidRequest "This pass has no maximum validity configured")
      unless (days >= 1 && days <= maxDays) $
        throwError (InvalidRequest $ "validityDays must be between 1 and " <> show maxDays)
      pure (Just days)
  | otherwise = case mbRequested of
    Just days
      | Just days /= pass.maxValidDays ->
        throwError (InvalidRequest "This pass has a fixed validity")
    _ -> pure pass.maxValidDays

pricingSaving :: PassPricingConfig -> HighPrecMoney -> HighPrecMoney
pricingSaving pricing fare
  | Just percentage <- pricing.percentageSaving,
    percentage.enabled == Just True =
    fare * percentage.applicableValue / 100
  | Just fixed <- pricing.fixedSaving,
    fixed.enabled == Just True =
    fixed.applicableValue
  | otherwise = 0

passReferenceFare ::
  RoutePassFlow m r c =>
  DP.Person ->
  DPass.Pass ->
  DIBC.IntegratedBPPConfig ->
  Spec.ServiceTierType ->
  Text ->
  Text ->
  m HighPrecMoney
passReferenceFare person pass integratedBPPConfig serviceTier sourceStopCode destinationStopCode = do
  mbAmount <- case pass.vehicleType of
    Spec.BUS -> fmap (.amount) <$> stageFareBetweenStops integratedBPPConfig Spec.BUS serviceTier pass.merchantOperatingCityId sourceStopCode destinationStopCode
    _ -> do
      let fareRoute =
            CallAPI.FareRoute
              { segments = CallAPI.BasicRouteDetail {routeCode = "", startStopCode = sourceStopCode, endStopCode = destinationStopCode, color = Nothing} :| [],
                mbProviderRouteId = Nothing
              }
      (_, fares) <- FlowFare.getFares person.id pass.merchantId pass.merchantOperatingCityId integratedBPPConfig fareRoute pass.vehicleType (Just serviceTier) Nothing [] [] False True
      let onTier = filter ((== serviceTier) . (.vehicleServiceTier.serviceTierType)) fares
          adultPrice fare = (.price.amount) <$> find ((== ADULT) . (.category)) fare.categories
      pure $ listToMaybe (mapMaybe adultPrice onTier)
  case mbAmount of
    Just amount -> pure amount
    Nothing -> do
      sourceStopName <- stopNameForError integratedBPPConfig sourceStopCode
      destinationStopName <- stopNameForError integratedBPPConfig destinationStopCode
      throwError (PassUnserviceableBetweenRequestedStops sourceStopName destinationStopName)

-- | Any pass can be restricted to specific service tiers (DPass.applicableVehicleServiceTiers,
-- the same field instant-book/journey-leg matching already gates on); an empty list means
-- unrestricted. A tier-restricted pass is only purchasable between stops where some route
-- actually runs one of its tiers. Callers must skip this for METRO: GIMS never populates
-- Route.serviceTierType/applicableServiceTypes there, so it would always reject.
ensureRouteServesApplicableTier ::
  RoutePassFlow m r c =>
  DIBC.IntegratedBPPConfig ->
  DPass.Pass ->
  Text ->
  Text ->
  m ()
ensureRouteServesApplicableTier integratedBPPConfig pass sourceStopCode destinationStopCode =
  unless (null pass.applicableVehicleServiceTiers) $ do
    routesInfo <- Fields.getPossibleRoutesBetweenTwoStops sourceStopCode destinationStopCode integratedBPPConfig
    let routeTiers (route :: DRoute.Route) = fromMaybe (maybeToList route.serviceTierType) route.applicableServiceTypes
        servesApplicableTier = any (\routeInfo -> any (`elem` pass.applicableVehicleServiceTiers) (routeTiers routeInfo.route)) routesInfo
    unless servesApplicableTier $ do
      sourceStopName <- stopNameForError integratedBPPConfig sourceStopCode
      destinationStopName <- stopNameForError integratedBPPConfig destinationStopCode
      throwError (PassUnserviceableBetweenRequestedStops sourceStopName destinationStopName)

normaliseStopCode ::
  (MonadFlow m, CoreMetrics m, CacheFlow m r, EsqDBFlow m r, HasShortDurationRetryCfg r c) =>
  DIBC.IntegratedBPPConfig ->
  Text ->
  m Text
normaliseStopCode integratedBPPConfig stopCode =
  stationCodeForMatching integratedBPPConfig stopCode >>= fromMaybeM (InvalidRequest $ "Unknown stop: " <> stopCode)

stopNameForError ::
  (MonadFlow m, CoreMetrics m, CacheFlow m r, EsqDBFlow m r, HasShortDurationRetryCfg r c) =>
  DIBC.IntegratedBPPConfig ->
  Text ->
  m Text
stopNameForError integratedBPPConfig stopCode =
  -- Best-effort: a station lookup failure here must not mask the PassUnserviceableBetweenRequestedStops this is building a message for.
  withTryCatch "stopNameForError" (OTPRest.getStationByGtfsIdAndStopCode stopCode integratedBPPConfig) >>= \case
    Right (mbStation :: Maybe DStation.Station) -> pure $ maybe stopCode (.name) mbStation
    Left _ -> pure stopCode
