module Domain.Action.UI.FareCalculator where

import qualified API.Types.UI.FareCalculator
import Control.Monad.Extra (mapMaybeM)
import qualified Data.Geohash as Geohash
import Data.List (nub)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Domain.Action.Beckn.Search as DBS
import qualified Domain.Types as DTC
import qualified Domain.Types as DVST
import qualified Domain.Types.Estimate
import qualified Domain.Types.FarePolicy as DFP
import Domain.Types.Merchant
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (id, map)
import qualified Kernel.External.Maps.Types
import qualified Kernel.External.Maps.Utils as Utils
import Kernel.Prelude hiding (concatMap)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.FareAdjustment as SFA
import qualified SharedLogic.FarePolicy as FP
import SharedLogic.Merchant (withCityCurrencyRounding)
import Storage.Beam.Toll ()
import qualified Storage.CachedQueries.FareAdjustment as CQFA
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMM
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Merchant as QM
import qualified Toll.SharedLogic.TollsDetector as TD
import Tools.DynamicLogic (getAppDynamicLogic)
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Maps as Maps

getCalculateFare ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Int ->
    Kernel.External.Maps.Types.LatLong ->
    Kernel.External.Maps.Types.LatLong ->
    Environment.Flow API.Types.UI.FareCalculator.FareResponse
  )
getCalculateFare (_, merchantId, merchanOperatingCityId) distanceWeightage dropLatLong pickupLatlong = withCityCurrencyRounding merchanOperatingCityId $ do
  (_, mbDistance, mbDuration, mbRoute, _) <- calculateDistanceAndRoutes merchantId merchanOperatingCityId distanceWeightage [pickupLatlong, dropLatLong] -----------------if you want congestionCharges to be considered then pass geohash imstead of nothing
  -- the driver app's own fare calculator prices as it always has: no spikes, no pricing-logic version, no ATC
  calculateFareUtil merchantId merchanOperatingCityId (Just dropLatLong) pickupLatlong mbDistance mbDuration mbRoute (DTC.OneWay DTC.OneWayOnDemandDynamicOffer) Nothing [] Nothing noSearchlessInputs

data CalculateFareReq = CalculateFareReq
  { dropLatLong :: Maybe Kernel.External.Maps.Types.LatLong,
    pickupLatLong :: Kernel.External.Maps.Types.LatLong,
    mbDistance :: Maybe Meters,
    mbDuration :: Maybe Seconds,
    mbTripCategory :: Maybe DTC.TripCategory,
    -- | Price this trip the way a search would right now: live spikes, the search's
    -- pricing-logic version (congestion), and tolls and ATC on the route, which is looked
    -- up (one maps call) even when distance and duration are sent. Absent or false: priced
    -- exactly as before this option existed, so callers that don't send it see no change.
    mbPriceLikeSearch :: Maybe Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

calculateFare :: Id Merchant -> Context.City -> Maybe Text -> CalculateFareReq -> Environment.Flow API.Types.UI.FareCalculator.FareResponse
calculateFare merchantId merchantCity apiKey CalculateFareReq {..} = do
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  merchantOperatingCity <- CQMM.findByMerchantIdAndCity merchantId merchantCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show merchantCity)
  runFareCalculation merchant merchantOperatingCity pickupLatLong dropLatLong mbDistance mbDuration mbTripCategory (priceLikeSearchAsked mbPriceLikeSearch)

-- | Shared fare-calculation entry point: resolves cross-city / inter-city candidate trip categories
-- from the pickup/drop pair and invokes 'calculateFareUtil' per category, concatenating the estimates.
-- Keeps the UI, internal and dashboard variants in sync on the augmentation + state-entry-permit logic.
runFareCalculation ::
  DM.Merchant ->
  DMOC.MerchantOperatingCity ->
  Kernel.External.Maps.Types.LatLong ->
  Maybe Kernel.External.Maps.Types.LatLong ->
  Maybe Meters ->
  Maybe Seconds ->
  Maybe DTC.TripCategory ->
  -- | price like a search (see 'mbPriceLikeSearch'); False: exactly as before
  Bool ->
  Environment.Flow API.Types.UI.FareCalculator.FareResponse
runFareCalculation merchant merchantOperatingCity pickupLatLong mbDropLatLong mbDistance mbDuration mbTripCategory priceLikeSearch = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCity.id.getId)
  -- When the route is looked up, see 'routeLookup': a drop with distance or duration
  -- missing needs it (as before), and pricing like a search also wants it when both were
  -- sent, for tolls and the traffic-free duration ATC is charged against. The merchant's
  -- maps provider (MerchantServiceUsageConfig picks OSRM vs Google) answers; distance and
  -- duration the caller sent still win over the route's ('withFetchedRoute').
  let fetchRoute dropLL = do
        let distanceWeightage = fromMaybe 20 transporterConfig.distanceWeightage
        (_, d, t, r, _) <- calculateDistanceAndRoutes merchant.id merchantOperatingCity.id distanceWeightage [pickupLatLong, dropLL]
        pure (d, t, r)
  mbFetched <- case (mbDropLatLong, routeLookup (isJust mbDropLatLong) mbDistance mbDuration priceLikeSearch) of
    (Just dropLL, RouteLookupRequired) -> Just <$> fetchRoute dropLL
    (Just dropLL, RouteLookupBestEffort) ->
      -- best effort: a failed lookup only costs tolls and ATC, so price without the route
      withTryCatch "runFareCalculation:getRoutes" (fetchRoute dropLL) >>= \case
        Right fetched -> pure (Just fetched)
        Left err -> do
          logWarning $ "fare calculation: route lookup failed, pricing without tolls or ATC: " <> show err
          pure Nothing
    _ -> pure Nothing
  let (mbDistance', mbDuration', mbRoute) = withFetchedRoute mbDistance mbDuration mbFetched
  -- once per request: every trip category below is priced on the same version and spikes.
  -- Not asked: no spikes, no pricing-logic version, no ATC, as before.
  inputs <-
    if priceLikeSearch
      then resolveSearchlessInputs merchantOperatingCity.id transporterConfig.timeDiffFromUtc mbDuration' mbRoute
      else pure noSearchlessInputs
  DBS.NearestOperatingAndSourceCity {sourceCity} <- DBS.getNearestOperatingAndSourceCity merchant pickupLatLong
  (isInterCity, isCrossCity, destinationTravelCityName, mbInterStateDestination) <- DBS.checkForIntercityOrCrossCity transporterConfig mbDropLatLong [] Nothing sourceCity merchant
  let candidateCategories = candidateTripCategories mbTripCategory isInterCity isCrossCity destinationTravelCityName
  responses <- mapM (\tc -> calculateFareUtil merchant.id merchantOperatingCity.id mbDropLatLong pickupLatLong mbDistance' mbDuration' mbRoute tc Nothing [] mbInterStateDestination inputs) candidateCategories
  pure $ API.Types.UI.FareCalculator.FareResponse {estimatedFares = [est | r <- responses, est <- r.estimatedFares]}

-- | Mirrors the OneWay-preference, non-scheduled branch of Search.getTripCategories:
-- cross-city / inter-city drops expand to all three sub-variants; local drops to
-- RideOtp + OnDemandDynamicOffer. A caller-supplied tripCategory short-circuits.
candidateTripCategories :: Maybe DTC.TripCategory -> Bool -> Bool -> Maybe Text -> [DTC.TripCategory]
candidateTripCategories mbTripCategory isInterCity isCrossCity destinationTravelCityName = case mbTripCategory of
  Just tc -> [tc]
  Nothing ->
    nub $
      if isInterCity
        then
          if isCrossCity
            then
              [ DTC.CrossCity DTC.OneWayOnDemandStaticOffer destinationTravelCityName,
                DTC.CrossCity DTC.OneWayRideOtp destinationTravelCityName,
                DTC.CrossCity DTC.OneWayOnDemandDynamicOffer destinationTravelCityName
              ]
            else
              [ DTC.InterCity DTC.OneWayOnDemandStaticOffer destinationTravelCityName,
                DTC.InterCity DTC.OneWayRideOtp destinationTravelCityName,
                DTC.InterCity DTC.OneWayOnDemandDynamicOffer destinationTravelCityName
              ]
        else [DTC.OneWay DTC.OneWayRideOtp, DTC.OneWay DTC.OneWayOnDemandDynamicOffer]

-- | Whether calculateFare looks the route up.
data RouteLookup
  = -- | no drop, or both distance and duration sent without asking to price like a search: no maps call
    NoRouteLookup
  | -- | both sent and asked to price like a search: a failed lookup only costs tolls and ATC
    RouteLookupBestEffort
  | -- | distance or duration missing: the route supplies them, so a failed lookup fails the call (as before)
    RouteLookupRequired
  deriving (Eq, Show)

routeLookup :: Bool -> Maybe Meters -> Maybe Seconds -> Bool -> RouteLookup
routeLookup hasDrop mbDistance mbDuration priceLikeSearch
  | not hasDrop = NoRouteLookup
  | isJust mbDistance && isJust mbDuration = if priceLikeSearch then RouteLookupBestEffort else NoRouteLookup
  | otherwise = RouteLookupRequired

-- | What a real search knows that pricing without one has to be told. Resolved once per
-- request ('resolveSearchlessInputs') and shared by every trip category priced in it.
-- | Distance and duration the caller sent win over the route's; the route itself only
-- when it was fetched.
withFetchedRoute :: Maybe Meters -> Maybe Seconds -> Maybe (Maybe Meters, Maybe Seconds, Maybe route) -> (Maybe Meters, Maybe Seconds, Maybe route)
withFetchedRoute mbDistance mbDuration = \case
  Just (d, t, r) -> (mbDistance <|> d, mbDuration <|> t, r)
  Nothing -> (mbDistance, mbDuration, Nothing)

-- | Search's rule for tolls that bar vehicles (Search.selectFarePolicy): autos (incl.
-- Auto Plus) and bikes are dropped when a toll on the route says they are not allowed.
searchTollRouteAllows :: Maybe Bool -> Maybe Bool -> DVST.ServiceTierType -> Bool
searchTollRouteAllows mbIsAutoRickshawAllowed mbIsTwoWheelerAllowed = \case
  DVST.AUTO_RICKSHAW -> fromMaybe True mbIsAutoRickshawAllowed
  DVST.AUTO_PLUS -> fromMaybe True mbIsAutoRickshawAllowed
  DVST.BIKE -> fromMaybe True mbIsTwoWheelerAllowed
  _ -> True

-- | Absent and false both mean priced exactly as before 'mbPriceLikeSearch' existed.
priceLikeSearchAsked :: Maybe Bool -> Bool
priceLikeSearchAsked = (== Just True)

data SearchlessInputs = SearchlessInputs
  { -- | traffic-free duration of the route, so ATC (TrafficDelayDuration per-min sections) charges the delay
    mbStaticDuration :: Maybe Seconds,
    -- | the city's dynamic-pricing logic version (DYNAMIC_PRICING_UNIFIED), selected the way a
    -- search selects it: one toss, here once per request (there is no transaction to keep it
    -- sticky to). Nothing: the dynamic-pricing JSON logic is skipped and the fare policy's own
    -- static congestion charge applies.
    mbPricingLogicVersion :: Maybe Int,
    -- | the spikes live now, as a new search would apply them (experiments stay control).
    -- Nothing: no adjustments.
    mbSpikePins :: Maybe [SFA.PinnedFareAdjustment],
    -- | drop the tiers a toll on the route bars, as a search does ('searchTollRouteAllows').
    -- False: the old check, which lets every tier through.
    searchTollRule :: Bool
  }

-- | For recomputing a ride's fare (meter rides, price breakup): no traffic-free duration,
-- no pricing-logic version (static congestion charge), no spikes.
noSearchlessInputs :: SearchlessInputs
noSearchlessInputs = SearchlessInputs {mbStaticDuration = Nothing, mbPricingLogicVersion = Nothing, mbSpikePins = Nothing, searchTollRule = False}

-- | Writes no search, estimate or pin. The spikes come from the city's active-adjustment
-- cache, the same read a search makes: on a cache miss that read also marks spikes whose
-- window has ended EXPIRED (idempotent housekeeping, prices unchanged).
resolveSearchlessInputs :: Id DMOC.MerchantOperatingCity -> Seconds -> Maybe Seconds -> Maybe Utils.RouteInfo -> Environment.Flow SearchlessInputs
resolveSearchlessInputs merchantOpCityId timeDiffFromUtc mbDuration mbRoute = do
  now <- getCurrentTime
  spikePins <- SFA.liveSpikePins now <$> CQFA.findActiveByMerchantOperatingCityId merchantOpCityId
  localTime <- getLocalCurrentTime timeDiffFromUtc
  (_, mbVersion) <- getAppDynamicLogic (cast merchantOpCityId) LYT.DYNAMIC_PRICING_UNIFIED localTime Nothing Nothing
  pure
    SearchlessInputs
      { mbStaticDuration = trafficFreeDuration mbDuration ((.duration) =<< mbRoute) ((.staticDuration) =<< mbRoute),
        mbPricingLogicVersion = mbVersion,
        mbSpikePins = Just spikePins,
        searchTollRule = True
      }

-- | The traffic-free duration to price ATC on. ATC charges @estimated - static@, so this
-- carries the route's own traffic delay over to the duration actually priced: the
-- caller's when they sent one, else the route's (then it is just the route's static).
trafficFreeDuration :: Maybe Seconds -> Maybe Seconds -> Maybe Seconds -> Maybe Seconds
trafficFreeDuration mbEstimated mbRouteDuration mbRouteStatic = do
  Seconds estimated <- mbEstimated
  Seconds routeDuration <- mbRouteDuration
  Seconds routeStatic <- mbRouteStatic
  pure . Seconds $ max 0 (estimated - max 0 (routeDuration - routeStatic))

calculateFareUtil ::
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Maybe Kernel.External.Maps.Types.LatLong ->
  Kernel.External.Maps.Types.LatLong ->
  Maybe Meters ->
  Maybe Seconds ->
  Maybe Utils.RouteInfo ->
  DTC.TripCategory ->
  Maybe DVST.ServiceTierType ->
  [LYT.ConfigVersionMap] ->
  Maybe Context.IndianState ->
  SearchlessInputs ->
  Environment.Flow API.Types.UI.FareCalculator.FareResponse
calculateFareUtil merchantId merchanOperatingCityId mbDropLatLong pickupLatlong mbDistance mbDuration mbRoute tripCategory mbVehicleServiceTier configsInExperimentVersions mbPrecomputedInterStateDestination inputs = do
  now <- getCurrentTime
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchanOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchanOperatingCityId.getId)
  let mbFromLocGeohash = T.pack <$> Geohash.encode (fromMaybe 5 transporterConfig.dpGeoHashPercision) (pickupLatlong.lat, pickupLatlong.lon)
  let mbToLocGeohash = T.pack <$> ((\dropLatLong -> Geohash.encode (fromMaybe 5 transporterConfig.dpGeoHashPercision) (dropLatLong.lat, dropLatLong.lon)) =<< mbDropLatLong)
  -- no search, so no pin: the live spikes and the pricing-logic version come resolved in 'inputs'
  fareProducts <- FP.getAllFarePoliciesProduct Nothing merchantId merchanOperatingCityId False pickupLatlong mbDropLatLong Nothing Nothing Nothing inputs.mbSpikePins mbFromLocGeohash mbToLocGeohash mbDistance mbDuration inputs.mbPricingLogicVersion tripCategory configsInExperimentVersions Nothing
  mbTollChargesAndNames <- TD.getTollInfoOnRoute merchanOperatingCityId.getId Nothing Nothing (maybe [] (\x -> x.points) mbRoute)
  let mbIsAutoRickshawAllowed = (.isAutoRickshawAllowed) <$> mbTollChargesAndNames
  let mbIsTwoWheelerAllowed = join ((.isTwoWheelerAllowed) <$> mbTollChargesAndNames)
  interStateDestination <- case (mbPrecomputedInterStateDestination, DTC.isInterCityTrip tripCategory, mbDropLatLong) of
    (Just st, _, _) -> pure (Just st)
    (Nothing, True, Just dropLoc) -> DBS.getInterStateDestination merchantId pickupLatlong dropLoc
    _ -> pure Nothing
  let allFarePolicies = map (FP.applyStateEntryPermitCharges interStateDestination) $ selectFarePolicy (fromMaybe 0 mbDistance) (fromMaybe 0 mbDuration) mbIsAutoRickshawAllowed mbIsTwoWheelerAllowed fareProducts.farePolicies
  estimates <- mapMaybeM (\fp -> buildEstimateHelper fp mbTollChargesAndNames now transporterConfig.currency transporterConfig) allFarePolicies
  let estimateAPIEntity = map buildEstimateApiEntity estimates
  return API.Types.UI.FareCalculator.FareResponse {estimatedFares = estimateAPIEntity}
  where
    buildEstimateHelper fp mbTollChargesAndNames now currency tConfig = do
      CQVST.findByServiceTierTypeAndCityIdInRideFlow fp.vehicleServiceTier merchanOperatingCityId Nothing
        >>= \case
          Just vehicleServiceTierItem -> do
            estimate <- DBS.buildEstimate merchantId merchanOperatingCityId currency Meter Nothing now False Nothing False mbDistance Nothing Nothing mbTollChargesAndNames Nothing Nothing 0 mbDuration inputs.mbStaticDuration tConfig mempty False vehicleServiceTierItem fp
            return $ Just estimate
          Nothing -> return Nothing

    selectFarePolicy distance' duration' mbIsAutoRickshawAllowed' mbIsTwoWheelerAllowed' =
      filter (\farePolicy -> isValid farePolicy mbVehicleServiceTier)
      where
        isValid farePolicy (Just vehicleServiceTier) = farePolicy.vehicleServiceTier == vehicleServiceTier && searchTollOk farePolicy && checkDistanceBounds farePolicy && checkExtendUpto farePolicy && (autosAllowedOnTollRoute farePolicy || bikesAllowedOnTollRoute farePolicy)
        isValid farePolicy Nothing = searchTollOk farePolicy && checkDistanceBounds farePolicy && checkExtendUpto farePolicy && (autosAllowedOnTollRoute farePolicy || bikesAllowedOnTollRoute farePolicy)
        -- only when pricing like a search; otherwise unchanged (the old check below lets every tier through)
        searchTollOk farePolicy = not inputs.searchTollRule || searchTollRouteAllows mbIsAutoRickshawAllowed' mbIsTwoWheelerAllowed' farePolicy.vehicleServiceTier
        autosAllowedOnTollRoute farePolicy = if farePolicy.vehicleServiceTier == DVST.AUTO_RICKSHAW then fromMaybe True mbIsAutoRickshawAllowed' else True
        bikesAllowedOnTollRoute farePolicy = if farePolicy.vehicleServiceTier == DVST.BIKE then fromMaybe True mbIsTwoWheelerAllowed' else True
        checkDistanceBounds farePolicy = maybe True checkBounds farePolicy.allowedTripDistanceBounds
        checkBounds bounds = bounds.minAllowedTripDistance <= distance' && distance' <= bounds.maxAllowedTripDistance
        checkExtendUpto farePolicy = case farePolicy.farePolicyDetails of
          DFP.RentalDetails det -> checkLimits det
          _ -> True
          where
            checkLimits det =
              let distInKm = distance'.getMeters `div` 1000
                  timeInHr = duration'.getSeconds `div` 3600
                  includedKm = (timeInHr * det.includedKmPerHr.getKilometers)
                  maxAllowed = min (min det.maxAdditionalKmsLimit.getKilometers includedKm) (det.totalAdditionalKmsLimit.getKilometers - includedKm)
               in distInKm - includedKm <= maxAllowed

buildEstimateApiEntity :: Domain.Types.Estimate.Estimate -> API.Types.UI.FareCalculator.EstimateApi
buildEstimateApiEntity Domain.Types.Estimate.Estimate {..} = do
  API.Types.UI.FareCalculator.EstimateApi {..}

calculateDistanceAndRoutes ::
  Kernel.Types.Id.Id Domain.Types.Merchant.Merchant ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Prelude.Int ->
  [Maps.LatLong] ->
  Environment.Flow (Maybe Meters, Maybe Meters, Maybe Seconds, Maybe Utils.RouteInfo, Maybe [Utils.RouteInfo])
calculateDistanceAndRoutes merchantId merchantOpCityId distanceWeightage latLongs = do
  let request =
        Utils.GetRoutesReq
          { waypoints = NE.fromList latLongs,
            calcPoints = True,
            mode = Just Utils.CAR
          }
  routeResponse <- Maps.getRoutes merchantId merchantOpCityId Nothing request
  let durationWeightage = 100 - distanceWeightage
      (shortestRouteInfo, shortestRouteIndex) = Utils.getEfficientRouteInfo routeResponse distanceWeightage durationWeightage
      longestRouteDistance = (.distance) =<< Utils.getLongestRouteDistance routeResponse
      shortestRouteDistance = (.distance) =<< shortestRouteInfo
      shortestRouteDuration = (.duration) =<< shortestRouteInfo
  return (longestRouteDistance, shortestRouteDistance, shortestRouteDuration, shortestRouteInfo, Just $ Utils.updateEfficientRoutePosition routeResponse shortestRouteIndex)
