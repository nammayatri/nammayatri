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
import qualified SharedLogic.FarePolicy as FP
import SharedLogic.Merchant (withCityCurrencyRounding)
import Storage.Beam.Toll ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMM
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Merchant as QM
import qualified Toll.SharedLogic.TollsDetector as TD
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
  calculateFareUtil merchantId merchanOperatingCityId (Just dropLatLong) pickupLatlong mbDistance mbDuration mbRoute (DTC.OneWay DTC.OneWayOnDemandDynamicOffer) Nothing [] Nothing

data CalculateFareReq = CalculateFareReq
  { dropLatLong :: Maybe Kernel.External.Maps.Types.LatLong,
    pickupLatLong :: Kernel.External.Maps.Types.LatLong,
    mbDistance :: Maybe Meters,
    mbDuration :: Maybe Seconds,
    mbTripCategory :: Maybe DTC.TripCategory
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

calculateFare :: Id Merchant -> Context.City -> Maybe Text -> CalculateFareReq -> Environment.Flow API.Types.UI.FareCalculator.FareResponse
calculateFare merchantId merchantCity apiKey CalculateFareReq {..} = do
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  merchantOperatingCity <- CQMM.findByMerchantIdAndCity merchantId merchantCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show merchantCity)
  runFareCalculation merchant merchantOperatingCity pickupLatLong dropLatLong mbDistance mbDuration mbTripCategory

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
  Environment.Flow API.Types.UI.FareCalculator.FareResponse
runFareCalculation merchant merchantOperatingCity pickupLatLong mbDropLatLong mbDistance mbDuration mbTripCategory = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCity.id.getId)
  -- Coordinates-only callers don't pre-compute distance / duration. Resolve them via the
  -- merchant's configured maps provider (MerchantServiceUsageConfig picks OSRM vs Google)
  -- so the fare reflects the actual route instead of collapsing to base-only.
  (mbDistance', mbDuration', mbRoute) <- case (mbDistance, mbDuration, mbDropLatLong) of
    (Just _, Just _, _) -> pure (mbDistance, mbDuration, Nothing)
    (_, _, Just dropLL) -> do
      let distanceWeightage = fromMaybe 20 transporterConfig.distanceWeightage
      (_, d, t, r, _) <- calculateDistanceAndRoutes merchant.id merchantOperatingCity.id distanceWeightage [pickupLatLong, dropLL]
      pure (mbDistance <|> d, mbDuration <|> t, r)
    _ -> pure (mbDistance, mbDuration, Nothing)
  DBS.NearestOperatingAndSourceCity {sourceCity} <- DBS.getNearestOperatingAndSourceCity merchant pickupLatLong
  (isInterCity, isCrossCity, destinationTravelCityName, mbInterStateDestination) <- DBS.checkForIntercityOrCrossCity transporterConfig mbDropLatLong [] Nothing sourceCity merchant
  -- Mirrors the OneWay-preference, non-scheduled branch of Search.getTripCategories:
  -- cross-city / inter-city drops expand to all three sub-variants; local drops to
  -- RideOtp + OnDemandDynamicOffer. A caller-supplied tripCategory short-circuits.
  let candidateCategories = case mbTripCategory of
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
  responses <- mapM (\tc -> calculateFareUtil merchant.id merchantOperatingCity.id mbDropLatLong pickupLatLong mbDistance' mbDuration' mbRoute tc Nothing [] mbInterStateDestination) candidateCategories
  pure $ API.Types.UI.FareCalculator.FareResponse {estimatedFares = [est | r <- responses, est <- r.estimatedFares]}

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
  Environment.Flow API.Types.UI.FareCalculator.FareResponse
calculateFareUtil merchantId merchanOperatingCityId mbDropLatLong pickupLatlong mbDistance mbDuration mbRoute tripCategory mbVehicleServiceTier configsInExperimentVersions mbPrecomputedInterStateDestination = do
  now <- getCurrentTime
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchanOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchanOperatingCityId.getId)
  let mbFromLocGeohash = T.pack <$> Geohash.encode (fromMaybe 5 transporterConfig.dpGeoHashPercision) (pickupLatlong.lat, pickupLatlong.lon)
  let mbToLocGeohash = T.pack <$> ((\dropLatLong -> Geohash.encode (fromMaybe 5 transporterConfig.dpGeoHashPercision) (dropLatLong.lat, dropLatLong.lon)) =<< mbDropLatLong)
  fareProducts <- FP.getAllFarePoliciesProduct Nothing merchantId merchanOperatingCityId False pickupLatlong mbDropLatLong Nothing Nothing Nothing mbFromLocGeohash mbToLocGeohash mbDistance mbDuration Nothing tripCategory configsInExperimentVersions Nothing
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
            estimate <- DBS.buildEstimate merchantId merchanOperatingCityId currency Meter Nothing now False Nothing False mbDistance Nothing Nothing mbTollChargesAndNames Nothing Nothing 0 mbDuration tConfig mempty False vehicleServiceTierItem fp
            return $ Just estimate
          Nothing -> return Nothing

    selectFarePolicy distance' duration' mbIsAutoRickshawAllowed' mbIsTwoWheelerAllowed' =
      filter (\farePolicy -> isValid farePolicy mbVehicleServiceTier)
      where
        isValid farePolicy (Just vehicleServiceTier) = farePolicy.vehicleServiceTier == vehicleServiceTier && checkDistanceBounds farePolicy && checkExtendUpto farePolicy && (autosAllowedOnTollRoute farePolicy || bikesAllowedOnTollRoute farePolicy)
        isValid farePolicy Nothing = checkDistanceBounds farePolicy && checkExtendUpto farePolicy && (autosAllowedOnTollRoute farePolicy || bikesAllowedOnTollRoute farePolicy)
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
