{-
 Copyright 2022-23, Juspay India Pvt Ltd
 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE AllowAmbiguousTypes #-}

module SharedLogic.FarePolicy where

import qualified API.Types.ProviderPlatform.Management.Endpoints.Merchant as Fields
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import BecknV2.OnDemand.Tags as Tags
import Control.Applicative ((<|>))
import qualified Control.Concurrent
import Data.Aeson as A
import Data.Coerce (coerce)
import Data.Either (lefts, rights)
import qualified Data.Geohash as Geohash
import qualified Data.HashMap.Strict as HM
import qualified Data.List as List
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Text as T hiding (elem, find, map, null)
import Data.Time hiding (getCurrentTime)
import Data.Time.Calendar.WeekDate
import qualified Data.Vector as V
import qualified Domain.Types as DTC
import qualified Domain.Types as DVST
import Domain.Types.Common
import qualified Domain.Types.ConditionalCharges as DAC
import Domain.Types.Extra.LeanFlow (LeanFlowFeature (DYNAMIC_PRICING))
import qualified Domain.Types.FareAdjustment as Fields
import qualified Domain.Types.FareParameters as DFareParameters
import qualified Domain.Types.FarePolicy as DFarePolicy (FarePolicyD (..))
import qualified Domain.Types.FarePolicy as DFullFarePolicy (FullFarePolicyD (..))
import qualified Domain.Types.FarePolicy as FarePolicyD
import qualified Domain.Types.FarePolicy.DriverExtraFeeBounds as DDriverExtraFeeBounds
import qualified Domain.Types.FareProduct as FareProduct
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SurgeConfig as Fields
import Domain.Types.TransporterConfig (TransporterConfig (isDynamicPricingQARCalEnabled, isMLBasedDynamicPricingEnabled))
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleServiceTier as DVST
import Domain.Utils (mapConcurrently)
import qualified EulerHS.Language as L
import GHC.Float (int2Double)
import qualified Kernel.External.Maps.HasCoordinates as HasCoordinates
import Kernel.Prelude
import Kernel.Randomizer
import Kernel.Storage.Clickhouse.Config
import qualified Kernel.Storage.ClickhouseV2 as CH
import Kernel.Storage.Esqueleto (Transactionable)
import Kernel.Storage.Esqueleto.Config
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTimeAPI)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import qualified Lib.Types.SpecialLocation as DSpecialLocation
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Tools.DebugLog as LYDL
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.DynamicPricing
import qualified SharedLogic.FareAdjustment as SFA
import qualified SharedLogic.FareCalculator as SFC
import qualified SharedLogic.FareProduct as FareProduct
import qualified SharedLogic.Merchant as SMerchant
import qualified SharedLogic.MetricsLabels as SML
import SharedLogic.Pricing
import qualified SharedLogic.SurgeConfig as SSC
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.CancellationFarePolicy as QCCFP
import qualified Storage.CachedQueries.FarePolicy as QFP
import qualified Storage.CachedQueries.FareProduct as QFareProduct
import qualified Storage.CachedQueries.SurgeConfig as CQSC
import qualified Storage.CachedQueries.SystemConfigs.LeanFlow as CQLF
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Tools.DynamicLogic
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Maps

data FarePoliciesProduct = FarePoliciesProduct
  { farePolicies :: [FarePolicyD.FullFarePolicy],
    area :: SL.Area,
    specialLocationTag :: Maybe Text,
    specialLocationName :: Maybe Text,
    specialLocationSupportNumber :: Maybe Text,
    fareSettlementType :: Maybe SL.FareSettlementType,
    mbPickupDropArea :: Maybe SL.Area,
    pickupArea :: Maybe SL.Area,
    dropArea :: Maybe SL.Area,
    -- Vehicle-service-tier rows already resolved while building 'farePolicies' above
    -- (one CQVST lookup per distinct tier, cached), keyed by tier so callers like
    -- 'addSpotRidePolicies' can reuse them instead of looking the tier up again.
    vehicleServiceTierMap :: HM.HashMap ServiceTierType DVST.VehicleServiceTier
  }

-- | Everything that decides which fare policy a trip is priced with. 'getFarePolicy' prices it
-- from the fare products, 'getFarePolicyByEstOrQuoteId' prefers the policy saved for an
-- estimate or quote, and 'getFarePolicyOnEndRide' also re-prices when the drop moved into
-- a special zone. Start from 'farePolicyRequest' and set only the fields the caller knows.
data FarePolicyRequest = FarePolicyRequest
  { fprMerchantOpCityId :: Id DMOC.MerchantOperatingCity,
    fprTripCategory :: DTC.TripCategory,
    fprServiceTier :: DVST.ServiceTierType,
    fprArea :: Maybe SL.Area,
    fprPricingTime :: Maybe UTCTime,
    fprFromLocation :: Maybe LatLong,
    fprToLocation :: Maybe LatLong,
    fprFromGeohash :: Maybe Text,
    fprToGeohash :: Maybe Text,
    fprDistance :: Maybe Meters,
    fprDuration :: Maybe Seconds,
    fprBookingStartTime :: Maybe UTCTime,
    fprIsDashboardRequest :: Bool,
    fprDynamicLogicVersion :: Maybe Int,
    fprTransactionId :: Maybe Text,
    fprConfigsInExperimentVersions :: [LYT.ConfigVersionMap],
    fprSpecialLocationName :: Maybe Text
  }

farePolicyRequest :: Id DMOC.MerchantOperatingCity -> DTC.TripCategory -> DVST.ServiceTierType -> FarePolicyRequest
farePolicyRequest merchantOpCityId tripCategory serviceTier =
  FarePolicyRequest
    { fprMerchantOpCityId = merchantOpCityId,
      fprTripCategory = tripCategory,
      fprServiceTier = serviceTier,
      fprArea = Nothing,
      fprPricingTime = Nothing,
      fprFromLocation = Nothing,
      fprToLocation = Nothing,
      fprFromGeohash = Nothing,
      fprToGeohash = Nothing,
      fprDistance = Nothing,
      fprDuration = Nothing,
      fprBookingStartTime = Nothing,
      fprIsDashboardRequest = False,
      fprDynamicLogicVersion = Nothing,
      fprTransactionId = Nothing,
      fprConfigsInExperimentVersions = [],
      fprSpecialLocationName = Nothing
    }

-- | The request that prices one tier of a search again, as the search saw it (no pricing time, no booking start).
farePolicyRequestForSearch :: DSR.SearchRequest -> DTC.TripCategory -> DVST.ServiceTierType -> FarePolicyRequest
farePolicyRequestForSearch searchReq tripCategory serviceTier =
  (farePolicyRequest searchReq.merchantOperatingCityId tripCategory serviceTier)
    { fprArea = searchReq.area,
      fprFromLocation = Just $ HasCoordinates.getCoordinates searchReq.fromLocation,
      fprToLocation = HasCoordinates.getCoordinates <$> searchReq.toLocation,
      fprFromGeohash = searchReq.fromLocGeohash,
      fprToGeohash = searchReq.toLocGeohash,
      fprDistance = searchReq.estimatedDistance,
      fprDuration = searchReq.estimatedDuration,
      fprDynamicLogicVersion = searchReq.dynamicPricingLogicVersion,
      fprTransactionId = Just searchReq.transactionId,
      fprConfigsInExperimentVersions = searchReq.configInExperimentVersions,
      fprSpecialLocationName = searchReq.specialLocationName
    }

makeFarePolicyByEstOrQuoteIdKey :: Text -> Text
makeFarePolicyByEstOrQuoteIdKey estOrQuoteId = "CachedQueries:FarePolicy:EstOrQuoteId-" <> estOrQuoteId

getFarePolicyByEstOrQuoteIdWithoutFallback :: (CacheFlow m r) => Text -> m (Maybe FarePolicyD.FullFarePolicy)
getFarePolicyByEstOrQuoteIdWithoutFallback estOrQuoteId = do
  Hedis.runInMultiCloudRedisMaybeResult $
    Hedis.safeGet (makeFarePolicyByEstOrQuoteIdKey estOrQuoteId) >>= \case
      Nothing -> do
        logWarning $ "Fare Policy Not Found for quote id: " <> estOrQuoteId
        return Nothing
      Just a -> return $ Just $ coerce @(FarePolicyD.FullFarePolicyD 'Unsafe) @FarePolicyD.FullFarePolicy a

-- | Wallet floor a scheduled ride was booked under: SCHEDULED_RIDE_MIN_WALLET_BALANCE charge, else city config.
-- | The minimum wallet balance a fare policy asks for on a scheduled ride, if it sets one.
scheduledRideMinWalletFloor :: [DAC.ConditionalCharges] -> Maybe HighPrecMoney
scheduledRideMinWalletFloor = fmap (.charge) . find (\cc -> cc.chargeCategory == DAC.SCHEDULED_RIDE_MIN_WALLET_BALANCE)

-- | The same floor, read from the fare policy saved for the estimate or quote when it was made.
getScheduledRideMinWalletFloorFromSnapshot :: (CacheFlow m r) => Text -> m (Maybe HighPrecMoney)
getScheduledRideMinWalletFloorFromSnapshot estOrQuoteId = do
  mbFarePolicy <- getFarePolicyByEstOrQuoteIdWithoutFallback estOrQuoteId
  pure $ scheduledRideMinWalletFloor . (.conditionalCharges) =<< mbFarePolicy

getScheduledRideMinWalletBalance :: (CacheFlow m r) => DQuote.Quote -> TransporterConfig -> m (Maybe HighPrecMoney)
getScheduledRideMinWalletBalance quote transporterConfig = do
  -- Snapshot from quote time, so a policy replaced since booking doesn't move this ride's floor.
  mbQuoteFarePolicy <- getFarePolicyByEstOrQuoteIdWithoutFallback quote.id.getId
  let -- Live policy only when the snapshot expired or was never written.
      mbFarePolicyFloor = case mbQuoteFarePolicy of
        Just quoteFarePolicy -> scheduledRideMinWalletFloor quoteFarePolicy.conditionalCharges
        Nothing -> scheduledRideMinWalletFloor . (.conditionalCharges) =<< quote.farePolicy
  pure $ mbFarePolicyFloor <|> transporterConfig.driverWalletConfig.minWalletAmountForScheduledRides

getFarePolicyByEstOrQuoteId :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m, HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], ClickhouseFlow m r, HasField "enableAPILatencyLogging" r Bool, HasField "enableAPIPrometheusMetricLogging" r Bool) => Text -> FarePolicyRequest -> m FarePolicyD.FullFarePolicy
getFarePolicyByEstOrQuoteId estOrQuoteId req =
  Hedis.runInMultiCloudRedisMaybeResult (Hedis.safeGet (makeFarePolicyByEstOrQuoteIdKey estOrQuoteId)) >>= \case
    Nothing -> do
      logWarning "Old Fare Policy Not Found, Hence using new fare policy."
      getFarePolicy req
    Just a -> return $ coerce @(FarePolicyD.FullFarePolicyD 'Unsafe) @FarePolicyD.FullFarePolicy a

cacheFarePolicyByQuoteId :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Text -> FarePolicyD.FullFarePolicy -> m ()
cacheFarePolicyByQuoteId quoteId fp = do
  expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
  Hedis.setExp (makeFarePolicyByEstOrQuoteIdKey quoteId) (coerce @FarePolicyD.FullFarePolicy @(FarePolicyD.FullFarePolicyD 'Unsafe) fp) expTime

-- Scheduled rides are dispatched, accepted and ended long after search, so keep the fare policy
-- until a day past the return time (round trip) or the start time (one way).
cacheFarePolicyByScheduledEstOrQuoteId :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Text -> UTCTime -> Maybe UTCTime -> FarePolicyD.FullFarePolicy -> m ()
cacheFarePolicyByScheduledEstOrQuoteId estOrQuoteId startTime mbReturnTime fp = do
  now <- getCurrentTime
  let expTime = round (diffUTCTime (fromMaybe startTime mbReturnTime) now) + scheduledFarePolicyBufferSecs
  Hedis.setExp (makeFarePolicyByEstOrQuoteIdKey estOrQuoteId) (coerce @FarePolicyD.FullFarePolicy @(FarePolicyD.FullFarePolicyD 'Unsafe) fp) (max scheduledFarePolicyBufferSecs expTime)
  where
    scheduledFarePolicyBufferSecs = 86400

-- | Intercity trips also run long after search (long round trips, reallocation), and their per-trip
-- state entry permit lives only in this snapshot, so they keep it as long as scheduled trips do.
keepFarePolicyForWholeTrip :: Bool -> DTC.TripCategory -> Bool
keepFarePolicyForWholeTrip isScheduled tripCategory = isScheduled || DTC.isInterCityTrip tripCategory

-- 30 Mins, Assuming that all searchTries would be done by then. Correct logic would be searchRequestExpirationTime * searchRepeatLimit
cacheFarePolicyByEstimateId :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Text -> FarePolicyD.FullFarePolicy -> m ()
cacheFarePolicyByEstimateId estimateId fp = Hedis.setExp (makeFarePolicyByEstOrQuoteIdKey estimateId) (coerce @FarePolicyD.FullFarePolicy @(FarePolicyD.FullFarePolicyD 'Unsafe) fp) 1800

clearCachedFarePolicyByEstOrQuoteId :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Text -> m ()
clearCachedFarePolicyByEstOrQuoteId = Hedis.del . makeFarePolicyByEstOrQuoteIdKey

makeFarePolicyByBookingUpdateRequestIdKey :: Text -> Text
makeFarePolicyByBookingUpdateRequestIdKey bookingUpdateRequestId = "CachedQueries:FarePolicy:BookingUpdateRequestId-" <> bookingUpdateRequestId

cacheFarePolicyByBookingUpdateRequestId :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => Text -> Int -> FarePolicyD.FullFarePolicy -> m ()
cacheFarePolicyByBookingUpdateRequestId bookingUpdateRequestId expTime fp =
  Hedis.setExp (makeFarePolicyByBookingUpdateRequestIdKey bookingUpdateRequestId) (coerce @FarePolicyD.FullFarePolicy @(FarePolicyD.FullFarePolicyD 'Unsafe) fp) expTime

getFarePolicyByBookingUpdateRequestId :: (CacheFlow m r) => Text -> m (Maybe FarePolicyD.FullFarePolicy)
getFarePolicyByBookingUpdateRequestId bookingUpdateRequestId =
  Hedis.runInMultiCloudRedisMaybeResult $
    fmap (coerce @(FarePolicyD.FullFarePolicyD 'Unsafe) @FarePolicyD.FullFarePolicy) <$> Hedis.safeGet (makeFarePolicyByBookingUpdateRequestIdKey bookingUpdateRequestId)

getFarePolicyOnEndRide :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m, HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], ClickhouseFlow m r, HasField "enableAPILatencyLogging" r Bool, HasField "enableAPIPrometheusMetricLogging" r Bool) => LatLong -> Text -> FarePolicyRequest -> m FarePolicyD.FullFarePolicy
getFarePolicyOnEndRide toLocationLatLong estOrQuoteId req = do
  selectedFarePolicy <- case req.fprArea of
    Just SL.Default -> handleFarePolicy
    Just (SL.Drop _) -> handleFarePolicy
    _ -> getFarePolicyByEstOrQuoteId estOrQuoteId req
  return selectedFarePolicy
  where
    area = req.fprArea
    handleFarePolicy = do
      mbDropSpecialLocation <- QSpecialLocation.findSpecialLocationByLatLong' toLocationLatLong
      let freshFarePolicy newArea newSpecialLocName = getFarePolicy req {fprArea = Just newArea, fprSpecialLocationName = newSpecialLocName}
          cachedFarePolicy = getFarePolicyByEstOrQuoteId estOrQuoteId req
          noZoneFarePolicy = case area of
            Just (SL.Drop _) -> freshFarePolicy SL.Default Nothing
            _ -> cachedFarePolicy
          mbNewDropArea = SL.Drop . DSpecialLocation.id <$> mbDropSpecialLocation
      selectedFarePolicy' <- case mbDropSpecialLocation of
        Nothing -> noZoneFarePolicy
        Just specialLocation -> do
          let newDropArea = SL.Drop (DSpecialLocation.id specialLocation)
          if area == Just newDropArea
            then cachedFarePolicy
            else do
              hasDropFareProduct <- isJust <$> findDropFareProduct newDropArea
              if hasDropFareProduct
                then freshFarePolicy newDropArea (Just specialLocation.locationName)
                else noZoneFarePolicy
      logInfo $ "Drop Special Location: " <> show mbNewDropArea <> " and area at estimate stage is: " <> show area <> ", selected fare policyId: " <> show (selectedFarePolicy'.id)
      return selectedFarePolicy'

    findDropFareProduct dropArea = do
      let searchSources = FareProduct.getSearchSources req.fprIsDashboardRequest
      FareProduct.getBoundedFareProduct req.fprPricingTime req.fprMerchantOpCityId searchSources req.fprTripCategory req.fprServiceTier dropArea
        |<|>| QFareProduct.findUnboundedByMerchantVariantArea req.fprMerchantOpCityId searchSources req.fprTripCategory req.fprServiceTier dropArea

getFarePolicy :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m, HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], ClickhouseFlow m r, HasField "enableAPILatencyLogging" r Bool, HasField "enableAPIPrometheusMetricLogging" r Bool) => FarePolicyRequest -> m FarePolicyD.FullFarePolicy
getFarePolicy FarePolicyRequest {fprPricingTime = mbPricingTime, fprFromLocation = mbFromlocaton, fprToLocation = mbToLocation, fprFromGeohash = mbFromLocGeohash, fprToGeohash = mbToLocGeohash, fprDistance = mbDistance, fprDuration = mbDuration, fprMerchantOpCityId = merchantOpCityId, fprIsDashboardRequest = isDashboard, fprTripCategory = tripCategory, fprServiceTier = serviceTier, fprArea = mbArea, fprBookingStartTime = mbBookingStartTime, fprDynamicLogicVersion = mbAppDynamicLogicVersion, fprTransactionId = mbTransactionId, fprConfigsInExperimentVersions = configsInExperimentVersions, fprSpecialLocationName = mbSpecialLocName} = do
  case mbArea of
    Nothing -> do
      fareProduct <- getFareProduct' SL.Default serviceTier >>= fromMaybeM NoFareProduct
      getFarePolicyWithArea SL.Default fareProduct
    Just area -> do
      logInfo $ "Dynamic Pricing debugging getFarePolicy txnId: " <> show mbTransactionId <> " and area : " <> show area
      mbFareProduct <- getFareProduct' area serviceTier
      logInfo $ "Dynamic Pricing debugging getFarePolicy txnId: " <> show mbTransactionId <> " and mbFareProduct : " <> show mbFareProduct
      case mbFareProduct of
        Just fareProduct -> do
          fp <- getFarePolicyWithArea area fareProduct
          logInfo $ "Dynamic Pricing debugging getFarePolicy txnId: " <> show mbTransactionId <> " and getFarePolicyWithArea : " <> show fp
          return fp
        Nothing -> do
          -- Gate ID fallback: try without gate ID before falling to Default
          let baseArea = SL.stripGateId area
          mbBaseProduct <- if SL.hasGateId area then getFareProduct' baseArea serviceTier else pure Nothing
          case mbBaseProduct of
            Just fareProduct -> do
              logInfo $ "Dynamic Pricing debugging getFarePolicy txnId: " <> show mbTransactionId <> " and gate fallback to baseArea : " <> show baseArea
              getFarePolicyWithArea baseArea fareProduct
            Nothing -> do
              fareProduct <- getFareProduct' SL.Default serviceTier >>= fromMaybeM NoFareProduct
              logInfo $ "Dynamic Pricing debugging getFarePolicy txnId: " <> show mbTransactionId <> " and getFareProduct' : " <> show fareProduct
              fp <- getFarePolicyWithArea SL.Default fareProduct
              logInfo $ "Dynamic Pricing debugging getFarePolicy txnId: " <> show mbTransactionId <> " and getFarePolicyWithArea Nothing' : " <> show fp
              return fp
  where
    getFareProduct' areaName serviceTierName = do
      FareProduct.getBoundedFareProduct mbPricingTime merchantOpCityId searchSources tripCategory serviceTierName areaName
        |<|>| QFareProduct.findUnboundedByMerchantVariantArea merchantOpCityId searchSources tripCategory serviceTierName areaName
    searchSources = FareProduct.getSearchSources isDashboard
    getFarePolicyWithArea areaName fareProduct = do
      mbVehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityIdInRideFlow serviceTier merchantOpCityId (SL.pickupSpecialZoneIdFromArea areaName)
      logInfo $ "Dynamic Pricing debugging getFarePolicyWithArea txnId: " <> show mbTransactionId <> " and findByServiceTierTypeAndCityId : " <> show mbVehicleServiceTierItem
      (mbBaseVariantCarFareProduct :: Maybe FareProduct.FareProduct) <- case mbVehicleServiceTierItem of
        Just vehicleServiceTierItem -> do
          if vehicleServiceTierItem.vehicleCategory == Just DVC.CAR
            then do
              maybe (return Nothing) (\vehicleServiceTier -> getFareProduct' areaName vehicleServiceTier.serviceTierType)
                =<< CQVST.findBaseServiceTierTypeByCategoryAndCityIdInRideFlow (Just DVC.CAR) merchantOpCityId (SL.pickupSpecialZoneIdFromArea areaName)
            else return Nothing
        Nothing -> return Nothing
      logInfo $ "Dynamic Pricing debugging getFarePolicyWithArea txnId: " <> show mbTransactionId <> " and mbBaseVariantCarFareProduct : " <> show mbBaseVariantCarFareProduct
      rawTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
      dynamicPricingExcluded <- CQLF.isFeatureExcluded DYNAMIC_PRICING
      let transporterConfig =
            if dynamicPricingExcluded
              then rawTransporterConfig {isDynamicPricingQARCalEnabled = Just False, isMLBasedDynamicPricingEnabled = False}
              else rawTransporterConfig
      baseVariantFareAmountCar <- getBaseVariantFarePolicy transporterConfig mbFromlocaton mbFromlocaton merchantOpCityId mbBaseVariantCarFareProduct mbTransactionId mbFromLocGeohash mbToLocGeohash mbDistance mbDuration mbAppDynamicLogicVersion configsInExperimentVersions mbSpecialLocName (SL.pickupSpecialZoneIdFromArea areaName) [] noPrefetchedPricingReads
      logInfo $ "Dynamic Pricing debugging getFarePolicyWithArea txnId: " <> show mbTransactionId <> " and baseVariantFareAmountCar : " <> show baseVariantFareAmountCar
      fp <- getFullFarePolicy mbFromlocaton mbToLocation mbFromLocGeohash mbToLocGeohash mbDistance mbDuration mbTransactionId mbBookingStartTime baseVariantFareAmountCar mbAppDynamicLogicVersion mbSpecialLocName (SL.pickupSpecialZoneIdFromArea areaName) fareProduct configsInExperimentVersions [] noPrefetchedPricingReads (Just transporterConfig) (Just mbVehicleServiceTierItem) >>= fromMaybeM NoFarePolicy
      logInfo $ "Dynamic Pricing debugging getFarePolicyWithArea txnId: " <> show mbTransactionId <> " and getFullFarePolicy : " <> show fp
      return fp

-- Dynamic-pricing congestion/QAR is only computed for on-demand one-way trips
-- (mirrors the 'DTC.OneWay v | v /= MeterRide' guard in 'getFullFarePolicy').
isDynamicPricingTripCategory :: DTC.TripCategory -> Bool
isDynamicPricingTripCategory (DTC.OneWay v) = v /= MeterRide
isDynamicPricingTripCategory _ = False

-- | Redis reads whose answer is the same for every fare product of one search. Each fare
-- product used to repeat them inside the 'mapConcurrently' in 'getAllFarePoliciesProduct'
-- (one search prices ~16 fare products, so ~16 identical GETs of each, and the dynamic-pricing
-- rules are a ~230 KB value to fetch and decode). They are read once per search instead.
--
-- A field left 'Nothing' was not read ahead, and the per-fare-product code reads it itself, as
-- before: the single-fare-product paths (quote, end ride, rate card) pass 'noPrefetchedPricingReads'.
data PrefetchedPricingReads = PrefetchedPricingReads
  { -- | 'SFA.resolvePinnedFareAdjustments' for the search's transaction.
    pinnedFareAdjustments :: Maybe [SFA.PinnedFareAdjustment],
    -- | The DYNAMIC_PRICING_UNIFIED rules of one logic version. Used only for that version.
    dynamicPricingLogics :: Maybe (Int, [A.Value])
  }

noPrefetchedPricingReads :: PrefetchedPricingReads
noPrefetchedPricingReads = PrefetchedPricingReads {pinnedFareAdjustments = Nothing, dynamicPricingLogics = Nothing}

-- | Runs one per-search read ahead of the fare products. A failure is logged and the field left
-- 'Nothing', so each fare product reads it itself as before: the failure then drops only the fare
-- products it affects (they are fanned out with 'mapConcurrently'), not the whole search.
prefetchOrLog :: (MonadFlow m) => Text -> m a -> m (Maybe a)
prefetchOrLog label action =
  withTryCatch ("prefetchPricingReads:" <> label) action >>= \case
    Right a -> pure (Just a)
    Left e -> do
      logError $ "dynamic_pricing: prefetch of " <> label <> " failed: " <> T.pack (show e) <> "; fare products read it themselves"
      pure Nothing

-- | Trip categories that run the congestion model in 'getFullFarePolicy'.
congestionModelApplies :: DTC.TripCategory -> Bool
congestionModelApplies = \case
  DTC.OneWay v -> v /= MeterRide
  DTC.CrossCity v _ -> v /= MeterRide
  _ -> False

getAllFarePoliciesProduct :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m, HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], ClickhouseFlow m r, HasField "enableAPILatencyLogging" r Bool, HasField "enableAPIPrometheusMetricLogging" r Bool) => Maybe UTCTime -> Id Merchant -> Id DMOC.MerchantOperatingCity -> Bool -> LatLong -> Maybe LatLong -> Maybe (Id SL.SpecialLocation) -> Maybe (Id SL.SpecialLocation) -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Meters -> Maybe Seconds -> Maybe Int -> DTC.TripCategory -> [LYT.ConfigVersionMap] -> Maybe DpInputsSharing -> m FarePoliciesProduct
getAllFarePoliciesProduct mbPricingTime merchantId merchantOpCityId isDashboard fromlocaton mbToLocation mbFromSpecialLocationId mbToSpecialLocationId mbTransactionId mbFromLocGeohash mbToLocGeohash mbDistance mbDuration mbAppDynamicLogicVersion tripCategory configsInExperimentVersions mbDpInputsSharing = do
  let searchSources = FareProduct.getSearchSources isDashboard
  allFareProducts <- withTimeAPI "farePolicy" "getAllFareProducts" $ FareProduct.getAllFareProducts mbPricingTime merchantId merchantOpCityId searchSources fromlocaton mbToLocation mbFromSpecialLocationId mbToSpecialLocationId tripCategory
  let mbResolvedSpecialZoneId = ((.getId) <$> mbFromSpecialLocationId) <|> SL.pickupSpecialZoneIdFromArea allFareProducts.area
  (mbBaseVariantCarFareProduct :: Maybe FareProduct.FareProduct) <-
    return . getFareProduct allFareProducts
      =<< CQVST.findBaseServiceTierTypeByCategoryAndCityIdInRideFlow (Just DVC.CAR) merchantOpCityId mbResolvedSpecialZoneId
  rawTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  dynamicPricingExcluded <- CQLF.isFeatureExcluded DYNAMIC_PRICING
  let transporterConfig =
        if dynamicPricingExcluded
          then rawTransporterConfig {isDynamicPricingQARCalEnabled = Just False, isMLBasedDynamicPricingEnabled = False}
          else rawTransporterConfig
  -- Resolve each fareProduct's vehicle-service-tier item once and reuse it for
  -- both the per-vehicleCategory dynamic-pricing inputs and inside
  -- 'getFullFarePolicy', so the (cached) lookup isn't repeated per service tier.
  resolvedFareProducts <- withTimeAPI "farePolicy" "resolveVehicleServiceTiers" $ forM allFareProducts.fareProducts $ \fareProduct -> (fareProduct,) <$> CQVST.findByServiceTierTypeAndCityIdInRideFlow fareProduct.vehicleServiceTier merchantOpCityId mbResolvedSpecialZoneId
  -- Pre-resolve the dynamic-pricing Redis inputs once for the whole search: the
  -- congestion/rain/toss part is shared and the QAR/supply-demand part is fetched
  -- per distinct vehicleCategory, so service tiers sharing a category don't
  -- re-hit Redis. Skipped (falls back to per-tier fetch) when dynamic pricing
  -- isn't applicable for this search.
  dpInputsList <-
    case (transporterConfig.isDynamicPricingQARCalEnabled == Just True && isDynamicPricingTripCategory tripCategory, mbDistance) of
      (True, Just distance) -> do
        now <- getCurrentTime
        let geohash = fromMaybe (fromMaybe "" $ T.pack <$> Geohash.encode (fromMaybe 5 transporterConfig.dpGeoHashPercision) (fromlocaton.lat, fromlocaton.lon)) mbFromLocGeohash
            vehicleCategories = map (\(_, mbItem) -> maybe Nothing (.vehicleCategory) mbItem) resolvedFareProducts
            qarRadius = fromMaybe 5.0 transporterConfig.qarCalRadiusInKm
            build = withTimeAPI "farePolicy" "buildDynamicPricingInputs" $ buildDynamicPricingInputs now fromlocaton qarRadius (mkDropQARConfig transporterConfig mbToLocation) geohash mbToLocGeohash distance.getMeters merchantOpCityId.getId vehicleCategories
        -- Absent a sharing mode this is just 'build' with no Redis involved, which is
        -- every search that has no walk-and-save suggestion attached to it.
        case mbDpInputsSharing of
          Nothing -> build
          Just (PublishDpInputs ownTxnId) -> do
            inputs <- build
            Hedis.withCrossAppRedis $ Hedis.setExp (dynamicPricingInputsKey ownTxnId) inputs dynamicPricingInputsTtl
            pure inputs
          Just (ConsumeDpInputs parentTxnId) ->
            waitForPublishedDpInputs parentTxnId dynamicPricingInputsWaitAttempts >>= \case
              Just inputs -> pure inputs
              -- The customer's search never published -- it was slow, failed, or never went
              -- through the path that publishes. Pricing on our own inputs keeps the
              -- suggestion, at the cost of it possibly disagreeing on congestion.
              Nothing -> do
                logWarning $ "dynamic_pricing: no published inputs for parent " <> parentTxnId <> "; pricing shadow on its own"
                build
      _ -> pure []
  -- Per-search reads every fare product below would otherwise repeat ('PrefetchedPricingReads').
  -- The dynamic-pricing rules are fetched only when some fare product can run them: same
  -- version, DP switch and trip-category guard as 'runDynamicPricingLogic''. Under the surge
  -- engine (useSurgeConfigPricing) initial pricing never runs them (a surge table applies, or
  -- the price is static), so those cities skip the read.
  prefetchedReads <- withTimeAPI "farePolicy" "prefetchPricingReads" $ do
    mbPinned <- prefetchOrLog "pinnedFareAdjustments" $ SFA.resolvePinnedFareAdjustments mbTransactionId
    let dynamicPricingLogicCanRun =
          transporterConfig.isDynamicPricingQARCalEnabled == Just True
            && congestionModelApplies tripCategory
            && transporterConfig.useSurgeConfigPricing /= Just True
    mbLogics <- case mbAppDynamicLogicVersion of
      Just version | dynamicPricingLogicCanRun -> prefetchOrLog "dynamicPricingLogics" $ do
        now <- getCurrentTime -- not used when a version is given: the rules depend only on the version
        (logics, _) <- getAppDynamicLogic (cast merchantOpCityId) LYT.DYNAMIC_PRICING_UNIFIED now (Just version) Nothing
        pure (version, logics)
      _ -> pure Nothing
    pure PrefetchedPricingReads {pinnedFareAdjustments = mbPinned, dynamicPricingLogics = mbLogics}
  baseVariantFareAmountCar <- withTimeAPI "farePolicy" "getBaseVariantFarePolicy" $ getBaseVariantFarePolicy transporterConfig (Just fromlocaton) mbToLocation merchantOpCityId mbBaseVariantCarFareProduct mbTransactionId mbFromLocGeohash mbToLocGeohash mbDistance mbDuration mbAppDynamicLogicVersion configsInExperimentVersions allFareProducts.specialLocationName mbResolvedSpecialZoneId dpInputsList prefetchedReads
  farePolicies <- withTimeAPI "farePolicy" "getFullFarePolicies" $ catMaybes <$> mapConcurrently (\(fareProduct, mbVehicleServiceTierItem) -> getFullFarePolicy (Just fromlocaton) mbToLocation mbFromLocGeohash mbToLocGeohash mbDistance mbDuration mbTransactionId Nothing baseVariantFareAmountCar mbAppDynamicLogicVersion allFareProducts.specialLocationName mbResolvedSpecialZoneId fareProduct configsInExperimentVersions dpInputsList prefetchedReads (Just transporterConfig) (Just mbVehicleServiceTierItem)) resolvedFareProducts
  let vehicleServiceTierMap = HM.fromList [(vst.serviceTierType, vst) | (_, Just vst) <- resolvedFareProducts]
  return $
    FarePoliciesProduct
      { farePolicies,
        area = allFareProducts.area,
        specialLocationTag = allFareProducts.specialLocationTag,
        specialLocationName = allFareProducts.specialLocationName,
        specialLocationSupportNumber = allFareProducts.specialLocationSupportNumber,
        fareSettlementType = allFareProducts.fareSettlementType,
        mbPickupDropArea = allFareProducts.mbPickupDropArea,
        pickupArea = allFareProducts.pickupArea,
        dropArea = allFareProducts.dropArea,
        vehicleServiceTierMap
      }

-- | Spot ride: for each resolved one-way policy whose vehicle service tier has spot ride
-- enabled, emit an additional policy identical to it except for its trip category. Nothing
-- else differs -- same farePolicyId, same slabs, same charges -- so the spot fare IS the
-- normal fare, by construction rather than by keeping two fare_product rows in sync.
-- Applies in special zones too; if any tier already has a native OneWayRideOtp product
-- there, no spot ride is derived for any tier. Derived copies carry isDerived = Just True.
addSpotRidePolicies ::
  HM.HashMap ServiceTierType DVST.VehicleServiceTier ->
  Bool ->
  [FarePolicyD.FullFarePolicy] ->
  [FarePolicyD.FullFarePolicy]
addSpotRidePolicies vehicleServiceTierMap isScheduled farePolicies
  | isScheduled = farePolicies
  | Kernel.Prelude.any (\p -> p.tripCategory == DTC.OneWay DTC.OneWayRideOtp) farePolicies = farePolicies
  | otherwise =
    let derived = flip mapMaybe farePolicies $ \fp ->
          case fp.tripCategory of
            DTC.OneWay mode
              | mode `elem` [DTC.OneWayOnDemandDynamicOffer, DTC.OneWayOnDemandStaticOffer],
                (HM.lookup fp.vehicleServiceTier vehicleServiceTierMap >>= (.isSpotRideEnabled)) == Just True ->
                Just fp {DFullFarePolicy.tripCategory = DTC.OneWay DTC.OneWayRideOtp, DFullFarePolicy.isDerived = Just True}
            _ -> Nothing
     in farePolicies <> derived

-- | Intercity: the state entry permit charge for this trip, looked up by the drop's state in the
-- policy's per-state charges. Same-state trips and states without a charge pay nothing.
applyStateEntryPermitCharges :: Maybe Context.IndianState -> FarePolicyD.FullFarePolicy -> FarePolicyD.FullFarePolicy
applyStateEntryPermitCharges mbInterStateDestination fp =
  (fp {DFullFarePolicy.farePolicyDetails = setStateEntryPermitCharges permitCharge fp.farePolicyDetails} :: FarePolicyD.FullFarePolicy)
  where
    permitCharge det = do
      destinationState <- mbInterStateDestination
      Map.lookup destinationState =<< det.stateEntryPermitChargesByState

-- | Intercity: a fare policy loaded from the DB has no per-trip permit, so a rate card built from it
-- takes the permit the trip was priced with.
withPricedStateEntryPermitCharges :: DFareParameters.FareParameters -> FarePolicyD.FarePolicy -> FarePolicyD.FarePolicy
withPricedStateEntryPermitCharges fareParams fp =
  (fp {DFarePolicy.farePolicyDetails = setStateEntryPermitCharges (const pricedPermitCharge) fp.farePolicyDetails} :: FarePolicyD.FarePolicy)
  where
    pricedPermitCharge = case fareParams.fareParametersDetails of
      DFareParameters.InterCityDetails det -> det.stateEntryPermitCharges
      _ -> Nothing

setStateEntryPermitCharges :: (FarePolicyD.FPInterCityDetails -> Maybe HighPrecMoney) -> FarePolicyD.FarePolicyDetails -> FarePolicyD.FarePolicyDetails
setStateEntryPermitCharges permitCharge = \case
  FarePolicyD.InterCityDetails det -> FarePolicyD.InterCityDetails det {FarePolicyD.stateEntryPermitCharges = permitCharge det}
  details -> details

getBaseVariantFarePolicy :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m, HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], ClickhouseFlow m r, HasField "enableAPILatencyLogging" r Bool, HasField "enableAPIPrometheusMetricLogging" r Bool) => TransporterConfig -> Maybe LatLong -> Maybe LatLong -> Id DMOC.MerchantOperatingCity -> Maybe FareProduct.FareProduct -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Meters -> Maybe Seconds -> Maybe Int -> [LYT.ConfigVersionMap] -> Maybe Text -> Maybe Text -> [(Maybe DVC.VehicleCategory, DynamicPricingInputs)] -> PrefetchedPricingReads -> m (Maybe HighPrecMoney)
getBaseVariantFarePolicy transporterConfig mbFromLocation mbToLocation merchantOpCityId mbBaseVariantCarFareProduct mbTransactionId mbFromLocGeohash mbToLocGeohash mbDistance mbDuration mbAppDynamicLogicVersion configsInExperimentVersions mbSpecialLocName mbSpecialZoneId dpInputsList prefetchedReads = do
  mbBaseVariantFarePolicy <- join <$> traverse (\fareProduct -> getFullFarePolicy mbFromLocation mbToLocation mbFromLocGeohash mbToLocGeohash mbDistance mbDuration mbTransactionId Nothing Nothing mbAppDynamicLogicVersion mbSpecialLocName mbSpecialZoneId fareProduct configsInExperimentVersions dpInputsList prefetchedReads (Just transporterConfig) Nothing) mbBaseVariantCarFareProduct
  case mbBaseVariantFarePolicy of
    Just baseVariantFullFarePolicy -> do
      parameters <- calculateFareParametersForFarePolicy baseVariantFullFarePolicy mbDistance mbDuration merchantOpCityId Nothing
      let estimatedFare = SFC.fareSum parameters (Just [])
      -- estimatedFare <- calculateFareForFarePolicy baseVariantFullFarePolicy mbDistance mbDuration merchantOpCityId
      return $ Just estimatedFare
    Nothing -> return Nothing

getFareProduct :: FareProduct.FareProducts -> Maybe DVST.VehicleServiceTier -> Maybe FareProduct.FareProduct
getFareProduct _ Nothing = Nothing
getFareProduct fareProducts (Just vehicleServiceTier) = List.find (\fareProduct -> fareProduct.vehicleServiceTier == vehicleServiceTier.serviceTierType) fareProducts.fareProducts

-- | Both special-zone fare flags in a single lookup: the EDC fare-settlement type
--   (commission/parking collection at booth) and the zone's parking-fee exemption opt-in.
getSpecialZoneFareFlags :: (Transactionable m, EsqDBReplicaFlow m r) => Maybe Text -> m (Maybe SL.FareSettlementType, Maybe Bool)
getSpecialZoneFareFlags Nothing = pure (Nothing, Nothing)
getSpecialZoneFareFlags (Just specialZoneId) = do
  mbSpecialLocation <- QSpecialLocation.findById (Id specialZoneId)
  let mbFareSettlementType = mbSpecialLocation >>= (.fareSettlementType)
      mbParkingFeeExemptionEnabled = mbSpecialLocation >>= (.parkingFeeExemptionEnabled)
  logDebug $ "getSpecialZoneFareFlags: specialZoneId: " <> specialZoneId <> ", fareSettlementType: " <> show mbFareSettlementType <> ", parkingFeeExemptionEnabled: " <> show mbParkingFeeExemptionEnabled
  pure (mbFareSettlementType, mbParkingFeeExemptionEnabled)

-- | Resolve the EDC fare-settlement type (commission/parking collection at booth) for a special zone, if any.
getFareSettlementTypeForSpecialZone :: (Transactionable m, EsqDBReplicaFlow m r) => Maybe Text -> m (Maybe SL.FareSettlementType)
getFareSettlementTypeForSpecialZone = fmap fst . getSpecialZoneFareFlags

getFullFarePolicy :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, BeamFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m, HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], ClickhouseFlow m r, HasField "enableAPILatencyLogging" r Bool, HasField "enableAPIPrometheusMetricLogging" r Bool) => Maybe LatLong -> Maybe LatLong -> Maybe Text -> Maybe Text -> Maybe Meters -> Maybe Seconds -> Maybe Text -> Maybe UTCTime -> Maybe HighPrecMoney -> Maybe Int -> Maybe Text -> Maybe Text -> FareProduct.FareProduct -> [LYT.ConfigVersionMap] -> [(Maybe DVC.VehicleCategory, DynamicPricingInputs)] -> PrefetchedPricingReads -> Maybe TransporterConfig -> Maybe (Maybe DVST.VehicleServiceTier) -> m (Maybe FarePolicyD.FullFarePolicy)
getFullFarePolicy mbFromLocation mbToLocation mbFromLocGeohash mbToLocGeohash mbDistance mbDuration mbTransactionId mbBookingStartTime mbBaseVaraintCarPrice mbAppDynamicLogicVersion mbSpecialLocName mbSpecialZoneId fareProduct _configsInExperimentVersions dpInputsList prefetchedReads mbTransporterConfig mbPreResolvedVSTItem = do
  transporterConfig <- withTimeAPI "farePolicy" "fullFarePolicy.resolveTransporterConfig" $ case mbTransporterConfig of
    Just alreadyResolved -> pure alreadyResolved
    Nothing -> do
      rawTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = fareProduct.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound fareProduct.merchantOperatingCityId.getId)
      dynamicPricingExcluded <- CQLF.isFeatureExcluded DYNAMIC_PRICING
      pure $
        if dynamicPricingExcluded
          then rawTransporterConfig {isDynamicPricingQARCalEnabled = Just False, isMLBasedDynamicPricingEnabled = False}
          else rawTransporterConfig
  mbVehicleServiceTierItem <-
    withTimeAPI "farePolicy" "fullFarePolicy.resolveVehicleServiceTier" $ maybe (CQVST.findByServiceTierTypeAndCityIdInRideFlow fareProduct.vehicleServiceTier fareProduct.merchantOperatingCityId mbSpecialZoneId) pure mbPreResolvedVSTItem
  let whiteListedGeohashes = fromMaybe [] transporterConfig.dpWhiteListedGeohash
      blackListedGeohashes = fromMaybe [] transporterConfig.dpBlackListedGeohash
  now <- getCurrentTime
  let _bookingStartTime = fromMaybe now mbBookingStartTime
  let localTimeZoneSeconds = transporterConfig.timeDiffFromUtc
  -- fare adjustments (docs/backend/design/fare-adjustments-plan.md): the arm was decided
  -- and pinned at search time (Beckn.Search); here the pin is replayed against
  -- THIS fare product's scope. Later evaluations of the same transaction find
  -- the same pin, so activation/abort only ever affect new searches.
  pinnedAdjustments <- withTimeAPI "farePolicy" "fullFarePolicy.resolvePinnedFareAdjustments" $ maybe (SFA.resolvePinnedFareAdjustments mbTransactionId) pure prefetchedReads.pinnedFareAdjustments
  mbFareAdjustment <- withTimeAPI "farePolicy" "fullFarePolicy.resolveMatchingAdjustment" $ SFA.resolveMatchingAdjustment fareProduct.merchantOperatingCityId pinnedAdjustments fareProduct.vehicleServiceTier fareProduct.tripCategory fareProduct.area
  -- a treatment adjustment that targets congestion REPLACES the surge/static
  -- outcome (settled decision), so the congestion model must not run at all;
  -- shadow surge evaluation is skipped with it for the affected traffic
  let adjustmentReplacesCongestion = case mbFareAdjustment of
        Just (adjustment, SFA.Treatment) -> SFA.adjustmentTargetsCongestion adjustment
        _ -> False
  congestionChargeStartTime <- getCurrentTime
  congestionChargeMultiplierFromModel <-
    withTimeAPI "farePolicy" "fullFarePolicy.congestionChargeModel" $
      if adjustmentReplacesCongestion || not (congestionModelApplies fareProduct.tripCategory)
        then pure Nothing
        else maybe (return Nothing) (checkGeoHashAndCalculate mbVehicleServiceTierItem localTimeZoneSeconds whiteListedGeohashes blackListedGeohashes transporterConfig mbFromLocGeohash) mbFromLocation
  congestionChargeEndTime <- getCurrentTime
  let congestionChargeDuration = diffUTCTime congestionChargeEndTime congestionChargeStartTime
  logInfo $ "getFullFarePolicy: getCongestionChargeMultiplierFromModel took " <> show congestionChargeDuration
  mbFarePolicy' <- withTimeAPI "farePolicy" "fullFarePolicy.findFarePolicy" $ QFP.findFarePolicyFromDB fareProduct.farePolicyId
  case mbFarePolicy' of
    Nothing -> do
      logError $ "No fare policy found for farePolicyId: " <> show fareProduct.farePolicyId
      cityLabel <- SML.getCityLabel fareProduct.merchantOperatingCityId
      Metrics.incrementSystemConfigsFailedCounter $ "fare_policy_not_found_" <> cityLabel
      return Nothing
    Just farePolicy' -> do
      cancellationFarePolicy <- withTimeAPI "farePolicy" "fullFarePolicy.findCancellationFarePolicy" $ maybe (return Nothing) QCCFP.findById farePolicy'.cancellationFarePolicyId
      (updatedCongestionChargePerMin, updatedCongestionChargeMultiplier, version, supplyDemandRatioFromLoc, supplyDemandRatioToLoc, smartTipSuggestion, smartTipReason, mbActualQARFromLocGeohash, mbActualQARCity, mbcongestionChargeData, mbDriverExtraFeeBounds) <-
        case congestionChargeMultiplierFromModel of
          Just details ->
            case (details.congestionChargePerMin, details.smartTipSuggestion, details.congestionChargeMultiplier) of
              -- a SurgeConfig row may set BOTH outputs (json-logic never does); apply both
              (Just congestionChargePerMinute, smartTip, Just congestionChargeMultiplier) -> pure (Just congestionChargePerMinute, Just congestionChargeMultiplier, details.dpVersion, details.mbSupplyDemandRatioFromLoc, details.mbSupplyDemandRatioToLoc, smartTip, details.smartTipReason, details.mbActualQARFromLocGeohash, details.mbActualQARCity, Just details.congestionChargeData, details.driverExtraFeeBounds)
              (Just congestionChargePerMinute, smartTip, Nothing) -> pure (Just congestionChargePerMinute, Nothing, details.dpVersion, details.mbSupplyDemandRatioFromLoc, details.mbSupplyDemandRatioToLoc, smartTip, details.smartTipReason, details.mbActualQARFromLocGeohash, details.mbActualQARCity, Just details.congestionChargeData, details.driverExtraFeeBounds) -----------Need to send Nothing here for congestionChargeMultiplier
              (Nothing, smartTip, Just congestionChargeMultiplier) -> pure (Nothing, Just congestionChargeMultiplier, details.dpVersion, details.mbSupplyDemandRatioFromLoc, details.mbSupplyDemandRatioToLoc, smartTip, details.smartTipReason, details.mbActualQARFromLocGeohash, details.mbActualQARCity, Just details.congestionChargeData, details.driverExtraFeeBounds) -----------Need to send Nothing here for congestionChargePerMinute
              (Nothing, Just smartTip, Nothing) -> pure (Nothing, farePolicy'.congestionChargeMultiplier, details.dpVersion, details.mbSupplyDemandRatioFromLoc, details.mbSupplyDemandRatioToLoc, Just smartTip, details.smartTipReason, details.mbActualQARFromLocGeohash, details.mbActualQARCity, Just details.congestionChargeData, details.driverExtraFeeBounds)
              -- engine decided nothing: keep its dpVersion (e.g. "SurgeConfig:vN" when
              -- surge ran and declined to surge) so engine attribution stays truthful;
              -- "Static" only when no engine produced a version at all
              _ -> pure (Nothing, farePolicy'.congestionChargeMultiplier, details.dpVersion <|> Just "Static", details.mbSupplyDemandRatioFromLoc, details.mbSupplyDemandRatioToLoc, Nothing, Nothing, details.mbActualQARFromLocGeohash, details.mbActualQARCity, Just details.congestionChargeData, details.driverExtraFeeBounds)
          Nothing -> pure (Nothing, farePolicy'.congestionChargeMultiplier, Just "Static", Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
      let farePolicy = updateCongestionChargeMultiplier farePolicy' updatedCongestionChargeMultiplier mbDriverExtraFeeBounds
      logDebug $ "farePolicy after updating driverExtraFeeBounds: " <> show farePolicy <> " and mbDriverExtraFeeBounds: " <> show mbDriverExtraFeeBounds
      -- the matched adjustment's identity + arm ride in via CongestionChargeDetails
      -- (like the shadow-surge fields), so farePolicyToFullFarePolicy carries them
      -- onto the policy and buildEstimate persists them for arm-vs-arm comparison
      let congestionChargeDetails = FarePolicyD.CongestionChargeDetails version supplyDemandRatioToLoc supplyDemandRatioFromLoc updatedCongestionChargePerMin smartTipSuggestion smartTipReason mbActualQARFromLocGeohash mbActualQARCity (congestionChargeMultiplierFromModel >>= (.shadowSurgeMultiplier)) (congestionChargeMultiplierFromModel >>= (.shadowSurgeVersion)) ((\(adjustment, _) -> adjustment.id.getId) <$> mbFareAdjustment) ((\(_, arm) -> SFA.armText arm) <$> mbFareAdjustment)
      (mbFareSettlementType, mbParkingFeeExemptionEnabled) <- withTimeAPI "farePolicy" "fullFarePolicy.getSpecialZoneFareFlags" $ getSpecialZoneFareFlags mbSpecialZoneId
      -- Driver cancellation block needs a double opt-in: the service tier enables it,
      -- and the fare policy can explicitly opt out with Just False for finer scopes.
      let resolvedDriverCancellationNotAllowed =
            if (mbVehicleServiceTierItem >>= (.driverCancellationNotAllowed)) == Just True && farePolicy.driverCancellationNotAllowed /= Just False
              then Just True
              else Nothing
      let fullFarePolicyBeforeAdjustment = (FarePolicyD.farePolicyToFullFarePolicy fareProduct.merchantId fareProduct.vehicleServiceTier fareProduct.tripCategory cancellationFarePolicy congestionChargeDetails mbcongestionChargeData farePolicy fareProduct.disableRecompute) {DFullFarePolicy.mbArea = Just fareProduct.area, DFullFarePolicy.fareSettlementType = mbFareSettlementType, DFullFarePolicy.parkingFeeExemptionEnabled = mbParkingFeeExemptionEnabled, DFullFarePolicy.driverCancellationNotAllowed = resolvedDriverCancellationNotAllowed, DFullFarePolicy.disableDownwardRecompute = fareProduct.disableDownwardRecompute}
      -- overlay the pinned fare adjustment: treatment scales the progressive
      -- fields (and congestion when targeted); both arms stamp id + arm so the
      -- estimate stream carries the experiment's control population too. The
      -- scaled policy is what gets cached per estimate/quote id downstream, so
      -- end-ride recompute replays these scales without re-deciding anything.
      fullFarePolicy <- withTimeAPI "farePolicy" "fullFarePolicy.applyFareAdjustment" $ SFA.applyFareAdjustmentToPolicy mbFareAdjustment fullFarePolicyBeforeAdjustment
      case mbVehicleServiceTierItem of
        Just vehicleServiceTierItem -> do
          if vehicleServiceTierItem.vehicleCategory == Just DVC.CAR && isJust mbBaseVaraintCarPrice && not (fromMaybe True vehicleServiceTierItem.baseVehicleServiceTier)
            then do
              let addtionalFarePerKm = toRational $ fromMaybe 0 vehicleServiceTierItem.fareAdditionPerKmOverBaseServiceTier
              let mbAdditionalFare = mbDistance <&> \distance -> toHighPrecMoney ((fromIntegral distance.getMeters / 1000 :: Rational) * addtionalFarePerKm)
              let fareWithAddition = fromMaybe 0.0 mbBaseVaraintCarPrice + fromMaybe 0.0 mbAdditionalFare
              parameters <- withTimeAPI "farePolicy" "fullFarePolicy.baseVariantFareParameters" $ calculateFareParametersForFarePolicy fullFarePolicy mbDistance mbDuration fareProduct.merchantOperatingCityId Nothing
              let estimatedFare = SFC.fareSum parameters (Just [])
              if fareWithAddition > estimatedFare
                then do
                  logWarning $ "Fare with addition: " <> show fareWithAddition <> " is greater than estimated fare: " <> show estimatedFare
                  let fullFarePolicy' = fullFarePolicy{DFullFarePolicy.additionalCongestionCharge = fareWithAddition - estimatedFare}
                  return $ Just fullFarePolicy'
                else return $ Just fullFarePolicy
            else return $ Just fullFarePolicy
        Nothing -> return $ Just fullFarePolicy
  where
    checkGeoHashAndCalculate mbVehicleServiceTierItem localTimeZoneSeconds whiteListedGeohashes blackListedGeohashes transporterConfig mbfromLocGeohash fromLocation = do
      let fromLocGeohash = fromMaybe (fromMaybe "" $ T.pack <$> Geohash.encode (fromMaybe 5 transporterConfig.dpGeoHashPercision) (fromLocation.lat, fromLocation.lon)) mbfromLocGeohash
      if elem fromLocGeohash whiteListedGeohashes || notElem fromLocGeohash blackListedGeohashes
        then do
          logInfo $ "Calling DynamicPricing 1" <> show localTimeZoneSeconds <> show fromLocGeohash <> show mbToLocGeohash <> show fareProduct.vehicleServiceTier <> show mbDistance <> show mbDuration <> show transporterConfig.isDynamicPricingQARCalEnabled <> show transporterConfig.qarCalRadiusInKm <> show mbAppDynamicLogicVersion <> show fareProduct.merchantOperatingCityId
          let vehicleCategory = maybe Nothing (.vehicleCategory) mbVehicleServiceTierItem
              mbDpInputs = lookup vehicleCategory dpInputsList
          getCongestionChargeMultiplierFromModel' prefetchedReads mbDpInputs (mkDropQARConfig transporterConfig mbToLocation) localTimeZoneSeconds (Just fromLocation) (Just fromLocGeohash) mbToLocGeohash fareProduct.vehicleServiceTier vehicleCategory mbDistance mbDuration transporterConfig.isDynamicPricingQARCalEnabled transporterConfig.qarCalRadiusInKm mbSpecialLocName mbAppDynamicLogicVersion fareProduct.merchantOperatingCityId mbDuration Nothing (Just fareProduct.tripCategory) mbTransactionId (Just fareProduct.area) transporterConfig.useSurgeConfigPricing
        else return Nothing

updateCongestionChargeMultiplier :: FarePolicyD.FarePolicy -> Maybe FarePolicyD.CongestionChargeMultiplier -> Maybe DDriverExtraFeeBounds.DriverExtraFeeBounds -> FarePolicyD.FarePolicy
updateCongestionChargeMultiplier FarePolicyD.FarePolicy {..} congestionMultiplier driverExtraFeeBounds' = FarePolicyD.FarePolicy {congestionChargeMultiplier = congestionMultiplier, driverExtraFeeBounds = maybe driverExtraFeeBounds (NE.nonEmpty . pure) driverExtraFeeBounds', ..}

calculateFareParametersForFarePolicy :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, BeamFlow m r) => FarePolicyD.FullFarePolicy -> Maybe Meters -> Maybe Seconds -> Id DMOC.MerchantOperatingCity -> Maybe SFC.SharingParams -> m DFareParameters.FareParameters
calculateFareParametersForFarePolicy fullFarePolicy mbDistance mbDuration merchantOperatingCityId mbSharing = do
  currency <- SMerchant.getCurrencyByMerchantOpCity merchantOperatingCityId
  distanceUnit <- SMerchant.getDistanceUnitByMerchantOpCity merchantOperatingCityId
  now <- getCurrentTime
  let params =
        SFC.CalculateFareParametersParams
          { farePolicy = fullFarePolicy,
            sharing = mbSharing,
            computationPhase = SFC.FCEstimate,
            mbCapConfig = Nothing,
            mbEstimateFareParams = Nothing,
            paymentChargeDetails = Nothing,
            buyerOfferDiscount = Nothing,
            actualDistance = mbDistance,
            rideTime = now, ----------assumption as this logic should work only for one way book now trips
            returnTime = Nothing,
            roundTrip = False,
            waitingTime = Nothing,
            stopWaitingTimes = [],
            actualRideDuration = Nothing,
            vehicleAge = Nothing,
            driverSelectedFare = Nothing,
            customerExtraFee = Nothing,
            negativeFareAdjustment = Nothing,
            nightShiftCharge = Nothing,
            customerCancellationDues = Nothing,
            customerCancellationDuesTaxBreakup = Nothing,
            nightShiftOverlapChecking = False, ---------considered only for one way
            isScheduled = False, ---------this rate-card path is for one-way book-now trips only
            estimatedDistance = mbDistance,
            estimatedRideDuration = mbDuration,
            estimatedRideStaticDuration = Nothing,
            estimatedCongestionCharge = Nothing,
            timeDiffFromUtc = Nothing,
            petCharges = Nothing, ----------check
            addOnCharges = Nothing,
            negotiatedFareDelta = Nothing,
            rideEditCharge = Nothing,
            shouldApplyBusinessDiscount = False,
            shouldApplyPersonalDiscount = True,
            tollCharges = Nothing, ------fix it in future
            isManualTollCharge = False,
            noOfStops = 0, ------fix it in future
            currency,
            distanceUnit,
            merchantOperatingCityId = merchantOperatingCityId,
            mbAdditonalChargeCategories = Nothing,
            numberOfLuggages = Nothing,
            excessLuggageHalfUnits = Nothing,
            pickupGateId = Nothing,
            fareSettlementType = fullFarePolicy.fareSettlementType,
            isParkingFeeExempt = False
          }
  SFC.calculateFareParameters params

mkFarePolicyBreakups :: (Text -> breakupItemValue) -> (Text -> breakupItemValue -> breakupItem) -> Maybe Meters -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> HighPrecMoney -> Maybe HighPrecMoney -> Maybe TransporterConfig -> Bool -> FarePolicyD.FarePolicy -> [breakupItem]
mkFarePolicyBreakups mkValue mkBreakupItem mbDistance mbCancellationCharge mbTollCharges estimatedTotalFare congestionChargeViaDp mbTransporterConfig hasStops farePolicy = do
  let mbGovtChargesRate = mfilter (> 0) $ mbTransporterConfig <&> \tc -> maybe (if tc.taxConfig.taxRegime == Just Tax.VAT then 0 else sum (mapMaybe (fmap (fromRational . (.getHighPrecMoney))) [tc.taxConfig.rideGst.cgstPercentage, tc.taxConfig.rideGst.sgstPercentage, tc.taxConfig.rideGst.igstPercentage])) (\t -> t.tax / 100) farePolicy.rideTaxConfig :: Double
  let distance = fromMaybe 0 mbDistance -- TODO: Fix Later
      driverExtraFeeBounds = FarePolicyD.findDriverExtraFeeBoundsByDistance distance <$> farePolicy.driverExtraFeeBounds
      nightShiftBounds = farePolicy.nightShiftBounds

      tollChargesCaption = show Tags.TOLL_CHARGES
      tollChargesItem = mkBreakupItem tollChargesCaption . (mkValue . show) <$> mbTollCharges

      cancellationChargeCaption = show Tags.CANCELLATION_CHARGES
      cancellationChargeItem = mkBreakupItem cancellationChargeCaption . (mkValue . highPrecMoneyToText) <$> mbCancellationCharge

      congestionChargePercentageCaption = show Tags.CONGESTION_CHARGE_PERCENTAGE
      congestionChargePercentageItemMultiplier =
        farePolicy.congestionChargeMultiplier <&> \case
          FarePolicyD.BaseFareAndExtraDistanceFare congestionChargeMultiplier -> mkBreakupItem congestionChargePercentageCaption (mkValue $ show ((congestionChargeMultiplier - 1) * 100))
          FarePolicyD.ExtraDistanceFare congestionChargeMultiplier -> mkBreakupItem congestionChargePercentageCaption (mkValue $ show ((congestionChargeMultiplier - 1) * 100))
      congestionChargePercentageItemDp =
        congestionChargeViaDp <&> \congestionCharge -> mkBreakupItem congestionChargePercentageCaption (mkValue $ show (congestionCharge / estimatedTotalFare * 100))
      congestionChargePercentageItem = congestionChargePercentageItemDp <|> congestionChargePercentageItemMultiplier
      parkingChargeCaption = show Tags.PARKING_CHARGE
      parkingChargeItem = mkBreakupItem parkingChargeCaption . (mkValue . show) <$> farePolicy.parkingCharge

      perStopChargesCaption = show Tags.PER_STOP_CHARGES
      -- per-stop charge only applies when the trip actually has stops; sending it
      -- unconditionally shows a confusing line in the customer rate card
      perStopChargeItem =
        if hasStops
          then mkBreakupItem perStopChargesCaption . (mkValue . show) <$> farePolicy.perStopCharge
          else Nothing

      petChargesCaption = show Tags.PET_CHARGES
      petChargesItem = mkBreakupItem petChargesCaption . (mkValue . show) <$> farePolicy.petCharges

      driverAllowanceCaption = show Tags.DRIVER_ALLOWANCE
      driverAllowanceItem = mkBreakupItem driverAllowanceCaption . (mkValue . show) <$> farePolicy.driverAllowance

      airportConvenienceFeeCaption = show Tags.AIRPORT_CONVENIENCE_FEE
      airportConvenienceFeeItem = mkBreakupItem airportConvenienceFeeCaption . (mkValue . show) <$> farePolicy.airportConvenienceFee

      businessDiscountCaption = show Tags.BUSINESS_DISCOUNT_PERCENTAGE
      businessDiscountItem = mkBreakupItem businessDiscountCaption . (mkValue . show) <$> farePolicy.businessDiscountPercentage

      personalDiscountCaption = show Tags.PERSONAL_DISCOUNT_PERCENTAGE
      personalDiscountItem = mkBreakupItem personalDiscountCaption . (mkValue . show) <$> farePolicy.personalDiscountPercentage

      priorityChargesCaption = show Tags.PRIORITY_CHARGES
      priorityChargesItem = mkBreakupItem priorityChargesCaption . (mkValue . show) <$> farePolicy.priorityCharges

      serviceChargeCaption = show Tags.SERVICE_CHARGE
      serviceChargeItem = mkBreakupItem serviceChargeCaption . (mkValue . highPrecMoneyToText) <$> farePolicy.serviceCharge

      luggageChargeCaption = show Tags.LUGGAGE_CHARGE
      luggageChargeItem = mkBreakupItem luggageChargeCaption . (mkValue . show) <$> FarePolicyD.perUnitLuggageCharge farePolicy.luggageFitEnabled farePolicy.perLuggageCharge

      (boothChargeFixedItem, boothChargePercentageItem) =
        case farePolicy.boothCharges of
          Just (FarePolicyD.BoothChargeFixed hpm) ->
            (Just $ mkBreakupItem (show Tags.BOOTH_CHARGE) (mkValue $ highPrecMoneyToText hpm), Nothing)
          Just (FarePolicyD.BoothChargePercentage d) ->
            (Nothing, Just $ mkBreakupItem (show Tags.BOOTH_CHARGE_PERCENTAGE) (mkValue $ show d))
          Nothing -> (Nothing, Nothing)

      (returnFeeFixedItem, returnFeePercentageItem) =
        case farePolicy.returnFee of
          Just (FarePolicyD.ReturnFeeFixed hpm) ->
            (Just $ mkBreakupItem (show Tags.RETURN_FEE) (mkValue $ highPrecMoneyToText hpm), Nothing)
          Just (FarePolicyD.ReturnFeePercentage d) ->
            (Nothing, Just $ mkBreakupItem (show Tags.RETURN_FEE_PERCENTAGE) (mkValue $ show d))
          Nothing -> (Nothing, Nothing)

      (schedulingChargeFixedItem, schedulingChargePercentageItem) =
        case farePolicy.schedulingCharge of
          Just (FarePolicyD.ConstantSchedulingCharge hpm) ->
            (Just $ mkBreakupItem (show Tags.SCHEDULING_CHARGE) (mkValue $ highPrecMoneyToText hpm), Nothing)
          Just (FarePolicyD.ProgressiveSchedulingCharge percent) ->
            (Nothing, Just $ mkBreakupItem (show Tags.SCHEDULING_CHARGE_PERCENTAGE) (mkValue $ show percent))
          Nothing -> (Nothing, Nothing)

      governmentChargeCaption = show Tags.GOVERNMENT_CHARGE
      governmentChargeItem = mkBreakupItem governmentChargeCaption . (mkValue . show) <$> mbGovtChargesRate

      mbDriverExtraFeeBoundSections = farePolicy.driverExtraFeeBounds <&> \driverExtraFeeBound -> NE.sortBy (comparing (.startDistance)) driverExtraFeeBound
      driverExtraFeeBoundsMinFeeItems = maybe [] (\driverExtraFeeBoundSections -> mkDriverExtraFeeBoundsMinFeeItem [] (toList driverExtraFeeBoundSections) 0) mbDriverExtraFeeBoundSections
      driverExtraFeeBoundsMaxFeeItems = maybe [] (\driverExtraFeeBoundSections -> mkDriverExtraFeeBoundsMaxFeeItem [] (toList driverExtraFeeBoundSections) 0) mbDriverExtraFeeBoundSections

      driverMinExtraFee = driverExtraFeeBounds <&> (.minFee)
      driverMinExtraFeeCaption = show Tags.DRIVER_MIN_EXTRA_FEE
      driverMinExtraFeeItem = mkBreakupItem driverMinExtraFeeCaption . (mkValue . highPrecMoneyToText) <$> driverMinExtraFee

      driverMaxExtraFee = driverExtraFeeBounds <&> (.maxFee)
      driverMaxExtraFeeCaption = show Tags.DRIVER_MAX_EXTRA_FEE
      driverMaxExtraFeeItem = mkBreakupItem driverMaxExtraFeeCaption . (mkValue . highPrecMoneyToText) <$> driverMaxExtraFee

      nightShiftStart = nightShiftBounds <&> (.nightShiftStart)
      nightShiftStartInSecondsCaption = show Tags.NIGHT_SHIFT_START_TIME_IN_SECONDS
      nightShiftStartInSecondsItem = mkBreakupItem nightShiftStartInSecondsCaption . (mkValue . show . (.getSeconds) . secondsFromTimeOfDay) <$> nightShiftStart

      nightShiftEnd = nightShiftBounds <&> (.nightShiftEnd)
      nightShiftEndInSecondsCaption = show Tags.NIGHT_SHIFT_END_TIME_IN_SECONDS
      nightShiftEndInSecondsItem = mkBreakupItem nightShiftEndInSecondsCaption . (mkValue . show . (.getSeconds) . secondsFromTimeOfDay) <$> nightShiftEnd

      nightShiftStartCaption = show Tags.NIGHT_SHIFT_START_TIME
      nightShiftStartItem = mkBreakupItem nightShiftStartCaption . (mkValue . show) <$> nightShiftStart

      nightShiftEndCaption = show Tags.NIGHT_SHIFT_END_TIME
      nightShiftEndItem = mkBreakupItem nightShiftEndCaption . (mkValue . show) <$> nightShiftEnd

      insuranceChargeCaption = mkInsuranceChargeCaption farePolicy.distanceUnit
      insuranceChargeItem = mkBreakupItem insuranceChargeCaption . (mkValue . highPrecMoneyToText) <$> farePolicy.perDistanceUnitInsuranceCharge

      cardChargePercentageCaption = show Tags.CARD_CHARGE_PERCENTAGE
      cardChargePercentageItem = mkBreakupItem cardChargePercentageCaption . (mkValue . show . toPercentage) <$> (farePolicy.cardCharge >>= (.perDistanceUnitMultiplier))

      fixedCardChargeCaption = show Tags.FIXED_CARD_CHARGE
      fixedCardChargeItem = mkBreakupItem fixedCardChargeCaption . (mkValue . highPrecMoneyToText) <$> (farePolicy.cardCharge >>= (.fixed))

      customerExtraFeeTaxItem = mbGovtChargesRate <&> \rate -> mkBreakupItem (show Tags.CUSTOMER_EXTRA_FEE_TAX_MULTIPLIER) (mkValue $ show (1 + rate))

      additionalDetailsBreakups = processAdditionalDetails farePolicy.farePolicyDetails
      conditionalCharges = processAdditionalCharges farePolicy.conditionalCharges
  catMaybes
    [ tollChargesItem,
      serviceChargeItem,
      cancellationChargeItem,
      parkingChargeItem,
      driverMinExtraFeeItem,
      businessDiscountItem,
      personalDiscountItem,
      driverMaxExtraFeeItem,
      petChargesItem,
      driverAllowanceItem,
      airportConvenienceFeeItem,
      priorityChargesItem,
      nightShiftStartItem,
      nightShiftEndItem,
      nightShiftStartInSecondsItem,
      nightShiftEndInSecondsItem,
      congestionChargePercentageItem,
      insuranceChargeItem,
      cardChargePercentageItem,
      fixedCardChargeItem,
      perStopChargeItem,
      luggageChargeItem,
      boothChargeFixedItem,
      boothChargePercentageItem,
      returnFeeFixedItem,
      returnFeePercentageItem,
      schedulingChargeFixedItem,
      schedulingChargePercentageItem,
      governmentChargeItem,
      customerExtraFeeTaxItem
    ]
    <> additionalDetailsBreakups
    <> driverExtraFeeBoundsMinFeeItems
    <> driverExtraFeeBoundsMaxFeeItems
    <> conditionalCharges
  where
    mkInsuranceChargeCaption = \case
      Meter -> show Tags.INSURANCE_CHARGE_PER_METER
      Mile -> show Tags.INSURANCE_CHARGE_PER_MILE
      Kilometer -> show Tags.INSURANCE_CHARGE_PER_KM
      Yard -> show Tags.INSURANCE_CHARGE_PER_YARD

    toPercentage x = (x - 1) * 100

    processAdditionalCharges conditionalCharges = do
      mapMaybe (\addCharges -> (\tag -> mkBreakupItem (show tag) . mkValue $ show addCharges.charge) <$> castAdditionalChargeCategoriesToTag addCharges.chargeCategory) conditionalCharges

    castAdditionalChargeCategoriesToTag = \case
      DAC.SAFETY_PLUS_CHARGES -> Just Tags.SAFETY_PLUS_CHARGES
      DAC.NO_CHARGES -> Just Tags.NO_CHARGES
      DAC.NYREGULAR_SUBSCRIPTION_CHARGE -> Just Tags.NYREGULAR_SUBSCRIPTION_CHARGE
      DAC.BOOKING_DEPOSIT -> Just Tags.BOOKING_DEPOSIT
      DAC.SCHEDULED_RIDE_MIN_WALLET_BALANCE -> Nothing
      -- PURPLE_RIDE_CHARGE/AUTO_INSTANT_CHARGE live on the base OneWay policy for
      -- Domain.Action.UI.Plan.fareCategories (driver-facing plan pricing info) and are
      -- conditional on ride-specific attributes this generic breakup can't evaluate (rider
      -- disability tag, instant-booking flag) -- unlike SAFETY_PLUS_CHARGES/
      -- NYREGULAR_SUBSCRIPTION_CHARGE, which are unconditional add-ons for every ride on the
      -- policy. Nothing here keeps them out of the rider-facing quote.
      DAC.PURPLE_RIDE_CHARGE -> Nothing
      DAC.AUTO_INSTANT_CHARGE -> Nothing
    processAdditionalDetails = \case
      FarePolicyD.ProgressiveDetails det -> mkAdditionalProgressiveBreakups det
      FarePolicyD.SlabsDetails det -> mkAdditionalSlabBreakups $ FarePolicyD.findFPSlabsDetailsSlabByDistance (fromMaybe 0 mbDistance) det.slabs
      FarePolicyD.RentalDetails det -> mkAdditionalRentalBreakups det
      FarePolicyD.InterCityDetails det -> mkAdditionalInterCityBreakups det
      FarePolicyD.AmbulanceDetails det -> mkAdditionalAmbulanceBreakups det
      FarePolicyD.SharedRouteDetails det -> mkAdditionalSharedRouteBreakups det
    -- the run's rate card: its base, per km and per minute; the seat side is told in each seat's on_init
    mkAdditionalSharedRouteBreakups det = do
      let minFareItem = mkBreakupItem (show Tags.MIN_FARE) . mkValue $ show det.baseFare
          perKmRateItem = mkBreakupItem (show Tags.PLANNED_PER_KM_CHARGE) . mkValue $ show det.perKmRate
          mbPerMinRateItem = det.perMinRate <&> \rate -> mkBreakupItem (show Tags.PER_MINUTE_CHARGE) (mkValue $ show rate)
      [minFareItem, perKmRateItem] <> maybeToList mbPerMinRateItem
        <> (waitingChargeBreakups det.waitingChargeInfo)
        <> (oldNightShiftChargeBreakups det.nightShiftCharge)
        <> (newNightShiftChargeBreakups det.nightShiftCharge)

    mkAdditionalRentalBreakups det = do
      let minFareCaption = show Tags.MIN_FARE
          minFareItem = mkBreakupItem minFareCaption . mkValue $ show det.baseFare

          perHourChargeCaption = show Tags.PER_HOUR_CHARGE
          perHourChargeItem = mkBreakupItem perHourChargeCaption . mkValue $ show det.perHourCharge

          perExtraMinRateCaption = show Tags.PER_MINUTE_CHARGE
          perExtraMinRateItem = mkBreakupItem perExtraMinRateCaption . mkValue $ show det.perExtraMinRate

          perExtraKmRateCaption = show Tags.UNPLANNED_PER_KM_CHARGE
          perExtraKmRateItem = mkBreakupItem perExtraKmRateCaption . mkValue $ show det.perExtraKmRate

          includedKmPerHrCaption = show Tags.PER_HOUR_DISTANCE_KM
          includedKmPerHrItem = mkBreakupItem includedKmPerHrCaption . mkValue $ show det.includedKmPerHr

          plannedPerKmRateCaption = show Tags.PLANNED_PER_KM_CHARGE
          plannedPerKmRateItem = mkBreakupItem plannedPerKmRateCaption . mkValue $ show det.plannedPerKmRate

          pickupChargeCaption = show Tags.DEAD_KILOMETER_FARE
          pickupChargeBreakup = mkBreakupItem pickupChargeCaption (mkValue $ show det.deadKmFare)

      [minFareItem, perHourChargeItem, perExtraMinRateItem, perExtraKmRateItem, includedKmPerHrItem, plannedPerKmRateItem, pickupChargeBreakup]
        <> (waitingChargeBreakups det.waitingChargeInfo)
        <> (oldNightShiftChargeBreakups det.nightShiftCharge)
        <> (newNightShiftChargeBreakups det.nightShiftCharge)

    mkAdditionalInterCityBreakups det = do
      let minFareCaption = show Tags.MIN_FARE
          minFareItem = mkBreakupItem minFareCaption . mkValue $ show det.baseFare

          perHourChargeCaption = show Tags.PER_HOUR_CHARGE
          perHourChargeItem = mkBreakupItem perHourChargeCaption . mkValue $ show det.perHourCharge

          perExtraMinRateCaption = show Tags.PER_MINUTE_CHARGE
          perExtraMinRateItem = mkBreakupItem perExtraMinRateCaption . mkValue $ show det.perExtraMinRate

          perExtraHourRateCaption = show Tags.UNPLANNED_PER_HOUR_CHARGE
          perExtraHourRateItem = mkBreakupItem perExtraHourRateCaption . mkValue $ show (det.perExtraMinRate * 60)

          perExtraKmRateCaption = show Tags.UNPLANNED_PER_KM_CHARGE
          perExtraKmRateItem = mkBreakupItem perExtraKmRateCaption . mkValue $ show det.perExtraKmRate

          includedKmPerHrCaption = show Tags.PER_HOUR_DISTANCE_KM
          includedKmPerHrItem = mkBreakupItem includedKmPerHrCaption . mkValue $ show det.kmPerPlannedExtraHour

          -- with sections, the flat rate isn't charged; apps that don't read the step fares get the first section's rate
          plannedPerKmRateCaption = show Tags.PLANNED_PER_KM_CHARGE
          plannedPerKmRateItem = mkBreakupItem plannedPerKmRateCaption . mkValue $ show (maybe det.perKmRateOneWay ((.perKmRate) . NE.head) det.perKmRateSectionsOneWay)

          plannedPerKmRateRoundCaption = show Tags.PLANNED_PER_KM_CHARGE_ROUND_TRIP
          plannedPerKmRateRoundItem = mkBreakupItem plannedPerKmRateRoundCaption . mkValue $ show (maybe det.perKmRateRoundTrip ((.perKmRate) . NE.head) det.perKmRateSectionsRoundTrip)

          plannedPerKmStepFareItems = mkPerKmRateSectionStepFareItems (\sectionStart sectionEnd -> show $ Tags.PLANNED_PER_KM_STEP_FARE sectionStart sectionEnd) det.perKmRateSectionsOneWay
          plannedPerKmRoundTripStepFareItems = mkPerKmRateSectionStepFareItems (\sectionStart sectionEnd -> show $ Tags.PLANNED_PER_KM_ROUND_TRIP_STEP_FARE sectionStart sectionEnd) det.perKmRateSectionsRoundTrip

          perDayMaxHourAllowanceCaption = show Tags.PER_DAY_MAX_HOUR_ALLOWANCE
          perDayMaxHourAllowanceItem = mkBreakupItem perDayMaxHourAllowanceCaption . mkValue $ show det.perDayMaxHourAllowance

          perDayMaxAllowanceInMinutesCaption = show Tags.PER_DAY_MAX_ALLOWANCE_IN_MINS
          perDayMaxAllowanceInMinutesItem = mkBreakupItem perDayMaxAllowanceInMinutesCaption . mkValue <$> minutesToText det.perDayMaxAllowanceInMins

          pickupChargeCaption = show Tags.DEAD_KILOMETER_FARE
          pickupChargeBreakup = mkBreakupItem pickupChargeCaption (mkValue $ show det.deadKmFare)

          stateEntryPermitChargesCaption = show Tags.STATE_ENTRY_PERMIT_CHARGES
          stateEntryPermitChargesItem = mkBreakupItem stateEntryPermitChargesCaption . (mkValue . highPrecMoneyToText) <$> det.stateEntryPermitCharges

      [minFareItem, pickupChargeBreakup, perHourChargeItem, perExtraMinRateItem, perExtraHourRateItem, perExtraKmRateItem, includedKmPerHrItem, plannedPerKmRateItem, plannedPerKmRateRoundItem, perDayMaxHourAllowanceItem]
        <> catMaybes [perDayMaxAllowanceInMinutesItem, stateEntryPermitChargesItem]
        <> plannedPerKmStepFareItems
        <> plannedPerKmRoundTripStepFareItems
        <> (oldNightShiftChargeBreakups det.nightShiftCharge)
        <> (newNightShiftChargeBreakups det.nightShiftCharge)
      where
        -- one step fare per section, the way progressive sends EXTRA_PER_KM_STEP_FARE: the last section has no end
        mkPerKmRateSectionStepFareItems mkStepFareCaption = maybe [] $ \sections -> do
          let sortedSections = toList $ NE.sortBy (comparing (.startDistance)) sections
              sectionEnds = map (Just . (.startDistance.getMeters)) (List.drop 1 sortedSections) <> [Nothing]
          List.zipWith (\section sectionEnd -> mkBreakupItem (mkStepFareCaption section.startDistance.getMeters sectionEnd) (mkValue $ highPrecMoneyToText section.perKmRate)) sortedSections sectionEnds

    mkAdditionalProgressiveBreakups det = do
      let perExtraKmFareSections = NE.nubBy (\x y -> x.perExtraKmRate == y.perExtraKmRate) $ NE.sortBy (comparing (.startDistance)) det.perExtraKmRateSections

          mkPerExtraKmFareItem section = do
            let perExtraKmFareCaption = show Tags.EXTRA_PER_KM_FARE
            mkBreakupItem perExtraKmFareCaption (mkValue $ highPrecMoneyToText section.perExtraKmRate)
          perExtraKmFareItems = mkPerExtraKmFareItem <$> toList perExtraKmFareSections

          perExtraKmStepFareItems = mkPerExtraKmStepFareItem [] (toList perExtraKmFareSections) det.baseDistance.getMeters

          perMinRateSections = List.sortBy (comparing (.rideDurationInMin)) $ maybe [] toList det.perMinRateSections
          perMinStepFareItems = mkPerMinStepFareItem [] perMinRateSections

          -- "1" = sections priced on the full ride duration, "0" = only on the traffic
          -- delay over the static duration; numeric so BAP estimate-breakup parsing keeps it.
          -- Omitted when the basis is unset — the UI then defaults to the traffic-delay copy.
          perMinRateDurationBasisItems =
            case (det.perMinRateDurationBasis, perMinRateSections) of
              (Just basis, _ : _) ->
                let basisValue = case basis of
                      FarePolicyD.TotalDuration -> "1"
                      FarePolicyD.TrafficDelayDuration -> "0"
                 in [mkBreakupItem (show Tags.PER_MINUTE_RATE_ON_FULL_RIDE_DURATION) (mkValue basisValue)]
              _ -> []

          baseDistanceCaption = show Tags.BASE_DISTANCE
          baseDistanceBreakup = mkBreakupItem baseDistanceCaption (mkValue $ show det.baseDistance)

          baseFareCaption = show Tags.BASE_FARE
          baseFareBreakup = mkBreakupItem baseFareCaption (mkValue $ show det.baseFare)

          pickupChargeCaption = show Tags.DEAD_KILOMETER_FARE
          pickupChargeBreakup = mkBreakupItem pickupChargeCaption (mkValue $ show det.deadKmFare)

      [baseDistanceBreakup, baseFareBreakup, pickupChargeBreakup]
        <> perExtraKmFareItems
        <> perExtraKmStepFareItems
        <> perMinStepFareItems
        <> perMinRateDurationBasisItems
        <> (waitingChargeBreakups det.waitingChargeInfo)
        <> (oldNightShiftChargeBreakups det.nightShiftCharge)
        <> (newNightShiftChargeBreakups det.nightShiftCharge)
      where
        mkPerExtraKmStepFareItem perExtraKmStepFareItems [] _ = perExtraKmStepFareItems
        mkPerExtraKmStepFareItem perExtraKmStepFareItems [s1] baseDistance = do
          let startDistance = s1.startDistance.getMeters + baseDistance
              perExtraKmStepFareCaption = show $ Tags.EXTRA_PER_KM_STEP_FARE startDistance Nothing
              perExtraKmStepFareItem = mkBreakupItem perExtraKmStepFareCaption (mkValue $ highPrecMoneyToText s1.perExtraKmRate)
          perExtraKmStepFareItems <> [perExtraKmStepFareItem]
        mkPerExtraKmStepFareItem perExtraKmStepFareItems (s1 : s2 : ss) baseDistance = do
          let startDistance = s1.startDistance.getMeters + baseDistance
              endDistance = s2.startDistance.getMeters + baseDistance
              perExtraKmStepFareCaption = show $ Tags.EXTRA_PER_KM_STEP_FARE startDistance (Just endDistance)
              perExtraKmStepFareItem = mkBreakupItem perExtraKmStepFareCaption (mkValue $ highPrecMoneyToText s1.perExtraKmRate)
          mkPerExtraKmStepFareItem (perExtraKmStepFareItems <> [perExtraKmStepFareItem]) (s2 : ss) baseDistance

        mkPerMinStepFareItem perMinStepFareItems [] = perMinStepFareItems
        mkPerMinStepFareItem perMinStepFareItems [fp1] = do
          let sectionStartDuration = fp1.rideDurationInMin
              perMinStepFareCaption = show $ Tags.PER_MINUTE_STEP_FARE sectionStartDuration Nothing
              perMinStepFareItem = mkBreakupItem perMinStepFareCaption (mkValue $ highPrecMoneyToText fp1.perMinRate.amount)
          perMinStepFareItems <> [perMinStepFareItem]
        mkPerMinStepFareItem perMinStepFareItems (fp1 : fp2 : fps) = do
          let sectionStartDuration = fp1.rideDurationInMin
              sectionEndDuration = fp2.rideDurationInMin
              perMinStepFareCaption = show $ Tags.PER_MINUTE_STEP_FARE sectionStartDuration (Just sectionEndDuration)
              perMinStepFareItem = mkBreakupItem perMinStepFareCaption (mkValue $ highPrecMoneyToText fp1.perMinRate.amount)
          mkPerMinStepFareItem (perMinStepFareItems <> [perMinStepFareItem]) (fp2 : fps)

    mkAdditionalSlabBreakups det = do
      let baseDistanceCaption = show Tags.BASE_DISTANCE
          baseDistanceBreakup = mkBreakupItem baseDistanceCaption (mkValue $ show det.startDistance)

          baseFareCaption = show Tags.BASE_FARE
          baseFareBreakup = mkBreakupItem baseFareCaption (mkValue $ show det.baseFare)

      [baseDistanceBreakup, baseFareBreakup]
        <> (platformFeeBreakups det.platformFeeInfo)
        <> (waitingChargeBreakups det.waitingChargeInfo)
        <> (oldNightShiftChargeBreakups det.nightShiftCharge)
        <> (newNightShiftChargeBreakups det.nightShiftCharge)

    mkAdditionalAmbulanceBreakups det = do
      let vehicleAgeSections = NE.sortBy (comparing (.vehicleAge.getMonths)) det.slabs
          perKmStepFareItems = mkPerKmStepFareItem [] (toList vehicleAgeSections)
          baseStepFareItems = mkBaseStepFareItem [] (toList vehicleAgeSections)
          baseStepDistanceItems = mkBaseStepDistanceItem [] (toList vehicleAgeSections)
          nightShiftFareItems = mkNightShiftStepFareItem [] (toList vehicleAgeSections)
          platformFeeItems = mkPlatformFeeStepFareItem [] (toList vehicleAgeSections)
          waitingChargeItems = mkWaitingChargeStepFareItem [] (toList vehicleAgeSections)

      perKmStepFareItems
        <> baseStepFareItems
        <> baseStepDistanceItems
        <> nightShiftFareItems
        <> platformFeeItems
        <> waitingChargeItems
      where
        mkPerKmStepFareItem perKmStepFareItems [] = perKmStepFareItems
        mkPerKmStepFareItem perKmStepFareItems [s1] = do
          let perKmStepFareItem = mkBreakupItem (show $ Tags.PER_KM_STEP_FARE s1.vehicleAge.getMonths Nothing) (mkValue $ highPrecMoneyToText s1.perKmRate)
          perKmStepFareItems <> [perKmStepFareItem]
        mkPerKmStepFareItem perKmStepFareItems (s1 : s2 : ss) = do
          let perKmStepFareItem = mkBreakupItem (show $ Tags.PER_KM_STEP_FARE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)) (mkValue $ highPrecMoneyToText s1.perKmRate)
          mkPerKmStepFareItem (perKmStepFareItems <> [perKmStepFareItem]) (s2 : ss)

        mkBaseStepFareItem baseStepFareItems [] = baseStepFareItems
        mkBaseStepFareItem baseStepFareItems [s1] = do
          let baseStepFareItem = mkBreakupItem (show $ Tags.BASE_STEP_FARE s1.vehicleAge.getMonths Nothing) (mkValue $ highPrecMoneyToText s1.baseFare)
          baseStepFareItems <> [baseStepFareItem]
        mkBaseStepFareItem baseStepFareItems (s1 : s2 : ss) = do
          let baseStepFareCaption = show $ Tags.BASE_STEP_FARE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)
              baseStepFareItem = mkBreakupItem baseStepFareCaption (mkValue $ highPrecMoneyToText s1.baseFare)
          mkBaseStepFareItem (baseStepFareItems <> [baseStepFareItem]) (s2 : ss)

        mkBaseStepDistanceItem baseStepDistanceItems [] = baseStepDistanceItems
        mkBaseStepDistanceItem baseStepDistanceItems [s1] = do
          let baseStepDistanceItem = mkBreakupItem (show $ Tags.BASE_STEP_DISTANCE s1.vehicleAge.getMonths Nothing) (mkValue $ show s1.baseDistance.getMeters)
          baseStepDistanceItems <> [baseStepDistanceItem]
        mkBaseStepDistanceItem baseStepDistanceItems (s1 : s2 : ss) = do
          let baseStepFareCaption = show $ Tags.BASE_STEP_DISTANCE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)
              baseStepDistanceItem = mkBreakupItem baseStepFareCaption (mkValue $ show s1.baseDistance.getMeters)
          mkBaseStepDistanceItem (baseStepDistanceItems <> [baseStepDistanceItem]) (s2 : ss)

        mkNightShiftStepFareItem nightShiftStepFareItems [] = nightShiftStepFareItems
        mkNightShiftStepFareItem nightShiftStepFareItems [s1] = do
          case s1.nightShiftCharge of
            Nothing -> nightShiftStepFareItems
            Just nightShiftCharge -> do
              let (mbNightShiftChargePercentage, mbConstantNightShiftCharge) = getNewNightShiftCharge nightShiftCharge
                  nightShiftPercentageStepFareItem = mkBreakupItem (show $ Tags.NIGHT_SHIFT_STEP_PERCENTAGE s1.vehicleAge.getMonths Nothing) . mkValue <$> mbNightShiftChargePercentage
                  nightShiftConstantStepFareItem = mkBreakupItem (show $ Tags.CONSTANT_NIGHT_SHIFT_STEP_CHARGE s1.vehicleAge.getMonths Nothing) . mkValue <$> mbConstantNightShiftCharge

              nightShiftStepFareItems <> catMaybes [nightShiftPercentageStepFareItem, nightShiftConstantStepFareItem]
        mkNightShiftStepFareItem nightShiftStepFareItems (s1 : s2 : ss) = do
          case s1.nightShiftCharge of
            Nothing -> nightShiftStepFareItems
            Just nightShiftCharge -> do
              let (mbNightShiftChargePercentage, mbConstantNightShiftCharge) = getNewNightShiftCharge nightShiftCharge
                  nightShiftPercentageStepFareItem = mkBreakupItem (show $ Tags.NIGHT_SHIFT_STEP_PERCENTAGE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)) . mkValue <$> mbNightShiftChargePercentage
                  nightShiftConstantStepFareItem = mkBreakupItem (show $ Tags.CONSTANT_NIGHT_SHIFT_STEP_CHARGE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)) . mkValue <$> mbConstantNightShiftCharge
              mkNightShiftStepFareItem (nightShiftStepFareItems <> catMaybes [nightShiftPercentageStepFareItem, nightShiftConstantStepFareItem]) (s2 : ss)

        mkPlatformFeeStepFareItem platformFeeStepFareItems [] = platformFeeStepFareItems
        mkPlatformFeeStepFareItem platformFeeStepFareItems [s1] = do
          case s1.platformFeeInfo of
            Nothing -> platformFeeStepFareItems
            Just platformFeeInfo -> do
              let (mbProgressivePlatformFee, mbConstantPlatformFee) = getPlatformFee platformFeeInfo

                  mbProgressivePlatformFeeStepFareItem = mkBreakupItem (show $ Tags.PLATFORM_FEE_STEP_FARE s1.vehicleAge.getMonths Nothing) . mkValue <$> mbProgressivePlatformFee
                  mbConstantPlatformFeeItem = mkBreakupItem (show $ Tags.CONSTANT_PLATFORM_FEE_STEP_FARE s1.vehicleAge.getMonths Nothing) . mkValue <$> mbConstantPlatformFee
                  mbPlatformFeeCgstItem = mkBreakupItem (show $ Tags.PLATFORM_FEE_CGST_STEP_FARE s1.vehicleAge.getMonths Nothing) (mkValue $ show platformFeeInfo.cgst)
                  mbPlatformFeeSgstItem = mkBreakupItem (show $ Tags.PLATFORM_FEE_SGST_STEP_FARE s1.vehicleAge.getMonths Nothing) (mkValue $ show platformFeeInfo.sgst)

              platformFeeStepFareItems <> catMaybes [mbProgressivePlatformFeeStepFareItem, mbConstantPlatformFeeItem, Just mbPlatformFeeCgstItem, Just mbPlatformFeeSgstItem]
        mkPlatformFeeStepFareItem platformFeeStepFareItems (s1 : s2 : ss) = do
          case s1.platformFeeInfo of
            Nothing -> platformFeeStepFareItems
            Just platformFeeInfo -> do
              let (mbProgressivePlatformFee, mbConstantPlatformFee) = getPlatformFee platformFeeInfo

                  mbProgressivePlatformFeeStepFareItem = mkBreakupItem (show $ Tags.PLATFORM_FEE_STEP_FARE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)) . mkValue <$> mbProgressivePlatformFee
                  mbConstantPlatformFeeItem = mkBreakupItem (show $ Tags.CONSTANT_PLATFORM_FEE_STEP_FARE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)) . mkValue <$> mbConstantPlatformFee
                  mbPlatformFeeCgstItem = mkBreakupItem (show $ Tags.PLATFORM_FEE_CGST_STEP_FARE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)) (mkValue $ show platformFeeInfo.cgst)
                  mbPlatformFeeSgstItem = mkBreakupItem (show $ Tags.PLATFORM_FEE_SGST_STEP_FARE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)) (mkValue $ show platformFeeInfo.sgst)

              mkPlatformFeeStepFareItem (platformFeeStepFareItems <> catMaybes [mbProgressivePlatformFeeStepFareItem, mbConstantPlatformFeeItem, Just mbPlatformFeeCgstItem, Just mbPlatformFeeSgstItem]) (s2 : ss)

        mkWaitingChargeStepFareItem waitingChargeStepFareItems [] = waitingChargeStepFareItems
        mkWaitingChargeStepFareItem waitingChargeStepFareItems [s1] = do
          case s1.waitingChargeInfo of
            Nothing -> waitingChargeStepFareItems
            Just waitingChargeInfo -> do
              let (_, mbWaitingChargePerMinFloat, mbConstantWaitingCharges) = getWaitingCharge waitingChargeInfo

                  mbWaitingChargePerMinFloatStepFareItem = mkBreakupItem (show $ Tags.WAITING_CHARGE_PER_MIN_STEP_FARE s1.vehicleAge.getMonths Nothing) . mkValue <$> mbWaitingChargePerMinFloat
                  mbConstantWaitingChargeStepFareItem = mkBreakupItem (show $ Tags.CONSTANT_WAITING_CHARGE_STEP_FARE s1.vehicleAge.getMonths Nothing) . mkValue <$> mbConstantWaitingCharges
                  freeWaitingTimeStepFareItem = mkBreakupItem (show $ Tags.FREE_WAITING_TIME_STEP_MINUTES s1.vehicleAge.getMonths Nothing) . mkValue . show $ waitingChargeInfo.freeWaitingTime.getMinutes

              waitingChargeStepFareItems <> catMaybes [mbWaitingChargePerMinFloatStepFareItem, mbConstantWaitingChargeStepFareItem, Just freeWaitingTimeStepFareItem]
        mkWaitingChargeStepFareItem waitingChargeStepFareItems (s1 : s2 : ss) = do
          case s1.waitingChargeInfo of
            Nothing -> waitingChargeStepFareItems
            Just waitingChargeInfo -> do
              let (_, mbWaitingChargePerMinFloat, mbConstantWaitingCharges) = getWaitingCharge waitingChargeInfo

                  mbWaitingChargePerMinFloatStepFareItem = mkBreakupItem (show $ Tags.WAITING_CHARGE_PER_MIN_STEP_FARE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)) . mkValue <$> mbWaitingChargePerMinFloat
                  mbConstantWaitingChargeStepFareItem = mkBreakupItem (show $ Tags.CONSTANT_WAITING_CHARGE_STEP_FARE s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)) . mkValue <$> mbConstantWaitingCharges
                  freeWaitingTimeStepFareItem = mkBreakupItem (show $ Tags.FREE_WAITING_TIME_STEP_MINUTES s1.vehicleAge.getMonths (Just s2.vehicleAge.getMonths)) . mkValue . show $ waitingChargeInfo.freeWaitingTime.getMinutes

              mkWaitingChargeStepFareItem (waitingChargeStepFareItems <> catMaybes [mbWaitingChargePerMinFloatStepFareItem, mbConstantWaitingChargeStepFareItem, Just freeWaitingTimeStepFareItem]) (s2 : ss)

    platformFeeBreakups Nothing = []
    platformFeeBreakups (Just platformFeeInfo) = do
      let (mbProgressivePlatformFee, mbConstantPlatformFee) = getPlatformFee platformFeeInfo

          mbProgressivePlatformFeeCaption = show Tags.PROGRESSIVE_PLATFORM_CHARGE
          mbProgressivePlatformFeeItem = mkBreakupItem mbProgressivePlatformFeeCaption . mkValue <$> mbProgressivePlatformFee

          mbConstantPlatformFeeCation = show Tags.CONSTANT_PLATFORM_CHARGE
          mbConstantPlatformFeeItem = mkBreakupItem mbConstantPlatformFeeCation . mkValue <$> mbConstantPlatformFee

          mbPlatformFeeCgstCation = show Tags.PLATFORM_FEE_CGST
          mbPlatformFeeCgstItem = mkBreakupItem mbPlatformFeeCgstCation (mkValue $ show platformFeeInfo.cgst)

          mbPlatformFeeSgstCation = show Tags.PLATFORM_FEE_SGST
          mbPlatformFeeSgstItem = mkBreakupItem mbPlatformFeeSgstCation (mkValue $ show platformFeeInfo.sgst)

      catMaybes [mbProgressivePlatformFeeItem, mbConstantPlatformFeeItem, Just mbPlatformFeeCgstItem, Just mbPlatformFeeSgstItem]

    waitingChargeBreakups Nothing = []
    waitingChargeBreakups (Just waitingChargeInfo) = do
      let (mbWaitingChargePerMin, mbWaitingChargePerMinFloat, mbConstantWaitingCharges) = getWaitingCharge waitingChargeInfo

          waitingOrPickupChargesCaption = show Tags.WAITING_OR_PICKUP_CHARGES -- TODO :: To be deprecated
          mbWaitingOrPickupChargesItem = mkBreakupItem waitingOrPickupChargesCaption . mkValue <$> mbConstantWaitingCharges

          mbWaitingChargePerMinCaption = show Tags.WAITING_CHARGE_PER_MIN
          mbWaitingChargePerMinItem = mkBreakupItem mbWaitingChargePerMinCaption . mkValue <$> mbWaitingChargePerMin

          mbWaitingChargePerMinFloatCaption = show Tags.WAITING_CHARGE_RATE_PER_MIN
          mbWaitingChargePerMinFloatItem = mkBreakupItem mbWaitingChargePerMinFloatCaption . mkValue <$> mbWaitingChargePerMinFloat

          mbConstantWaitingChargeCaption = show Tags.CONSTANT_WAITING_CHARGE
          mbConstantWaitingChargeItem = mkBreakupItem mbConstantWaitingChargeCaption . mkValue <$> mbConstantWaitingCharges

          freeWaitingTimeCation = show Tags.FREE_WAITING_TIME_IN_MINUTES
          freeWaitingTimeItem = mkBreakupItem freeWaitingTimeCation . mkValue . show $ waitingChargeInfo.freeWaitingTime.getMinutes

      catMaybes [mbWaitingOrPickupChargesItem, mbWaitingChargePerMinItem, mbWaitingChargePerMinFloatItem, mbConstantWaitingChargeItem, Just freeWaitingTimeItem]

    oldNightShiftChargeBreakups nightShiftChargeInfo = do
      let getNightShiftChargeValue (FarePolicyD.ProgressiveNightShiftCharge a) = highPrecMoneyToText $ toHighPrecMoney a -- fix from customer side first
          getNightShiftChargeValue (FarePolicyD.ConstantNightShiftCharge a) = show a

      let oldNightShiftCharge = getNightShiftChargeValue <$> nightShiftChargeInfo
          oldNightShiftChargeCaption = show Tags.NIGHT_SHIFT_CHARGE
          oldNightShiftChargeItem = mkBreakupItem oldNightShiftChargeCaption . mkValue <$> oldNightShiftCharge

      catMaybes [oldNightShiftChargeItem]

    newNightShiftChargeBreakups Nothing = []
    newNightShiftChargeBreakups (Just nightShiftChargeInfo) = do
      let (mbNightShiftChargePercentage, mbConstantNightShiftCharge) = getNewNightShiftCharge nightShiftChargeInfo

          mbNightShiftChargePercentageCaption = show Tags.NIGHT_SHIFT_CHARGE_PERCENTAGE
          mbNightShiftChargePercentageItem = mkBreakupItem mbNightShiftChargePercentageCaption . mkValue <$> mbNightShiftChargePercentage

          mbConstantNightShiftChargeCaption = show Tags.CONSTANT_NIGHT_SHIFT_CHARGE
          mbConstantNightShiftChargeItem = mkBreakupItem mbConstantNightShiftChargeCaption . mkValue <$> mbConstantNightShiftCharge

      catMaybes [mbNightShiftChargePercentageItem, mbConstantNightShiftChargeItem]

    getNewNightShiftCharge nightShiftCharge =
      nightShiftCharge & \case
        FarePolicyD.ProgressiveNightShiftCharge a -> (Just $ show ((a - 1) * 100), Nothing)
        FarePolicyD.ConstantNightShiftCharge a -> (Nothing, Just $ show a)

    getWaitingCharge waitingChargeInfo =
      waitingChargeInfo.waitingCharge & \case
        FarePolicyD.PerMinuteWaitingCharge hpm -> (Just $ highPrecMoneyToText hpm, Just $ show hpm, Nothing)
        FarePolicyD.ConstantWaitingCharge mo -> (Nothing, Nothing, Just $ show mo)

    getPlatformFee platformFeeInfo =
      platformFeeInfo.platformFeeCharge & \case
        FarePolicyD.ProgressivePlatformFee ppf -> (Just $ show ppf, Nothing)
        FarePolicyD.ConstantPlatformFee cpf -> (Nothing, Just $ show cpf)

    mkDriverExtraFeeBoundsMinFeeItem driverExtraFeeBoundsMinFeeItems [] _ = driverExtraFeeBoundsMinFeeItems
    mkDriverExtraFeeBoundsMinFeeItem driverExtraFeeBoundsMinFeeItems [s1] startDistance = do
      let driverExtraFeeBoundMinFeeCaption = show $ Tags.DRIVER_EXTRA_FEE_BOUNDS_STEP_MIN_FEE startDistance Nothing
          driverExtraFeeBoundMinFeeItem = mkBreakupItem driverExtraFeeBoundMinFeeCaption (mkValue $ highPrecMoneyToText s1.minFee)
      driverExtraFeeBoundsMinFeeItems <> [driverExtraFeeBoundMinFeeItem]
    mkDriverExtraFeeBoundsMinFeeItem driverExtraFeeBoundsMinFeeItems (s1 : s2 : ss) startDistance = do
      let driverExtraFeeBoundMinFeeCaption = show $ Tags.DRIVER_EXTRA_FEE_BOUNDS_STEP_MIN_FEE startDistance (Just s2.startDistance.getMeters)
          driverExtraFeeBoundMinFeeItem = mkBreakupItem driverExtraFeeBoundMinFeeCaption (mkValue $ highPrecMoneyToText s1.minFee)
      mkDriverExtraFeeBoundsMinFeeItem (driverExtraFeeBoundsMinFeeItems <> [driverExtraFeeBoundMinFeeItem]) (s2 : ss) s2.startDistance.getMeters

    mkDriverExtraFeeBoundsMaxFeeItem driverExtraFeeBoundsMaxFeeItems [] _ = driverExtraFeeBoundsMaxFeeItems
    mkDriverExtraFeeBoundsMaxFeeItem driverExtraFeeBoundsMaxFeeItems [s1] startDistance = do
      let driverExtraFeeBoundMaxFeeCaption = show $ Tags.DRIVER_EXTRA_FEE_BOUNDS_STEP_MAX_FEE startDistance Nothing
          driverExtraFeeBoundMaxFeeItem = mkBreakupItem driverExtraFeeBoundMaxFeeCaption (mkValue $ highPrecMoneyToText s1.maxFee)
      driverExtraFeeBoundsMaxFeeItems <> [driverExtraFeeBoundMaxFeeItem]
    mkDriverExtraFeeBoundsMaxFeeItem driverExtraFeeBoundsMaxFeeItems (s1 : s2 : ss) startDistance = do
      let driverExtraFeeBoundMaxFeeCaption = show $ Tags.DRIVER_EXTRA_FEE_BOUNDS_STEP_MAX_FEE startDistance (Just s2.startDistance.getMeters)
          driverExtraFeeBoundMaxFeeItem = mkBreakupItem driverExtraFeeBoundMaxFeeCaption (mkValue $ highPrecMoneyToText s1.maxFee)
      mkDriverExtraFeeBoundsMaxFeeItem (driverExtraFeeBoundsMaxFeeItems <> [driverExtraFeeBoundMaxFeeItem]) (s2 : ss) s2.startDistance.getMeters

utcToIst :: Minutes -> UTCTime -> LocalTime
utcToIst timeZoneDiff utcTime = utcToLocalTime (minutesToTimeZone timeZoneDiff.getMinutes) utcTime -- IST is UTC + 5:30

minutesToText :: Maybe Minutes -> Maybe Text
minutesToText mbMinutes = case mbMinutes of
  Just minutes -> Just $ show minutes.getMinutes
  _ -> Nothing

localTimeToDayOfWeekAndHour :: LocalTime -> (DayOfWeek, Int)
localTimeToDayOfWeekAndHour localTime =
  let (year, month, day) = toGregorian $ localDay localTime
      (_, _, dayOfWeekNum) = toWeekDate $ fromGregorian year month day
      dayWeek = toEnum dayOfWeekNum :: DayOfWeek
      hourOfDay = todHour $ localTimeOfDay localTime
   in (dayWeek, hourOfDay)

-- | A cluster MGET with the behaviour the single-key 'Hedis.get' has: while
-- 'hedisMigrationStage' is on, a key the cluster did not return is looked up in standalone
-- Redis, where data not migrated yet still lives. The batch alone reads the cluster only.
-- A value that is there but does not decode is logged and deleted (as 'Hedis.get' does), and
-- is not looked up in standalone: the cluster has the key, so a standalone copy would be stale.
-- This reads the raw bytes ('Hedis.mGetClusterRaw') because 'Hedis.mGetClusterWithKeys' drops
-- undecodable values without deleting them, which makes them look missing.
mGetClusterWithMigrationFallback :: (FromJSON a, MonadFlow m, CacheFlow m r) => [Text] -> m (Map.Map Text a)
mGetClusterWithMigrationFallback keys = Hedis.withCrossAppRedis $ do
  raw <- zip keys . V.toList <$> Hedis.mGetClusterRaw keys
  decoded <- forM [(k, bs) | (k, Just bs) <- raw] $ \(k, bs) -> case A.eitherDecodeStrict bs of
    Right v -> pure (Just (k, v))
    Left err -> do
      logError $ "dynamic_pricing: value of Redis key " <> k <> " did not decode (" <> T.pack err <> "); deleting it"
      Hedis.del k
      pure Nothing
  let fromCluster = Map.fromList (catMaybes decoded)
  migrating <- asks (.hedisMigrationStage)
  let missing = [k | (k, Nothing) <- raw]
  if migrating && not (null missing)
    then (fromCluster <>) . Map.fromList <$> Hedis.mGetStandaloneWithKeys missing
    else pure fromCluster

-- | Congestion multipliers are pre-aggregated averages written by the
-- CongestionChargeAvg allocator job. Each of current and past resolves to the
-- most specific level that has a value: geohash+distanceBin -> geohash -> city.
-- All six keys plus the rain key are read in one multi-key round trip
-- ('Hedis.mGetClusterWithKeys' pipelines one MGET per cluster slot) and the
-- first present value is then picked in that same order.
getCongestionAndRain ::
  (MonadFlow m, CacheFlow m r) =>
  Text ->
  Text ->
  Text ->
  m (Maybe Double, Maybe Double, Maybe Text)
getCongestionAndRain geohash distanceBin cityId = do
  let currentKeys =
        [ mkCongestionKeyWithGeohashAndDistanceBin geohash distanceBin,
          mkCongestionKeyWithGeohash geohash,
          mkCongestionKeyWithCity cityId
        ]
      pastKeys =
        [ mkCongestionKeyWithGeohashAndDistanceBinPast geohash distanceBin,
          mkCongestionKeyWithGeohashPast geohash,
          mkCongestionKeyWithCityPast cityId
        ]
      rainKey = mkRainStatusKey geohash
  -- The congestion and rain values have different types, so read them as raw JSON
  -- values and decode each by its own type below.
  found <- mGetClusterWithMigrationFallback @A.Value (currentKeys <> pastKeys <> [rainKey])
  (,,) <$> firstDecoded found currentKeys <*> firstDecoded found pastKeys <*> firstDecoded found [rainKey]

-- | The first of the keys, in order, whose value decodes as the wanted type. Like 'Hedis.get', a
-- value that is there but does not decode is logged and deleted, and the next key is tried.
firstDecoded :: (FromJSON a, MonadFlow m, CacheFlow m r) => Map.Map Text A.Value -> [Text] -> m (Maybe a)
firstDecoded _ [] = pure Nothing
firstDecoded found (k : ks) = case Map.lookup k found of
  Nothing -> firstDecoded found ks
  Just v -> case A.fromJSON v of
    A.Success decoded -> pure (Just decoded)
    A.Error err -> do
      logError $ "dynamic_pricing: value of Redis key " <> k <> " did not decode (" <> T.pack err <> "); deleting it"
      Hedis.withCrossAppRedis (Hedis.del k)
      firstDecoded found ks

-- | All Redis-derived inputs (plus the random toss) that the dynamic-pricing
-- logic consumes. congestion / rain / toss are independent of vehicleCategory;
-- QAR and supply-demand are keyed by it. Splitting the fetch this way lets the
-- search path resolve the shared part once and the per-category part once per
-- distinct vehicleCategory, instead of re-hitting Redis for every service tier.
data DynamicPricingInputs = DynamicPricingInputs
  { actualQAR :: Maybe Double,
    actualQARPast :: Maybe Double,
    actualQARToLoc :: Maybe Double,
    actualQARToLocPast :: Maybe Double,
    mbSupplyDemandRatioFromLoc :: Maybe Double,
    mbSupplyDemandRatioToLoc :: Maybe Double,
    congestionMultiplier :: Maybe Double,
    congestionMultiplierPast :: Maybe Double,
    mbRainStatus :: Maybe Text,
    toss :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON)

-- | How a search relates to the dynamic-pricing inputs of the customer intent it belongs to.
--
-- A walk-and-save shadow moves the drop, and half these inputs are read from Redis keys
-- derived from the drop -- supplyDemandRatioToLoc and the drop-side QAR. Left to itself a
-- shadow can be charged congestion the customer's own search was not, on a shorter ride,
-- which reads to the customer as the suggestion inventing a surcharge.
--
-- Deliberately asymmetric. The customer's own search always prices on its own inputs and
-- merely publishes them; only a shadow consumes. Sharing one key symmetrically would let a
-- shadow that happened to arrive first decide the price of the real ride -- making the
-- actual journey dearer because we offered a suggestion, which is far worse than the
-- inconsistency being fixed.
data DpInputsSharing
  = -- | The customer's own search: compute, then publish under its own transaction id.
    PublishDpInputs Text
  | -- | A shadow: reuse what the search named here published.
    ConsumeDpInputs Text

dynamicPricingInputsKey :: Text -> Text
dynamicPricingInputsKey transactionId = "dpInputs:txn:" <> transactionId

-- Held for the life of a search: congestion moves with real demand, so this must not
-- outlive the search whose price it is fixing.
dynamicPricingInputsTtl :: Int
dynamicPricingInputsTtl = 1800

-- The parent and its shadows are dispatched together, so a shadow can arrive while the
-- parent is still computing. Wait briefly rather than racing it.
dynamicPricingInputsWaitAttempts :: Int
dynamicPricingInputsWaitAttempts = 10

dynamicPricingInputsWaitIntervalMicros :: Int
dynamicPricingInputsWaitIntervalMicros = 100000

-- vehicleCategory-independent inputs: congestion (geohash+distanceBin), rain
-- (geohash) and the per-request random toss. Fetched once per search.
fetchSharedDynamicPricingInputs ::
  (MonadFlow m, CacheFlow m r) =>
  Text ->
  Text ->
  Text ->
  m (Maybe Double, Maybe Double, Maybe Text, Int)
fetchSharedDynamicPricingInputs geohash distanceBin cityId = do
  (congestionMultiplier, congestionMultiplierPast, mbRainStatus) <- getCongestionAndRain geohash distanceBin cityId
  toss <- getRandomInRange (1, 100 :: Int)
  pure (congestionMultiplier, congestionMultiplierPast, mbRainStatus, toss)

data DropQARConfig = DropQARConfig
  { dropLocation :: LatLong,
    dropRadius :: Double
  }
  deriving (Generic, Show)

mkDropQARConfig :: TransporterConfig -> Maybe LatLong -> Maybe DropQARConfig
mkDropQARConfig transporterConfig mbToLocation
  | transporterConfig.isDropLocQARCalEnabled == Just True =
    mbToLocation <&> \dropLocation ->
      DropQARConfig {dropLocation, dropRadius = fromMaybe (fromMaybe 5.0 transporterConfig.qarCalRadiusInKm) transporterConfig.dropQarCalRadiusInKm}
  | otherwise = Nothing

-- vehicleCategory-dependent inputs: QAR (pickup and, when configured, drop) and the supply-demand ratios.
fetchCategoryDynamicPricingInputs ::
  (MonadFlow m, CacheFlow m r) =>
  UTCTime ->
  LatLong ->
  Double ->
  Maybe DropQARConfig ->
  Text ->
  Maybe Text ->
  Int ->
  Text ->
  Maybe DVC.VehicleCategory ->
  m (Maybe Double, Maybe Double, Maybe Double, Maybe Double, Maybe Double, Maybe Double)
fetchCategoryDynamicPricingInputs now location radius mbDropQARConfig geohash mbToLocGeohash distance cityId vehicleCategory = do
  (actualQAR, actualQARPast) <- getActualQAR now vehicleCategory location radius distance (Just cityId)
  (actualQARToLoc, actualQARToLocPast) <-
    maybe (pure (Nothing, Nothing)) (\cfg -> getActualQAR now vehicleCategory cfg.dropLocation cfg.dropRadius distance Nothing) mbDropQARConfig
  -- Both supply-demand ratios in one multi-key read.
  let fromKey = mkSupplyDemandRatioKeyWithGeohash geohash vehicleCategory
      toKey = (\g -> mkSupplyDemandRatioKeyWithGeohash g vehicleCategory) <$> mbToLocGeohash
  supplyDemand <- mGetClusterWithMigrationFallback @Double (fromKey : maybeToList toKey)
  let mbSupplyDemandRatioFromLoc = Map.lookup fromKey supplyDemand
      mbSupplyDemandRatioToLoc = toKey >>= (`Map.lookup` supplyDemand)
  pure (actualQAR, actualQARPast, actualQARToLoc, actualQARToLocPast, mbSupplyDemandRatioFromLoc, mbSupplyDemandRatioToLoc)

mkDynamicPricingInputs ::
  (Maybe Double, Maybe Double, Maybe Text, Int) ->
  (Maybe Double, Maybe Double, Maybe Double, Maybe Double, Maybe Double, Maybe Double) ->
  DynamicPricingInputs
mkDynamicPricingInputs (congestionMultiplier, congestionMultiplierPast, mbRainStatus, toss) (actualQAR, actualQARPast, actualQARToLoc, actualQARToLocPast, mbSupplyDemandRatioFromLoc, mbSupplyDemandRatioToLoc) =
  DynamicPricingInputs {..}

-- Single-vehicleCategory resolution, used on the single-tier (endRide / quote)
-- paths where there is nothing to dedup against.
resolveDynamicPricingInputs ::
  (MonadFlow m, CacheFlow m r) =>
  UTCTime ->
  LatLong ->
  Double ->
  Maybe DropQARConfig ->
  Text ->
  Maybe Text ->
  Int ->
  Text ->
  Maybe DVC.VehicleCategory ->
  m DynamicPricingInputs
resolveDynamicPricingInputs now location radius mbDropQARConfig geohash mbToLocGeohash distance cityId vehicleCategory = do
  shared <- fetchSharedDynamicPricingInputs geohash (getDistanceBin distance) cityId
  categoryInputs <- fetchCategoryDynamicPricingInputs now location radius mbDropQARConfig geohash mbToLocGeohash distance cityId vehicleCategory
  pure $ mkDynamicPricingInputs shared categoryInputs

-- Deduped resolution for a whole search: the shared part is fetched once and
-- the per-category part once per distinct vehicleCategory. The result is a
-- lookup list passed into 'getCongestionChargeMultiplierFromModel'' per tier.

-- | Polls for the parent's published inputs. Bounded: a shadow must not hold the provider
-- response open waiting on a search that may never publish.
waitForPublishedDpInputs ::
  (MonadFlow m, CacheFlow m r) =>
  Text ->
  Int ->
  m (Maybe [(Maybe DVC.VehicleCategory, DynamicPricingInputs)])
waitForPublishedDpInputs parentTxnId attemptsLeft
  | attemptsLeft <= 0 = pure Nothing
  | otherwise =
    Hedis.withCrossAppRedis (Hedis.safeGet (dynamicPricingInputsKey parentTxnId)) >>= \case
      Just inputs -> pure (Just inputs)
      Nothing -> do
        liftIO $ Control.Concurrent.threadDelay dynamicPricingInputsWaitIntervalMicros
        waitForPublishedDpInputs parentTxnId (attemptsLeft - 1)

buildDynamicPricingInputs ::
  (MonadFlow m, Forkable m, CacheFlow m r) =>
  UTCTime ->
  LatLong ->
  Double ->
  Maybe DropQARConfig ->
  Text ->
  Maybe Text ->
  Int ->
  Text ->
  [Maybe DVC.VehicleCategory] ->
  m [(Maybe DVC.VehicleCategory, DynamicPricingInputs)]
buildDynamicPricingInputs now location radius mbDropQARConfig geohash mbToLocGeohash distance cityId vehicleCategories = do
  -- The shared part and every category's part are independent Redis reads: run them
  -- together. 'mapConcurrently' would silently drop a branch that threw, so each branch is
  -- awaited here and a failed one is turned back into an error that carries its cause,
  -- rather than pricing on partial inputs.
  let categories = List.nub vehicleCategories
      fetchPart = \case
        Nothing -> Left <$> fetchSharedDynamicPricingInputs geohash (getDistanceBin distance) cityId
        Just vehicleCategory -> Right . (vehicleCategory,) <$> fetchCategoryDynamicPricingInputs now location radius mbDropQARConfig geohash mbToLocGeohash distance cityId vehicleCategory
  awaitables <- mapM (awaitableFork "buildDynamicPricingInputs" . fetchPart) (Nothing : map Just categories)
  results <- mapM (L.await Nothing) awaitables
  let failures = lefts results
      parts = rights results
      shareds = lefts parts
      categoryInputs = rights parts
  unless (null failures) $
    throwError $ InternalError $ "buildDynamicPricingInputs: a dynamic pricing input fetch failed: " <> T.intercalate "; " (map (T.pack . show) failures)
  case shareds of
    [shared] | List.length categoryInputs == List.length categories -> pure $ map (\(vehicleCategory, categoryInput) -> (vehicleCategory, mkDynamicPricingInputs shared categoryInput)) categoryInputs
    _ -> throwError $ InternalError "buildDynamicPricingInputs: the dynamic pricing inputs came back incomplete"

-- | Phase-4 surge entrypoint (docs/backend/design/fare-policy-revamp-plan.md): an ACTIVE
-- typed SurgeConfig for (city, tier) replaces the json-logic path entirely; a
-- SHADOW config evaluates on live traffic and only logs its outcome
-- (SURGE_SHADOW_EVAL). With neither, this is a plain passthrough to the
-- json-logic worker below.
getCongestionChargeMultiplierFromModel' ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m,
    ClickhouseFlow m r
  ) =>
  PrefetchedPricingReads ->
  Maybe DynamicPricingInputs ->
  Maybe DropQARConfig ->
  Seconds ->
  Maybe LatLong ->
  Maybe Text ->
  Maybe Text ->
  ServiceTierType ->
  Maybe DVC.VehicleCategory ->
  Maybe Meters ->
  Maybe Seconds ->
  Maybe Bool ->
  Maybe Double ->
  Maybe Text ->
  Maybe Int ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Seconds ->
  Maybe Seconds ->
  Maybe DTC.TripCategory ->
  Maybe Text ->
  Maybe SL.Area ->
  Maybe Bool ->
  m (Maybe CongestionChargeDetailsModel)
getCongestionChargeMultiplierFromModel' prefetchedReads mbDpInputs mbDropQARConfig timeDiffFromUtc mbFromLocation mbFromLocGeohash toLocGeohash serviceTier vehicleCategory mbDistance mbDuration dpQarEnabled radius' mbSpecialLocName mbDynamicPricingLogicVersion merchantOperatingCityId mbEstimatedDuration mbActualDuration mbTripCategory mbPricingContextId mbArea mbUseSurgeConfigPricing = do
  localTime <- getLocalCurrentTime timeDiffFromUtc
  surgeConfigs <- SSC.findConfigsForPricing merchantOperatingCityId serviceTier localTime
  -- Per-transaction version pin: once a transaction is priced by surge version
  -- N, every later evaluation of the SAME transaction — cache-miss
  -- re-resolution at select, end-ride recompute — replays version N with fresh
  -- signals (mirroring how mbDpVersion pins the json-logic rule version).
  -- Activating or rolling back a config therefore only affects NEW searches.
  mbPinnedVersion <- case mbPricingContextId of
    Just ctxId -> Hedis.withCrossAppRedis (Hedis.safeGet (surgePinKey ctxId serviceTier))
    Nothing -> pure Nothing
  mbPinnedConfig <- case mbPinnedVersion of
    Nothing -> pure Nothing
    Just (pinnedVersion :: Int) ->
      if Just pinnedVersion == ((.version) <$> surgeConfigs.activeConfig)
        then pure surgeConfigs.activeConfig
        else do
          allConfigs <- CQSC.findAllByCityAndServiceTier merchantOperatingCityId serviceTier
          case find (\c -> c.version == pinnedVersion) allConfigs of
            Just c -> pure (Just c)
            Nothing -> do
              logWarning $ "SURGE_PIN_MISSING: pinned surge version " <> show pinnedVersion <> " not found for city " <> merchantOperatingCityId.getId <> " tier " <> show serviceTier
              pure surgeConfigs.activeConfig
  -- Re-pricing (mbActualDuration set) may ONLY use the pinned version: a ride
  -- priced by json-logic or static before activation must not be surged at
  -- end-ride, and a surge ride keeps the version that priced it. Initial
  -- pricing uses pin-or-current-active. Shadow runs on initial pricing only.
  --
  -- The transporter config's useSurgeConfigPricing is the engine switch for
  -- INITIAL pricing: off/absent keeps the json-logic path and ignores ACTIVE
  -- tables (so a table can be activated before the city is cut over); on uses
  -- the surge table only — no table or no matching row falls back to STATIC,
  -- never to json-logic. Pins and shadow evaluation are unaffected by it.
  let surgeEngineOn = mbUseSurgeConfigPricing == Just True
      isRepricing = isJust mbActualDuration
      mbEffectiveActive =
        if isRepricing
          then mbPinnedConfig
          else mbPinnedConfig <|> (if surgeEngineOn then surgeConfigs.activeConfig else Nothing)
      mbShadowConfigToRun = if isRepricing then Nothing else surgeConfigs.shadowConfig
  case (mbEffectiveActive, mbShadowConfigToRun) of
    (Nothing, Nothing)
      | surgeEngineOn && not isRepricing -> pure Nothing -- surge engine, no table: static
      | otherwise -> runWorker mbDpInputs
    _ -> do
      -- resolve signals once; the resolved inputs are reused by the logic path
      mbInputs <- case (mbDpInputs, mbFromLocation, mbFromLocGeohash, mbDistance) of
        (Just inputs, _, _, _) -> pure (Just inputs)
        (Nothing, Just fromLocation, Just fromLocGeohash, Just (Meters d)) -> do
          now <- getCurrentTime
          Just <$> resolveDynamicPricingInputs now fromLocation (fromMaybe 5.0 radius') mbDropQARConfig fromLocGeohash toLocGeohash d merchantOperatingCityId.getId vehicleCategory
        _ -> pure Nothing
      let surgeSignals =
            SSC.SurgeSignals
              { qar = mbInputs >>= (.actualQAR),
                supplyDemandRatio = mbInputs >>= (.mbSupplyDemandRatioFromLoc),
                distanceKm = (\(Meters d) -> d `div` 1000) <$> mbDistance,
                -- actual duration wins on end-ride recompute (same-version pin +
                -- fresh actuals, mirroring the json-logic path); estimate otherwise
                durationMinutes = (\(Seconds s) -> s `div` 60) <$> (mbActualDuration <|> mbEstimatedDuration),
                dropQar = mbInputs >>= (.actualQARToLoc),
                rainStatus = mbInputs >>= (.mbRainStatus),
                area = mbArea
              }
          mbShadowOutcome = mbShadowConfigToRun >>= \cfg -> SSC.evaluateSurgeConfig cfg surgeSignals
          shadowMultiplier = mbShadowOutcome >>= (.multiplier)
          shadowVersion = (.version) <$> mbShadowConfigToRun
          attachShadow model = model {shadowSurgeMultiplier = shadowMultiplier, shadowSurgeVersion = shadowVersion}
      whenJust mbShadowConfigToRun $ \shadowCfg ->
        logInfo $ "SURGE_SHADOW_EVAL: city " <> merchantOperatingCityId.getId <> " tier " <> show serviceTier <> " v" <> show shadowCfg.version <> " signals " <> show surgeSignals <> " outcome " <> show mbShadowOutcome
      case mbEffectiveActive of
        Nothing -> do
          -- under the surge engine the applied path with no table is STATIC —
          -- the worker must not run — but the shadow outcome still persists
          result <-
            if surgeEngineOn && not isRepricing
              then pure Nothing
              else runWorker (mbInputs <|> mbDpInputs)
          -- shadow-only city: persist the candidate outcome on the estimate even
          -- when the logic path returned nothing, so comparison stays complete
          case result of
            Just model -> pure (Just (attachShadow model))
            Nothing
              | isJust mbShadowConfigToRun ->
                pure $
                  Just $
                    attachShadow
                      CongestionChargeDetailsModel
                        { dpVersion = Nothing,
                          mbSupplyDemandRatioToLoc = mbInputs >>= (.mbSupplyDemandRatioToLoc),
                          mbSupplyDemandRatioFromLoc = mbInputs >>= (.mbSupplyDemandRatioFromLoc),
                          congestionChargePerMin = Nothing,
                          smartTipSuggestion = Nothing,
                          smartTipReason = Nothing,
                          mbActualQARFromLocGeohash = mbInputs >>= (.actualQAR),
                          mbActualQARCity = Nothing,
                          congestionChargeData = mkCongestionChargeData mbInputs,
                          driverExtraFeeBounds = Nothing,
                          congestionChargeMultiplier = Nothing,
                          shadowSurgeMultiplier = Nothing,
                          shadowSurgeVersion = Nothing
                        }
              | otherwise -> pure Nothing
        Just activeCfg -> do
          -- pin this transaction to the version that priced it (initial pricing only)
          whenJust mbPricingContextId $ \ctxId ->
            when (isNothing mbPinnedVersion && not isRepricing) $
              Hedis.withCrossAppRedis $ Hedis.setExp (surgePinKey ctxId serviceTier) activeCfg.version surgePinTtlSeconds
          let mbOutcome = SSC.evaluateSurgeConfig activeCfg surgeSignals
          logInfo $ "SURGE_ACTIVE_EVAL: city " <> merchantOperatingCityId.getId <> " tier " <> show serviceTier <> " v" <> show activeCfg.version <> " signals " <> show surgeSignals <> " outcome " <> show mbOutcome
          return $
            Just $
              CongestionChargeDetailsModel
                { dpVersion = Just ("SurgeConfig:v" <> T.pack (show activeCfg.version)),
                  mbSupplyDemandRatioToLoc = mbInputs >>= (.mbSupplyDemandRatioToLoc),
                  mbSupplyDemandRatioFromLoc = mbInputs >>= (.mbSupplyDemandRatioFromLoc),
                  congestionChargePerMin = mbOutcome >>= (.perMinCharge),
                  smartTipSuggestion = Nothing,
                  smartTipReason = Nothing,
                  mbActualQARFromLocGeohash = mbInputs >>= (.actualQAR),
                  mbActualQARCity = Nothing,
                  congestionChargeData = mkCongestionChargeData mbInputs,
                  driverExtraFeeBounds = Nothing,
                  congestionChargeMultiplier =
                    (mbOutcome >>= (.multiplier)) <&> \m ->
                      if activeCfg.applyOnExtraDistanceOnly then FarePolicyD.ExtraDistanceFare m else FarePolicyD.BaseFareAndExtraDistanceFare m,
                  shadowSurgeMultiplier = shadowMultiplier,
                  shadowSurgeVersion = shadowVersion
                }
  where
    runWorker inputs = runDynamicPricingLogic' prefetchedReads.dynamicPricingLogics inputs mbDropQARConfig timeDiffFromUtc mbFromLocation mbFromLocGeohash toLocGeohash serviceTier vehicleCategory mbDistance mbDuration dpQarEnabled radius' mbSpecialLocName mbDynamicPricingLogicVersion merchantOperatingCityId mbEstimatedDuration mbActualDuration mbTripCategory
    mkCongestionChargeData mbInputs =
      FarePolicyD.CongestionChargeData
        { mbActualQARFromLocGeohashPast = mbInputs >>= (.actualQARPast),
          mbActualQARFromLocGeohashDistance = Nothing,
          mbActualQARFromLocGeohashDistancePast = Nothing,
          mbActualQARCityPast = Nothing,
          mbCongestionFromLocGeohash = mbInputs >>= (.congestionMultiplier),
          mbCongestionFromLocGeohashPast = mbInputs >>= (.congestionMultiplierPast),
          mbCongestionFromLocGeohashDistance = Nothing,
          mbCongestionFromLocGeohashDistancePast = Nothing,
          mbCongestionCity = Nothing,
          mbCongestionCityPast = Nothing
        }

-- | Version numbers are counted per service tier, so the pin is keyed by tier:
-- a tier must only ever replay a version that it priced itself.
surgePinKey :: Text -> ServiceTierType -> Text
surgePinKey ctxId serviceTier = "driver-offer:SurgeConfig:Pin:" <> ctxId <> ":" <> show serviceTier

-- | Must outlive the longest search -> end-ride span (scheduled bookings can be
-- placed days ahead); expiry means end-ride recompute silently falls back to
-- the json-logic path instead of the version that priced the search.
surgePinTtlSeconds :: Int
surgePinTtlSeconds = 30 * 86400

runDynamicPricingLogic' ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m,
    ClickhouseFlow m r
  ) =>
  Maybe (Int, [A.Value]) ->
  Maybe DynamicPricingInputs ->
  Maybe DropQARConfig ->
  Seconds ->
  Maybe LatLong ->
  Maybe Text ->
  Maybe Text ->
  ServiceTierType ->
  Maybe DVC.VehicleCategory ->
  Maybe Meters ->
  Maybe Seconds ->
  Maybe Bool ->
  Maybe Double ->
  Maybe Text ->
  Maybe Int ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Seconds ->
  Maybe Seconds ->
  Maybe DTC.TripCategory ->
  m (Maybe CongestionChargeDetailsModel)
runDynamicPricingLogic' mbPrefetchedLogics mbDpInputs mbDropQARConfig timeDiffFromUtc (Just _fromLocation) (Just fromLocGeohash) toLocGeohash serviceTier vehicleCategory (Just (Meters distance)) (Just (Seconds duration)) (Just True) _radius' mbSpecialLocName (Just dynamicPricingLogicVersion) merchantOperatingCityId mbEstimatedDuration mbActualDuration mbTripCategory = do
  localTime <- getLocalCurrentTime timeDiffFromUtc
  logInfo $ "Calling DynamicPricing" <> show fromLocGeohash
  now <- getCurrentTime
  let distanceInKm = int2Double distance / 1000.0
      estimatedDurationInH = int2Double duration / 3600.0
      speedKmh = if estimatedDurationInH == 0.0 then 0.0 else distanceInKm / estimatedDurationInH
  -- All Redis-derived inputs (QAR, supply-demand, congestion, rain) plus the
  -- random toss. On the search path these are precomputed once per
  -- vehicleCategory in 'getAllFarePoliciesProduct' and passed in via 'mbDpInputs';
  -- on the single-tier paths we resolve them here for this vehicleCategory.
  DynamicPricingInputs {..} <- maybe (resolveDynamicPricingInputs now _fromLocation (fromMaybe 5.0 _radius') mbDropQARConfig fromLocGeohash toLocGeohash distance merchantOperatingCityId.getId vehicleCategory) pure mbDpInputs

  -- 'getActualQAR'/'getCongestionAndRain' already resolve the
  -- geohash+distanceBin -> geohash -> city hierarchy internally and return the
  -- single winning current/past value. The granular per-level fields of
  -- 'CongestionChargeData' (and the model) are no longer computed separately, so
  -- we record the resolved values under the geohash-level fields (the natural
  -- representative) and leave the rest 'Nothing'. These feed the
  -- record-wildcards below.
  let mbActualQARFromLocGeohash = actualQAR
      mbActualQARFromLocGeohashPast = actualQARPast
      mbActualQARFromLocGeohashDistance = Nothing
      mbActualQARFromLocGeohashDistancePast = Nothing
      mbActualQARCity = Nothing
      mbActualQARCityPast = Nothing
      mbCongestionFromLocGeohash = congestionMultiplier
      mbCongestionFromLocGeohashPast = congestionMultiplierPast
      mbCongestionFromLocGeohashDistance = Nothing
      mbCongestionFromLocGeohashDistancePast = Nothing
      mbCongestionCity = Nothing
      mbCongestionCityPast = Nothing
      -- shadow fields are attached by the surge wrapper, never by the logic path
      shadowSurgeMultiplier = Nothing
      shadowSurgeVersion = Nothing

  -- rules read once per search when prefetched for this exact version ('PrefetchedPricingReads');
  -- 'getAppDynamicLogic' given a version returns that version's rules and the version itself
  (allLogics, mbVersion) <- case mbPrefetchedLogics of
    Just (prefetchedVersion, logics) | prefetchedVersion == dynamicPricingLogicVersion -> pure (logics, Just dynamicPricingLogicVersion)
    _ -> getAppDynamicLogic (cast merchantOperatingCityId) LYT.DYNAMIC_PRICING_UNIFIED localTime (Just dynamicPricingLogicVersion) Nothing
  let estimatedDurationInS = fmap (\(Seconds s) -> s) mbEstimatedDuration
      actualDurationInS = fmap (\(Seconds s) -> s) mbActualDuration
      dynamicPricingData = DynamicPricingData {serviceTier, speedKmh, distanceInKm, supplyDemandRatioFromLoc = fromMaybe 0.0 mbSupplyDemandRatioFromLoc, supplyDemandRatioToLoc = fromMaybe 0.0 mbSupplyDemandRatioToLoc, toss, actualQAR = actualQAR, actualQARPast = actualQARPast, actualQARToLoc = actualQARToLoc, actualQARToLocPast = actualQARToLocPast, congestionMultiplier = congestionMultiplier, congestionMultiplierPast = congestionMultiplierPast, tripCategory = T.pack . show <$> mbTripCategory, rainStatus = mbRainStatus, mbSpecialLocName = mbSpecialLocName, estimatedDurationInS = estimatedDurationInS, actualDurationInS = actualDurationInS}
  if null allLogics
    then do
      logInfo $ "No DynamicPricingLogics found for merchantOperatingCityId : " <> show merchantOperatingCityId <> " and serviceTier : " <> show serviceTier <> " and localTime : " <> show localTime
      return Nothing
    else do
      response <- withTryCatch "runLogics:getCongestionChargeMultiplierFromModel" $ LYDL.runLogicsWithDebugLog LYDL.Driver (cast merchantOperatingCityId) LYT.DYNAMIC_PRICING_UNIFIED Nothing allLogics dynamicPricingData
      case response of
        Left e -> do
          logError $ "Error in running DynamicPricingLogics - " <> show e <> " - " <> show dynamicPricingData
          return Nothing
        Right resp ->
          case (A.fromJSON resp.result :: Result DynamicPricingResult) of
            A.Success result -> do
              case (result.congestionFeePerMin, result.smartTipSuggestion, result.congestionChargeMultiplier) of
                (Just congestionFee, smartTip, Nothing) -> do
                  let mbVersionText = fmap (T.pack . show) mbVersion <|> result.version
                  return $
                    mbVersionText <&> \version -> do
                      CongestionChargeDetailsModel
                        { dpVersion = Just version,
                          congestionChargePerMin = Just congestionFee,
                          smartTipSuggestion = smartTip,
                          smartTipReason = result.smartTipReason,
                          congestionChargeMultiplier = Nothing,
                          driverExtraFeeBounds = result.driverExtraFeeBounds,
                          congestionChargeData = FarePolicyD.CongestionChargeData {..},
                          ..
                        }
                (Nothing, smartTip, Just congestionChargeMultiplier) -> do
                  let mbVersionText = fmap (T.pack . show) mbVersion <|> result.version
                  return $
                    mbVersionText <&> \version -> do
                      CongestionChargeDetailsModel
                        { dpVersion = Just version,
                          congestionChargePerMin = Nothing,
                          smartTipSuggestion = smartTip,
                          smartTipReason = result.smartTipReason,
                          congestionChargeMultiplier = Just congestionChargeMultiplier,
                          congestionChargeData = FarePolicyD.CongestionChargeData {..},
                          driverExtraFeeBounds = result.driverExtraFeeBounds,
                          ..
                        }
                (_, Just smartTipSuggestion, _) -> do
                  let mbVersionText = fmap (T.pack . show) mbVersion <|> result.version
                  return $
                    mbVersionText <&> \version -> do
                      CongestionChargeDetailsModel
                        { dpVersion = Just version,
                          congestionChargePerMin = Nothing,
                          smartTipSuggestion = Just smartTipSuggestion,
                          smartTipReason = result.smartTipReason,
                          congestionChargeMultiplier = Nothing,
                          congestionChargeData = FarePolicyD.CongestionChargeData {..},
                          driverExtraFeeBounds = result.driverExtraFeeBounds,
                          ..
                        }
                _ -> do
                  return $
                    Just $
                      CongestionChargeDetailsModel
                        { dpVersion = Nothing,
                          congestionChargePerMin = Nothing,
                          smartTipSuggestion = Nothing,
                          smartTipReason = Nothing,
                          congestionChargeMultiplier = Nothing,
                          congestionChargeData = FarePolicyD.CongestionChargeData {..},
                          driverExtraFeeBounds = result.driverExtraFeeBounds,
                          ..
                        }
            A.Error err -> do
              -- DYNAMIC_PRICING_PARSE_FAILURE is a stable, alertable marker: a
              -- broken rule silently degrades every search to static pricing
              logError $ "DYNAMIC_PRICING_PARSE_FAILURE: city " <> merchantOperatingCityId.getId <> " tier " <> show serviceTier <> " err " <> show err <> " - " <> show resp <> " - " <> show dynamicPricingData
              return $
                Just $
                  CongestionChargeDetailsModel
                    { dpVersion = Nothing,
                      congestionChargePerMin = Nothing,
                      smartTipSuggestion = Nothing,
                      smartTipReason = Nothing,
                      congestionChargeMultiplier = Nothing,
                      congestionChargeData = FarePolicyD.CongestionChargeData {..},
                      driverExtraFeeBounds = Nothing,
                      ..
                    }
runDynamicPricingLogic' _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = return Nothing

data CongestionChargeDetailsModel = CongestionChargeDetailsModel
  { dpVersion :: Maybe Text,
    mbSupplyDemandRatioToLoc :: Maybe Double,
    mbSupplyDemandRatioFromLoc :: Maybe Double,
    congestionChargePerMin :: Maybe Double,
    smartTipSuggestion :: Maybe HighPrecMoney,
    smartTipReason :: Maybe Text,
    mbActualQARFromLocGeohash :: Maybe Double,
    mbActualQARCity :: Maybe Double,
    congestionChargeData :: FarePolicyD.CongestionChargeData,
    driverExtraFeeBounds :: Maybe DDriverExtraFeeBounds.DriverExtraFeeBounds,
    congestionChargeMultiplier :: Maybe FarePolicyD.CongestionChargeMultiplier,
    -- candidate SHADOW SurgeConfig outcome, persisted on the estimate so
    -- applied-vs-candidate compares as a ClickHouse query, not a log grep
    shadowSurgeMultiplier :: Maybe Centesimal,
    shadowSurgeVersion :: Maybe Int
  }
  deriving (Generic, Show)

mkRainStatusKey :: Text -> Text
mkRainStatusKey geohash = "weather_union_" <> geohash

-- data GetCongestionChargeReq = GetCongestionChargeReq
--   { txnId :: Maybe Text,
--     fromLocation :: LatLong,
--     toLocation :: Maybe LatLong,
--     bookingTime :: Maybe UTCTime,
--     distance :: Meters,
--     duration :: Maybe Seconds,
--     merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
--     serviceTier :: ServiceTierType,
--     fare :: Maybe HighPrecMoney,
--     baseFare :: HighPrecMoney,
--     distanceFare :: Maybe HighPrecMoney,
--     pickupFare :: HighPrecMoney,
--     maxDAFare :: Maybe HighPrecMoney
--   }

-- data GetCongestionChargeRes = GetCongestionChargeRes
--   { congestionChargeMultiplier :: Maybe FarePolicyD.CongestionChargeMultiplier
--   }
