{-
 Copyright 2022-23, Juspay India Pvt Ltd
 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.FareProduct where

import qualified Domain.Types as DTC
import qualified Domain.Types as DVST
import Domain.Types.Extra.LeanFlow (LeanFlowFeature (FARE_PRODUCT_SNAPSHOT))
import qualified Domain.Types.FareProduct as DFareProduct
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.External.Maps (LatLong)
import Kernel.Prelude
import Kernel.Storage.Esqueleto as Esq
import Kernel.Types.Id
import qualified Kernel.Types.TimeBound as DTB
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Queries.GateInfo as QGateInfo
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import qualified Lib.Queries.SpecialLocationPriority as QSpecialLocationPriority
import qualified Lib.Types.GateInfo as Fields
import qualified Lib.Types.SpecialLocation as DSpecialLocation
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Types.SpecialLocationPriority as Fields
import Storage.Beam.SpecialZone ()
import qualified Storage.CachedQueries.FareProduct as QFareProduct
import qualified Storage.CachedQueries.FareProductSnapshot as CQFareProductSnapshot
import qualified Storage.CachedQueries.SystemConfigs.LeanFlow as CQLF
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Tools.Fields as Fields

data FareProducts = FareProducts
  { fareProducts :: [DFareProduct.FareProduct],
    area :: SL.Area,
    specialLocationName :: Maybe Text,
    specialLocationTag :: Maybe Text,
    specialLocationSupportNumber :: Maybe Text,
    fareSettlementType :: Maybe SL.FareSettlementType,
    mbPickupDropArea :: Maybe SL.Area,
    -- The trip's pickup and drop special locations, whichever fare was picked (for fleet pooling priority).
    pickupArea :: Maybe SL.Area,
    dropArea :: Maybe SL.Area
  }

getPickupSpecialLocation ::
  (EsqDBFlow m r, Esq.EsqDBReplicaFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  DSpecialLocation.SpecialLocation ->
  m (DSpecialLocation.SpecialLocation, Int)
getPickupSpecialLocation merchantOpCityId pickupSpecialLocation = do
  pickupSpecialLocationPriority <- QSpecialLocationPriority.findByMerchantOpCityIdAndCategory merchantOpCityId.getId pickupSpecialLocation.category
  return (pickupSpecialLocation, maybe 999 (.pickupPriority) pickupSpecialLocationPriority)

getDropSpecialLocation ::
  (EsqDBFlow m r, Esq.EsqDBReplicaFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  DSpecialLocation.SpecialLocation ->
  m (DSpecialLocation.SpecialLocation, Int)
getDropSpecialLocation merchantOpCityId dropSpecialLocation = do
  dropSpecialLocationPriority <- QSpecialLocationPriority.findByMerchantOpCityIdAndCategory merchantOpCityId.getId dropSpecialLocation.category
  return (dropSpecialLocation, maybe 999 (.dropPriority) dropSpecialLocationPriority)

getSearchSources :: Bool -> [DFareProduct.SearchSource]
getSearchSources isDashboard = [DFareProduct.ALL] <> (if isDashboard then [DFareProduct.DASHBOARD] else [DFareProduct.MOBILE_APP])

-- | Where the fare products of a city are read from: its snapshot, or Redis key by key (each key
-- under the cache version its reader reads itself).
data FareProductSource = FromSnapshot CQFareProductSnapshot.FareProductSnapshot | FromRedis

-- | 'FromSnapshot', unless the FARE_PRODUCT_SNAPSHOT feature is excluded (see 'CQLF.isFeatureExcluded').
getFareProductSource :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> m FareProductSource
getFareProductSource merchantOpCityId =
  CQLF.isFeatureExcluded FARE_PRODUCT_SNAPSHOT >>= \case
    True -> pure FromRedis
    False -> FromSnapshot <$> CQFareProductSnapshot.getFareProductSnapshot merchantOpCityId

findUnboundedForVariants :: (CacheFlow m r, EsqDBFlow m r) => FareProductSource -> Id DMOC.MerchantOperatingCity -> [DFareProduct.SearchSource] -> DTC.TripCategory -> SL.Area -> m [DFareProduct.FareProduct]
findUnboundedForVariants source merchantOpCityId searchSources tripCategory area = case source of
  FromSnapshot snapshot -> pure $ CQFareProductSnapshot.unboundedForVariants searchSources tripCategory area snapshot
  FromRedis -> QFareProduct.findAllUnboundedFareProductForVariants merchantOpCityId searchSources tripCategory area

findUnboundedForArea :: (CacheFlow m r, EsqDBFlow m r) => FareProductSource -> Id DMOC.MerchantOperatingCity -> [DFareProduct.SearchSource] -> SL.Area -> m [DFareProduct.FareProduct]
findUnboundedForArea source merchantOpCityId searchSources area = case source of
  FromSnapshot snapshot -> pure $ CQFareProductSnapshot.unboundedForArea searchSources area snapshot
  FromRedis -> QFareProduct.findAllUnboundedFareProductForArea merchantOpCityId searchSources area

findUnboundedByVariantArea :: (CacheFlow m r, EsqDBFlow m r) => FareProductSource -> Id DMOC.MerchantOperatingCity -> [DFareProduct.SearchSource] -> DTC.TripCategory -> DVST.ServiceTierType -> SL.Area -> m (Maybe DFareProduct.FareProduct)
findUnboundedByVariantArea source merchantOpCityId searchSources tripCategory serviceTier area = case source of
  FromSnapshot snapshot -> pure $ CQFareProductSnapshot.unboundedByVariantArea searchSources tripCategory serviceTier area snapshot
  FromRedis -> QFareProduct.findUnboundedByMerchantVariantArea merchantOpCityId searchSources tripCategory serviceTier area

findBoundedByVariantArea :: (CacheFlow m r, EsqDBFlow m r) => FareProductSource -> Id DMOC.MerchantOperatingCity -> [DFareProduct.SearchSource] -> DTC.TripCategory -> DVST.ServiceTierType -> SL.Area -> m [DFareProduct.FareProduct]
findBoundedByVariantArea source merchantOpCityId searchSources tripCategory serviceTier area = case source of
  FromSnapshot snapshot -> pure $ CQFareProductSnapshot.boundedByVariantArea searchSources tripCategory serviceTier area snapshot
  FromRedis -> QFareProduct.findAllBoundedByMerchantVariantArea merchantOpCityId searchSources tripCategory serviceTier area

getAllFareProducts :: (CacheFlow m r, EsqDBFlow m r, Esq.EsqDBReplicaFlow m r) => Maybe UTCTime -> Id Merchant -> Id DMOC.MerchantOperatingCity -> [DFareProduct.SearchSource] -> LatLong -> Maybe LatLong -> Maybe (Id DSpecialLocation.SpecialLocation) -> Maybe (Id DSpecialLocation.SpecialLocation) -> DTC.TripCategory -> m FareProducts
getAllFareProducts mbPricingTime _merchantId merchantOpCityId searchSources fromLocationLatLong mToLocationLatLong mbFromSpecialLocationId mbToSpecialLocationId tripCategory = do
  source <- getFareProductSource merchantOpCityId
  getAllFareProductsFrom source mbPricingTime merchantOpCityId searchSources fromLocationLatLong mToLocationLatLong mbFromSpecialLocationId mbToSpecialLocationId tripCategory

getAllFareProductsFrom :: (CacheFlow m r, EsqDBFlow m r, Esq.EsqDBReplicaFlow m r) => FareProductSource -> Maybe UTCTime -> Id DMOC.MerchantOperatingCity -> [DFareProduct.SearchSource] -> LatLong -> Maybe LatLong -> Maybe (Id DSpecialLocation.SpecialLocation) -> Maybe (Id DSpecialLocation.SpecialLocation) -> DTC.TripCategory -> m FareProducts
getAllFareProductsFrom source mbPricingTime merchantOpCityId searchSources fromLocationLatLong mToLocationLatLong mbFromSpecialLocationId mbToSpecialLocationId tripCategory = do
  -- If SpecialLocation IDs provided directly (fixed route search), use them
  case (mbFromSpecialLocationId, mbToSpecialLocationId) of
    (Just fromId, Just toId) ->
      withEnds (Just (SL.Pickup fromId Nothing)) (Just (SL.Drop toId)) <$> do
        mbFromLoc <- QSpecialLocation.findById fromId
        mbToLoc <- QSpecialLocation.findById toId
        case (mbFromLoc, mbToLoc) of
          (Just fromLoc, Just toLoc) -> do
            let specialLocationTag = mkSpecialLocationTag fromLoc.category toLoc.category "FixedRoute"
            mbFareProducts <- getPickupDropFareProducts fromLoc toLoc specialLocationTag
            maybe getDefaultFareProducts return mbFareProducts
          _ -> getDefaultFareProducts
    _ -> do
      -- Existing flow: lookup SpecialLocation by lat/long
      mbPickupSpecialLocation <- mapM (getPickupSpecialLocation merchantOpCityId) =<< QSpecialLocation.findPickupSpecialLocationByLatLong fromLocationLatLong
      mbDropSpecialLocation <- maybe (pure Nothing) (\toLoc -> mapM (getDropSpecialLocation merchantOpCityId) =<< QSpecialLocation.findSpecialLocationByLatLong' toLoc) mToLocationLatLong
      withEnds ((\(sl, _) -> SL.Pickup sl.id Nothing) <$> mbPickupSpecialLocation) (SL.Drop . (.id) . fst <$> mbDropSpecialLocation) <$> case (mbPickupSpecialLocation, mbDropSpecialLocation) of
        (Just (pickupSpecialLocation, pickupPriority), Just (dropSpecialLocation, dropPriority)) -> do
          mbPickupDropFareProducts <- getPickupDropFareProducts pickupSpecialLocation dropSpecialLocation $ mkSpecialLocationTag pickupSpecialLocation.category dropSpecialLocation.category "None"
          case mbPickupDropFareProducts of
            Just pickupDropFareProducts -> return pickupDropFareProducts
            Nothing -> do
              let pickupDropArea = SL.PickupDrop pickupSpecialLocation.id dropSpecialLocation.id Nothing
                  setPickupDropArea fp = fp {mbPickupDropArea = Just pickupDropArea}
              if pickupPriority > dropPriority
                then setPickupDropArea <$> getDropFareProductsAndSpecialLocationTag dropSpecialLocation (mkSpecialLocationTag pickupSpecialLocation.category dropSpecialLocation.category "Drop")
                else setPickupDropArea <$> getPickupFareProductsAndSpecialLocationTag pickupSpecialLocation (mkSpecialLocationTag pickupSpecialLocation.category dropSpecialLocation.category "Pickup")
        (Just (pickupSpecialLocation, _), Nothing) -> getPickupFareProductsAndSpecialLocationTag pickupSpecialLocation $ mkSpecialLocationTag pickupSpecialLocation.category "None" "Pickup"
        (Nothing, Just (dropSpecialLocation, _)) -> getDropFareProductsAndSpecialLocationTag dropSpecialLocation $ mkSpecialLocationTag "None" dropSpecialLocation.category "Drop"
        (Nothing, Nothing) -> getDefaultFareProducts
  where
    findForVariants area = findUnboundedForVariants source merchantOpCityId searchSources tripCategory area
    findForArea area = findUnboundedForArea source merchantOpCityId searchSources area
    getBoundedOrDefaultFareProducts = mapM getBoundedOrDefaultFareProduct
    getBoundedOrDefaultFareProduct fareProduct = do
      boundedFareProduct <- getBoundedFareProduct source mbPricingTime fareProduct.merchantOperatingCityId searchSources fareProduct.tripCategory fareProduct.vehicleServiceTier fareProduct.area
      return $ fromMaybe fareProduct boundedFareProduct
    withEnds mbPickupArea mbDropArea fareProducts = fareProducts {pickupArea = mbPickupArea, dropArea = mbDropArea}
    getPickupDropFareProducts pickupSpecialLocation dropSpecialLocation specialLocationTag = do
      mbPickupGate <- QGateInfo.findGateInfoByLatLongWithinRadius pickupSpecialLocation.id fromLocationLatLong 2000.0
      let mbPickupGateId = (.id.getId) <$> mbPickupGate
          areaWithGate = SL.PickupDrop pickupSpecialLocation.id dropSpecialLocation.id mbPickupGateId
          areaWithoutGate = SL.stripGateId areaWithGate
      (areaProducts, otherFareProducts, resolvedArea) <- findFareProductsWithGateFallback areaWithGate areaWithoutGate
      if null areaProducts && null otherFareProducts
        then return Nothing
        else do
          fareProducts <- getBoundedOrDefaultFareProducts areaProducts
          return $
            Just $
              FareProducts
                { fareProducts,
                  area = resolvedArea,
                  specialLocationName = Just pickupSpecialLocation.locationName,
                  specialLocationTag = Just specialLocationTag,
                  specialLocationSupportNumber = pickupSpecialLocation.supportNumber,
                  fareSettlementType = pickupSpecialLocation.fareSettlementType,
                  mbPickupDropArea = Nothing,
                  pickupArea = Nothing,
                  dropArea = Nothing
                }

    getPickupFareProductsAndSpecialLocationTag pickupSpecialLocation specialLocationTag =
      if pickupSpecialLocation.fetchAllGateFareProduct == Just True
        then fetchAllGateFareProducts pickupSpecialLocation specialLocationTag
        else do
          mbPickupGate <- QGateInfo.findGateInfoByLatLongWithinRadius pickupSpecialLocation.id fromLocationLatLong 2000.0
          let mbPickupGateId = (.id.getId) <$> mbPickupGate
              area = SL.Pickup pickupSpecialLocation.id mbPickupGateId
              specialLocationName = pickupSpecialLocation.locationName
          fareProducts <- getFareProducts area
          return $
            FareProducts
              { fareProducts,
                area = area,
                specialLocationName = Just specialLocationName,
                specialLocationTag = Just specialLocationTag,
                specialLocationSupportNumber = pickupSpecialLocation.supportNumber,
                fareSettlementType = pickupSpecialLocation.fareSettlementType,
                mbPickupDropArea = Nothing,
                pickupArea = Nothing,
                dropArea = Nothing
              }
    fetchAllGateFareProducts pickupSpecialLocation specialLocationTag = do
      let slId = pickupSpecialLocation.id
          parentArea = SL.Pickup slId Nothing
      gatesWithGeom <- QGateInfo.gatesAtSpecialLocation slId
      let gates = map fst gatesWithGeom
          gateAreas = map (\gate -> SL.Pickup slId (Just gate.id.getId)) gates
      allAreaFPs <-
        concat
          <$> forM (parentArea : gateAreas) \fpArea ->
            findForVariants fpArea
      when (null allAreaFPs) $
        logInfo $ "fetchAllGateFareProducts: no fare products for slId=" <> slId.getId <> " tripCategory=" <> show tripCategory
      fareProducts <- getBoundedOrDefaultFareProducts allAreaFPs
      -- Search-context area is the parent (no gate baked); each FP carries its own gate area on itself.
      return $
        FareProducts
          { fareProducts,
            area = parentArea,
            specialLocationName = Just pickupSpecialLocation.locationName,
            specialLocationTag = Just specialLocationTag,
            specialLocationSupportNumber = pickupSpecialLocation.supportNumber,
            fareSettlementType = pickupSpecialLocation.fareSettlementType,
            mbPickupDropArea = Nothing,
            pickupArea = Nothing,
            dropArea = Nothing
          }
    getDropFareProductsAndSpecialLocationTag dropSpecialLocation specialLocationTag = do
      let area = SL.Drop dropSpecialLocation.id
          specialLocationName = dropSpecialLocation.locationName
      fareProducts <- getFareProducts area
      return $
        FareProducts
          { fareProducts,
            area,
            specialLocationName = Just specialLocationName,
            specialLocationTag = Just specialLocationTag,
            specialLocationSupportNumber = dropSpecialLocation.supportNumber,
            fareSettlementType = dropSpecialLocation.fareSettlementType,
            mbPickupDropArea = Nothing,
            pickupArea = Nothing,
            dropArea = Nothing
          }

    getDefaultFareProducts = do
      defFareProducts <- findForVariants SL.Default
      fareProducts <- getBoundedOrDefaultFareProducts defFareProducts
      return $
        FareProducts
          { fareProducts,
            area = SL.Default,
            specialLocationName = Nothing,
            specialLocationTag = Nothing,
            specialLocationSupportNumber = Nothing,
            fareSettlementType = Nothing,
            mbPickupDropArea = Nothing,
            pickupArea = Nothing,
            dropArea = Nothing
          }

    mkSpecialLocationTag pickupSpecialLocationCategory dropSpecialLocationCategory priority = pickupSpecialLocationCategory <> "_" <> dropSpecialLocationCategory <> "_" <> "Priority" <> priority

    --   If a fare product for the given trip category is not configured at the gate level,
    -- fall back to the parent special location (without gate ID). A gate is just a refinement
    -- of its special location, so this fallback is safe.
    -- We intentionally do NOT fall back from special location to Default area here. If a trip
    -- category (e.g. OneWayOnDemandDynamicOffer) has no fare product in a special location,
    -- that is by design — we don't want that category offered there. Falling back to Default
    -- would incorrectly enable trip categories that were deliberately excluded from the zone.
    findFareProductsWithGateFallback areaWithGate areaWithoutGate = do
      if SL.hasGateId areaWithGate
        then do
          gateProducts <- findForVariants areaWithGate
          if null gateProducts
            then do
              logInfo $ "DEBUG findFareProductsWithGateFallback: no gate-specific fare products for area=" <> show areaWithGate <> ", falling back to area without gate"
              products <- findForVariants areaWithoutGate
              gateOtherProducts <- findForArea areaWithGate
              parentOtherProducts <- findForArea areaWithoutGate
              return (products, gateOtherProducts <> parentOtherProducts, areaWithoutGate)
            else return (gateProducts, [], areaWithGate)
        else do
          products <- findForVariants areaWithoutGate
          otherProducts <- findForArea areaWithoutGate
          return (products, otherProducts, areaWithoutGate)

    getFareProducts area = do
      let baseArea = SL.stripGateId area
      (fareProducts, otherFareProducts, _resolvedArea) <-
        if SL.hasGateId area
          then findFareProductsWithGateFallback area baseArea
          else do
            products <- findForVariants area
            otherProducts <- findForArea area
            return (products, otherProducts, area)
      logInfo $ "DEBUG getFareProducts: tripCategory=" <> show tripCategory <> " area=" <> show area <> " merchantOpCityId=" <> show merchantOpCityId <> " fareProductsCount=" <> show (length fareProducts) <> " otherFareProductsCount=" <> show (length otherFareProducts) <> " fareProductVariants=" <> show (map (.vehicleServiceTier) fareProducts)
      if null fareProducts && baseArea /= SL.Default && null otherFareProducts
        then do
          logInfo $ "DEBUG getFareProducts: falling back to Default for tripCategory=" <> show tripCategory
          defFareProducts <- findForVariants SL.Default
          getBoundedOrDefaultFareProducts defFareProducts
        else do
          getBoundedOrDefaultFareProducts fareProducts

-- | The fare product quote and end ride price one tier and area with: the bounded one in force at
-- the pricing time, else the unbounded one.
getFareProductByVariantArea :: (CacheFlow m r, EsqDBFlow m r, Esq.EsqDBReplicaFlow m r) => Maybe UTCTime -> Id DMOC.MerchantOperatingCity -> [DFareProduct.SearchSource] -> DTC.TripCategory -> DVST.ServiceTierType -> SL.Area -> m (Maybe DFareProduct.FareProduct)
getFareProductByVariantArea mbPricingTime merchantOpCityId searchSources tripCategory serviceTier area = do
  -- One tier and area: without InMem the snapshot decodes the whole city on every call, where the
  -- per-key readers decode one product.
  source <-
    CQFareProductSnapshot.isInMemEnabled >>= \case
      True -> getFareProductSource merchantOpCityId
      False -> pure FromRedis
  getBoundedFareProduct source mbPricingTime merchantOpCityId searchSources tripCategory serviceTier area >>= \case
    Just fareProduct -> pure (Just fareProduct)
    Nothing -> findUnboundedByVariantArea source merchantOpCityId searchSources tripCategory serviceTier area

getBoundedFareProduct :: (CacheFlow m r, EsqDBFlow m r) => FareProductSource -> Maybe UTCTime -> Id DMOC.MerchantOperatingCity -> [DFareProduct.SearchSource] -> DTC.TripCategory -> DVST.ServiceTierType -> SL.Area -> m (Maybe DFareProduct.FareProduct)
getBoundedFareProduct source mbPricingTime merchantOpCityId searchSources tripCategory serviceTier area =
  findBoundedByVariantArea source merchantOpCityId searchSources tripCategory serviceTier area
    >>= pickBoundedFareProduct mbPricingTime merchantOpCityId

-- | The bounded fare product whose time bound covers the pricing time (local to the city).
pickBoundedFareProduct :: (CacheFlow m r, EsqDBFlow m r) => Maybe UTCTime -> Id DMOC.MerchantOperatingCity -> [DFareProduct.FareProduct] -> m (Maybe DFareProduct.FareProduct)
pickBoundedFareProduct _ _ [] = pure Nothing
pickBoundedFareProduct mbPricingTime merchantOpCityId fareProducts = do
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbTransporterConfig
  localPricingTime <- case mbPricingTime of
    Just pricingTime -> pure $ addUTCTime (secondsToNominalDiffTime timeDiffFromUtc) pricingTime
    Nothing -> getLocalCurrentTime timeDiffFromUtc
  case listToMaybe (DTB.findBoundedDomain fareProducts localPricingTime) of
    Just fp -> return (Just fp)
    Nothing -> return Nothing
