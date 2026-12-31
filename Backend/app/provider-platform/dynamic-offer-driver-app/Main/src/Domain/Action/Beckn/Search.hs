{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.Search
  ( DSearchReq (..),
    DSearchRes (..),
    NearestDriverInfo (..),
    DSearchReqLocation (..),
    IsIntercityReq (..),
    IsIntercityResp (..),
    getNearestOperatingAndSourceCity,
    handler,
    validateRequest,
    validateScheduledBookingWindowForSearch,
    buildEstimate,
    buildSearchRequest,
    buildQuote,
    checkForIntercityOrCrossCity,
    interCityTripCategories,
    getIsInterCity,
    getInterStateDestination,
    searchTxnDedupKey,
    NearestOperatingAndSourceCity (..),
    CityState (..),
    ValidatedDSearchReq (..),
  )
where

import qualified Beckn.Types.Core.Taxi.Search as BA
import Control.Applicative ((<|>))
import qualified Dashboard.Common as Fields
import Data.Char (isDigit)
import Data.Either.Extra (eitherToMaybe)
import qualified Data.Geohash as Geohash
import Data.List (sortBy)
import Data.List.NonEmpty (nonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Ord
import qualified Data.Text as T
import qualified Domain.Action.Internal.Estimate as DBppEstimate
import qualified Domain.Action.UI.DemandHotspots as DemandHotspots
import qualified Domain.Action.UI.Maps as DMaps
import Domain.Types
import Domain.Types.BapMetadata
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.DriverReferral as Fields
import qualified Domain.Types.Estimate as DEst
import qualified Domain.Types.Extra.ConditionalCharges as DAC
import Domain.Types.FareParameters ()
import qualified Domain.Types.FareParameters as DFareParameters
import qualified Domain.Types.FarePolicy as DFP
import qualified Domain.Types.FarePolicy as DFullFarePolicy (FullFarePolicyD (..))
import qualified Domain.Types.Geometry as Fields
import qualified Domain.Types.InterCityTravelCities as Fields
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Location as DLocation (Location (..))
import qualified Domain.Types.Location as DLocationAddress (LocationAddress (..))
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.MerchantState as Fields
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.RefereeLink as DRL
import Domain.Types.RideRoute
import qualified Domain.Types.RiderDetails as DRD
import qualified Domain.Types.RiderPreferredOption as DRPO
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.ServiceTierType as STT
import qualified Domain.Types.TransporterConfig as DTMT
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleServiceTier as DVST
import qualified Domain.Types.VehicleVariant as DVST
import qualified Domain.Types.Yudhishthira as Y
import Domain.Utils (mapConcurrently, mapConcurrentlyInChunks)
import Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude ((+||), (||+))
import Kernel.Beam.Functions as B
import Kernel.Beam.Types (TxnIdKey (..))
import Kernel.External.Maps.Google.PolyLinePoints
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Beckn.Domain as Domain
import Kernel.Types.Common
import Kernel.Types.Geofencing
import Kernel.Types.Id
import Kernel.Types.Version (CloudType, Device, Version)
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTimeAPI)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Queries.GateInfo (findGateInfoByLatLongWithinRadius, getGatesBySpecialLocationIdCached)
import qualified Lib.Types.GateInfoExtra as GExtra
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Tools.DebugLog as LYDL
import qualified Lib.Yudhishthira.Tools.Utils as YTools
import Lib.Yudhishthira.Types
import qualified Lib.Yudhishthira.Types as LYT
import qualified Lib.Yudhishthira.Types as Yudhishthira
import SharedLogic.BlockedRouteDetector
import SharedLogic.DriverPool
import qualified SharedLogic.DriverPool.DriverPoolData as DPD
import qualified SharedLogic.DriverPool.DriverPoolDataBuilder as DPDBuilder
import qualified SharedLogic.External.LocationTrackingService.Flow as LTSFlow
import qualified SharedLogic.FareAdjustment as SFA
import SharedLogic.FareCalculator
import qualified SharedLogic.FareCalculator as FC
import SharedLogic.FarePolicy
import SharedLogic.GoogleMaps
import qualified SharedLogic.Merchant as SMerchant
import qualified SharedLogic.MerchantPaymentMethod as DMPM
import qualified SharedLogic.MetricsLabels as SML
import SharedLogic.Ride
import qualified SharedLogic.RiderDetails as SRD
import qualified SharedLogic.ScheduledBooking.WindowValidation as SWV
import qualified SharedLogic.Type as SLT
import qualified SharedLogic.VehicleServiceTierAreaRestriction as VSTAR
import Storage.Beam.SpecialZone ()
import Storage.Beam.Toll ()
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.BapMetadata as CQBapMetaData
import qualified Storage.CachedQueries.DomainDiscountConfig as CQDDC
import qualified Storage.CachedQueries.FarePolicy as QFPolicy
import qualified Storage.CachedQueries.InterCityTravelCities as CQITC
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import qualified Storage.CachedQueries.Merchant.MerchantState as CQMS
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverReferral as QDR
import qualified Storage.Queries.Estimate as QEst
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.Geometry as QGeometry
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.RiderDetails as QRD
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.Vehicle as QVeh
import qualified Storage.Queries.Vehicle as QVehicle
import Toll.SharedLogic.TollsDetector
import Tools.DynamicLogic
import Tools.Error
import Tools.Event
import qualified Tools.Maps as Maps
import qualified Tools.Metrics.ARDUBPPMetrics as Metrics

data DSearchReq = DSearchReq
  { messageId :: Text,
    transactionId :: Text,
    bapId :: Text,
    bapUri :: BaseUrl,
    bapCountry :: Context.Country,
    customerPhoneNum :: Maybe Text,
    returnTime :: Maybe UTCTime,
    roundTrip :: Bool,
    pickupLocation :: LatLong,
    pickupTime :: UTCTime,
    pickupAddress :: Maybe BA.Address,
    device :: Maybe Text,
    stops :: [DSearchReqLocation],
    customerLanguage :: Maybe Maps.Language,
    customerNammaTags :: Maybe [LYT.TagNameValue],
    isReallocationEnabled :: Maybe Bool,
    isSilentReallocationEnabled :: Maybe Bool,
    silentReallocationWindowSeconds :: Maybe Seconds,
    isMeterRideSearch :: Maybe Bool,
    disabilityTag :: Maybe Text,
    dropLocation :: Maybe LatLong,
    dropAddrress :: Maybe BA.Address,
    routeDistance :: Maybe Meters,
    routeDuration :: Maybe Seconds,
    routePoints :: Maybe [LatLong],
    isDashboardRequest :: Bool,
    multipleRoutes :: Maybe [Maps.RouteInfo],
    driverIdentifier :: Maybe DRL.DriverIdentifier,
    -- | Rider reschedule: the booking (of this BPP) this search replaces.
    rescheduledFromBookingId :: Maybe Text,
    isMultimodalSearch :: Maybe Bool,
    isReserveRide :: Maybe Bool,
    mbAdditonalChargeCategories :: Maybe [DAC.ConditionalChargesCategories],
    reserveRideEstimate :: Maybe DBppEstimate.BppEstimate,
    numberOfLuggages :: Maybe Int,
    paymentMode :: Maybe DMPM.PaymentMode,
    fromSpecialLocationId :: Maybe (Id SL.SpecialLocation), -- Fixed route: from area ID
    toSpecialLocationId :: Maybe (Id SL.SpecialLocation), -- Fixed route: to area ID
    userClientDevice :: Maybe Device,
    userBundleVersion :: Maybe Version,
    userSdkVersion :: Maybe Version,
    userBackendAppVersion :: Maybe Text,
    riderPreferredOption :: DRPO.RiderPreferredOption,
    -- | Nothing from the base parser -- only the ONDC-scheduled-ride layer (Beckn.OnDemand.Transformer.OndcScheduledRide.Search.ondcScheduledRideParser)
    -- ever sets this, from the incoming category descriptor code. Everyone else's search
    -- carries Nothing all the way through, unread.
    isSchedule :: Maybe Bool,
    emailDomain :: Maybe Text,
    businessEmailDomain :: Maybe Text,
    -- | Set only by the internal sync_search endpoint when the BAP is pricing a
    -- better-route-point suggestion alongside a real search. Such a request must still
    -- produce a SearchRequest and Estimates -- the customer can select them, and
    -- select/init resolve through estimate.requestId -- but it is a second search for one
    -- customer intent, so it must not fire search/estimate events, add namma tags, or feed
    -- demand hotspots. Always False on the Beckn path.
    isShadowSearch :: Bool,
    -- | The search this one shadows, when it is a walk-and-save suggestion. Its dynamic
    -- pricing inputs are shared with that search so both are priced against the same
    -- congestion -- see 'dynamicPricingInputsKey'.
    parentTransactionId :: Maybe Text
  }

-- data EstimateExtraInfo = EstimateExtraInfo
--   { congestionMultiplier :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
--     currency :: Kernel.Types.Common.Currency,
--     dpVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
--     eligibleForUpgrade :: Kernel.Prelude.Bool,
--     fareParams :: Kernel.Prelude.Maybe Domain.Types.FareParameters.FareParameters,
--     farePolicy :: Kernel.Prelude.Maybe Domain.Types.FarePolicy.FarePolicy,
--     fromLocGeohash :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
--     isScheduled :: Kernel.Prelude.Bool,
--     tollNames :: Kernel.Prelude.Maybe [Kernel.Prelude.Text]
--   }

data DSearchReqLocation = DSearchReqLocation
  { address :: Maybe BA.Address,
    gps :: LatLong
  }

data ValidatedDSearchReq = ValidatedDSearchReq
  { transporterConfig :: DTMT.TransporterConfig,
    possibleTripOption :: TripOption,
    interStateDestination :: Maybe Context.IndianState, -- drop's state when it isn't the pickup's
    bapCity :: Context.City,
    merchantOpCityId :: Id DMOC.MerchantOperatingCity,
    cityDistanceUnit :: DistanceUnit,
    merchant :: DM.Merchant,
    isValueAddNP :: Bool,
    driverIdForSearch :: Maybe (Id DP.Person),
    -- | Rider reschedule: this BPP's booking the search replaces, once checked to be the same BAP's,
    -- merchant's and city's. Retired once the new booking's on_confirm is acked (CancelRide.Internal.retireRescheduledBooking).
    rescheduledFromBookingId :: Maybe (Id DBooking.Booking),
    isMeterRideSearch :: Maybe Bool,
    numberOfLuggages :: Maybe Int,
    isReserveRide :: Maybe Bool,
    reserveRideEstimate :: Maybe DBppEstimate.BppEstimate
  }

data DSearchRes = DSearchRes
  { specialLocationTag :: Maybe Text,
    specialLocationName :: Maybe Text,
    specialLocationSupportNumber :: Maybe Text,
    fareSettlementType :: Maybe SL.FareSettlementType,
    searchMetricsMVar :: Metrics.SearchMetricsMVar,
    paymentMethodsInfo :: [DMPM.PaymentMethodInfo],
    provider :: DM.Merchant,
    fromLocation :: DLoc.Location,
    toLocation :: Maybe DLoc.Location,
    stops :: [DLoc.Location],
    now :: UTCTime,
    startTime :: UTCTime, -- scheduled pickup time (= now for immediate rides)
    reservedTime :: Maybe Seconds, -- trip time the fare covers, see 'interCityReservedTime'
    quotes :: [(DQuote.Quote, DVST.VehicleServiceTier, Maybe NearestDriverInfo, Maybe BaseUrl)],
    estimates :: [(DEst.Estimate, DVST.VehicleServiceTier, Maybe NearestDriverInfo, Maybe BaseUrl)],
    transporterConfig :: DTMT.TransporterConfig,
    bapId :: Text,
    isMultimodalSearch :: Maybe Bool,
    -- | A scheduled ride, as decided once for the search (ValidatedDSearchReq.possibleTripOption): its on_search says so
    -- (a pickup window on the start stop), and the booking made from it is scheduled here. The BAP takes this, deciding
    -- nothing of its own.
    isScheduled :: Bool
  }

data NearestDriverInfo = NearestDriverInfo
  { locationId :: Text,
    distanceToNearestDriver :: Meters,
    driverLatLongs :: NonEmpty LatLong
  }
  deriving (Generic, Show)

getRouteServiceability :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> DistanceUnit -> LatLong -> LatLong -> Maybe [LatLong] -> Maybe Meters -> Maybe Seconds -> Maybe [Maps.RouteInfo] -> Text -> Flow RouteServiceability
getRouteServiceability _ merchantOpCityId _ _ _ (Just routePoints) (Just distance) (Just duration) (Just multipleRoutes) _ = do
  checkRouteServiceability merchantOpCityId (0, routePoints, distance, duration) multipleRoutes
getRouteServiceability _ merchantOpCityId _ _ _ (Just routePoints) (Just distance) (Just duration) Nothing _ = do
  checkRouteServiceability merchantOpCityId (0, routePoints, distance, duration) []
getRouteServiceability merchantId merchantOpCityId _distanceUnit fromLocation toLocation _ _ _ _ transactionId = do
  -- as of now this case only happens for off-us BAPs
  responses <- Maps.getRoutes merchantId merchantOpCityId (Just transactionId) Maps.GetRoutesReq {waypoints = NE.fromList [fromLocation, toLocation], mode = Just Maps.CAR, calcPoints = True}
  if null responses
    then do
      logWarning $ "No route found for transactionId: " <> transactionId
      checkRouteServiceability merchantOpCityId (0, [], 0, 0) []
    else do
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist merchantOpCityId.getId)
      let distanceWeightage = fromMaybe 20 transporterConfig.distanceWeightage
          durationWeightage = 100 - distanceWeightage
          (mbShortestRoute, index) = Maps.getEfficientRouteInfo responses distanceWeightage durationWeightage
          routeDistance = fromMaybe 0 (mbShortestRoute >>= (.distance))
          routeDuration = fromMaybe 0 (mbShortestRoute >>= (.duration))
          routePoints = maybe [] (.points) mbShortestRoute
      when (isNothing mbShortestRoute) $ do
        -- this case should never happen as we filter out null responses
        logWarning $ "Efficient route selection returned Nothing for transactionId: " <> transactionId
      checkRouteServiceability merchantOpCityId (index, routePoints, routeDistance, routeDuration) responses

handler :: ValidatedDSearchReq -> DSearchReq -> Flow DSearchRes
handler ValidatedDSearchReq {..} sReq = withTimeAPI "search" "handler" $ do
  L.setOptionLocal TxnIdKey sReq.transactionId
  bapMetadata <- mkBapMetaData
  CQBapMetaData.createIfNotPresent bapMetadata (Id sReq.bapId) (show Domain.MOBILITY)
  searchMetricsMVar <- Metrics.startSearchMetrics merchant.name
  let merchantId' = merchant.id
  Metrics.incrementSearchRequestCount merchant.shortId.getShortId (show bapCity) (SML.distanceBucketLabel (SML.distanceBucketEdges transporterConfig) sReq.routeDistance)
  sessiontoken <- generateGUIDText
  -- A shadow reuses what the customer's own search published, so the suggestion is not
  -- charged congestion that search escaped. The customer's search only publishes -- it
  -- never consumes -- so a shadow can never decide the price of the real ride.
  let dpInputsSharing = case sReq.parentTransactionId of
        Just parentTxnId | sReq.isShadowSearch -> Just (ConsumeDpInputs parentTxnId)
        Just ownTxnId -> Just (PublishDpInputs ownTxnId)
        Nothing -> Nothing
  let fromLocGeohashh = T.pack <$> Geohash.encode (fromMaybe 5 transporterConfig.dpGeoHashPercision) (sReq.pickupLocation.lat, sReq.pickupLocation.lon)
  let toLocGeohash = join $ fmap (\(LatLong lat lng) -> T.pack <$> Geohash.encode (fromMaybe 5 transporterConfig.dpGeoHashPercision) (lat, lng)) sReq.dropLocation
  fromLocation <- withTimeAPI "search" "buildFromLocation" $ buildSearchReqLocation merchant.id merchantOpCityId sessiontoken sReq.pickupAddress sReq.customerLanguage sReq.pickupLocation
  stops <- withTimeAPI "search" "buildStopLocations" $ mapM (\stop -> buildSearchReqLocation merchant.id merchantOpCityId sessiontoken stop.address sReq.customerLanguage stop.gps) sReq.stops
  (mbSetRouteInfo, mbToLocation, mbDistance, mbDuration, mbStaticDuration, mbIsCustomerPrefferedSearchRoute, mbIsBlockedRoute, mbTollCharges, mbTollNames, mbTollIds, mbIsAutoRickshawAllowed, mbIsTwoWheelerAllowed, mbTollInfo) <-
    case (sReq.dropLocation, sReq.fromSpecialLocationId, sReq.toSpecialLocationId) of
      (Just dropLoc, Nothing, Nothing) -> do
        serviceableRoute <- withTimeAPI "search" "getRouteServiceability" $ getRouteServiceability merchant.id merchantOpCityId cityDistanceUnit sReq.pickupLocation dropLoc sReq.routePoints sReq.routeDistance sReq.routeDuration sReq.multipleRoutes sReq.transactionId
        let estimatedDistance = serviceableRoute.routeDistance
            estimatedDuration = serviceableRoute.routeDuration
        logDebug $ "distance: " <> show estimatedDistance
        let routeInfo = RouteInfo {distance = Just estimatedDistance, distanceWithUnit = Just $ convertMetersToDistance cityDistanceUnit estimatedDistance, duration = Just estimatedDuration, points = Just serviceableRoute.routePoints, routeToken = serviceableRoute.routeToken, trafficSegments = serviceableRoute.routeTrafficSegments}
        --------------build stops locations ---------------
        toLocation <- withTimeAPI "search" "buildToLocation" $ buildSearchReqLocation merchant.id merchantOpCityId sessiontoken sReq.dropAddrress sReq.customerLanguage dropLoc
        let setRouteInfo transactionId =
              ( do
                  Redis.setExp (searchRequestKey transactionId) routeInfo 3600
                  Redis.setExp (multipleRouteKey transactionId) (createMultipleRouteInfo <$> serviceableRoute.multipleRoutes) 3600
              )
        logDebug $ "Route serviceability: " <> show serviceableRoute.multipleRoutes
        mbTollChargesAndNames <- withTimeAPI "search" "getTollInfoOnRoute" $ getTollInfoOnRoute merchantOpCityId.getId Nothing Nothing serviceableRoute.routePoints
        return
          ( Just setRouteInfo,
            Just toLocation,
            Just estimatedDistance,
            Just estimatedDuration,
            serviceableRoute.routeStaticDuration,
            Just serviceableRoute.isCustomerPrefferedSearchRoute,
            Just serviceableRoute.isBlockedRoute,
            (.tollCharges) <$> mbTollChargesAndNames,
            (.tollNames) <$> mbTollChargesAndNames,
            (.tollIds) <$> mbTollChargesAndNames,
            (.isAutoRickshawAllowed) <$> mbTollChargesAndNames,
            join ((.isTwoWheelerAllowed) <$> mbTollChargesAndNames),
            mbTollChargesAndNames
          )
      -- A special location on one side or both: no route lookup, but the drop point still gets its location.
      (Just dropLoc, _, _) -> do
        toLocation <- withTimeAPI "search" "buildToLocation" $ buildSearchReqLocation merchant.id merchantOpCityId sessiontoken sReq.dropAddrress sReq.customerLanguage dropLoc
        return (Nothing, Just toLocation, sReq.routeDistance, sReq.routeDuration, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
      _ -> return (Nothing, Nothing, sReq.routeDistance, sReq.routeDuration, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing) -- estimate distance and durations by user
  let localTimeZoneSeconds = transporterConfig.timeDiffFromUtc
  localTime <- getLocalCurrentTime localTimeZoneSeconds
  configVersionMap <- pure [] -- getConfigVersionMapForStickiness (cast merchantOpCityId) -- TODO: isn't used much, so fo
  (_, mbVersion) <- withTimeAPI "search" "getAppDynamicLogic" $ getAppDynamicLogic (cast merchantOpCityId) LYT.DYNAMIC_PRICING_UNIFIED localTime Nothing Nothing
  -- fare adjustments: decide the arm for every live adjustment ONCE per
  -- transaction (deterministic salted hash of the phone) and pin it BEFORE
  -- fare policies resolve — the resolution below and every later phase replay
  -- the pin. Idempotent, so re-running (or a shadow search) rewrites the same
  -- decisions.
  withTimeAPI "search" "decideAndPinFareAdjustments" $ SFA.decideAndPinFareAdjustments merchantOpCityId sReq.customerPhoneNum sReq.transactionId
  allFarePoliciesProduct <- withTimeAPI "search" "getAllFarePolicies" $ combineFarePoliciesProducts <$> (mapConcurrently (\tripCategory -> withTimeAPI "search" "getAllFarePoliciesProduct" $ getAllFarePoliciesProduct (Just possibleTripOption.schedule) merchant.id merchantOpCityId sReq.isDashboardRequest sReq.pickupLocation sReq.dropLocation sReq.fromSpecialLocationId sReq.toSpecialLocationId (Just sReq.transactionId) fromLocGeohashh toLocGeohash mbDistance mbDuration mbVersion tripCategory configVersionMap dpInputsSharing) possibleTripOption.tripCategories)
  when (null allFarePoliciesProduct.farePolicies) $ logError $ "No fare policies resolved for transactionId: " <> sReq.transactionId <> ", merchantOpCityId: " <> merchantOpCityId.getId <> ", tripCategories: " <> show possibleTripOption.tripCategories <> ", area: " <> show allFarePoliciesProduct.area <> ", specialLocationTag: " <> show allFarePoliciesProduct.specialLocationTag
  let mbAreaForVST =
        allFarePoliciesProduct.mbPickupDropArea
          <|> Just allFarePoliciesProduct.area
  mbVehicleServiceTier <- withTimeAPI "search" "getVehicleServiceTierForMeterRideSearch" $ getVehicleServiceTierForMeterRideSearch isMeterRideSearch driverIdForSearch configVersionMap
  let farePolicies = map (applyStateEntryPermitCharges interStateDestination) $ selectFarePolicy (fromMaybe 0 mbDistance) (fromMaybe 0 mbDuration) mbIsAutoRickshawAllowed mbIsTwoWheelerAllowed mbVehicleServiceTier allFarePoliciesProduct.farePolicies
  now <- getCurrentTime
  let resolvedArea = fromMaybe allFarePoliciesProduct.area allFarePoliciesProduct.mbPickupDropArea
  -- Spot ride: tiers with isSpotRideEnabled get an extra OneWayRideOtp quote, identical in
  -- fare to their normal one-way estimate -- see 'addSpotRidePolicies'.
  let farePoliciesWithSpotRide = addSpotRidePolicies allFarePoliciesProduct.vehicleServiceTierMap possibleTripOption.isScheduled farePolicies
  (canQueueUp, mbDefaultDriverExtra, mbPickupGateId) <- withTimeAPI "search" "getSpecialZoneQueueInfo" $ getSpecialZoneQueueInfo resolvedArea fromLocation
  let mbSpecialZoneGateId = if canQueueUp then mbPickupGateId else Nothing
  logDebug $ "Pickingup Gate info result : " <> show (mbPickupGateId, mbSpecialZoneGateId, mbDefaultDriverExtra)
  let spcllocationTag = maybe allFarePoliciesProduct.specialLocationTag (\_ -> allFarePoliciesProduct.specialLocationTag <&> (<> "_PickupZone")) mbSpecialZoneGateId
      specialLocName = allFarePoliciesProduct.specialLocationName
      specialLocationSupportNumber = allFarePoliciesProduct.specialLocationSupportNumber
      toLocation = withDropSpecialLocationArea spcllocationTag specialLocName <$> mbToLocation
  cityCurrency <- SMerchant.getCurrencyByMerchantOpCity merchantOpCityId
  customerCancellationDue <-
    if transporterConfig.canAddCancellationFee && sReq.isMultimodalSearch == Just False
      then do
        case sReq.customerPhoneNum of
          Just number -> do
            -- consent tag is only emitted at confirm, not search, so no consent to record yet here
            (riderDetails, isNewRider) <- withTimeAPI "search" "getRiderDetails" $ SRD.getRiderDetails cityCurrency merchant.id (Just merchantOpCityId) (fromMaybe "+91" merchant.mobileCountryCode) number sReq.bapId False Nothing
            -- A shadow search runs concurrently with the real one for the same rider, so
            -- both would try to insert the same new rider. Leave the insert to the real
            -- search; the dues on the freshly built record are what a new rider owes anyway.
            when (isNewRider && not sReq.isShadowSearch) $ QRD.create riderDetails
            return (Just riderDetails)
          Nothing -> do
            logWarning "Failed to calculate Customer Cancellation Dues as BAP Phone Number is NULL"
            return Nothing
      else return Nothing
  let mbDriverInfo = driverIdForSearch
  searchReq' <- withTimeAPI "search" "buildSearchRequest" $ buildSearchRequest sReq bapCity mbPickupGateId mbSpecialZoneGateId mbDefaultDriverExtra possibleTripOption.schedule possibleTripOption.isScheduled merchantId' merchantOpCityId customerCancellationDue fromLocation toLocation mbDistance mbDuration mbStaticDuration spcllocationTag specialLocName allFarePoliciesProduct.area allFarePoliciesProduct.pickupArea allFarePoliciesProduct.dropArea mbTollCharges mbTollNames mbTollIds mbIsCustomerPrefferedSearchRoute mbIsBlockedRoute cityCurrency cityDistanceUnit fromLocGeohashh toLocGeohash mbVersion stops mbDriverInfo configVersionMap
  -- Rider reschedule: the booking this search replaces, retired at the new booking's confirm.
  let searchReq = searchReq' {DSR.rescheduledFromBookingId = getId <$> rescheduledFromBookingId}
  whenJust mbSetRouteInfo $ \setRouteInfo -> setRouteInfo sReq.transactionId
  unless sReq.isShadowSearch $
    triggerSearchEvent SearchEventData {searchRequest = searchReq, merchantId = merchantId'}
  void $ withTimeAPI "search" "createSearchRequest" $ QSR.createDSReq searchReq

  unless sReq.isShadowSearch $ do
    fork "Add Namma Tags" $ do
      let tagData =
            Y.TagData
              { searchRequest = searchReq,
                area = show allFarePoliciesProduct.area,
                specialLocationTag = spcllocationTag,
                specialLocationName = allFarePoliciesProduct.specialLocationName
              }
      addNammaTags tagData
    fork "Updating Demand Hotspots on search" $ do
      DemandHotspots.updateDemandHotspotsOnSearch searchReq.id merchantOpCityId transporterConfig sReq.pickupLocation (DemandHotspots.tripOptionFromCategories possibleTripOption.tripCategories) possibleTripOption.isScheduled

  -- considerDriversForSearch is permanently off platform-wide (confirmed, not just today's
  -- default) -- see selectDriversAndMatchFarePolicies for what that means for driver pool
  -- computation at this stage.
  (pool, selectedFarePolicies) <- withTimeAPI "search" "selectDriversAndMatchFarePolicies" $ selectDriversAndMatchFarePolicies merchant merchantOpCityId fromLocation searchReq possibleTripOption.isScheduled allFarePoliciesProduct.area farePoliciesWithSpotRide
  let driverPool = nonEmpty pool
  navGateMap <- withTimeAPI "search" "buildNavGateMap" $ buildNavGateMap (SL.pickupSpecialZoneIdFromArea allFarePoliciesProduct.area)
  let buildEstimateHelper = buildEstimate merchantId' merchantOpCityId cityCurrency cityDistanceUnit (Just searchReq) possibleTripOption.schedule possibleTripOption.isScheduled sReq.returnTime sReq.roundTrip mbDistance spcllocationTag specialLocName mbTollInfo mbIsCustomerPrefferedSearchRoute mbIsBlockedRoute (length stops) searchReq.estimatedDuration transporterConfig navGateMap
  let buildQuoteHelper = buildQuote merchantOpCityId searchReq merchantId' possibleTripOption.schedule possibleTripOption.isScheduled sReq.returnTime sReq.roundTrip mbDistance mbDuration spcllocationTag mbTollInfo mbIsCustomerPrefferedSearchRoute mbIsBlockedRoute navGateMap
  logInfo $ "DEBUG: allFarePoliciesProduct area=" <> show allFarePoliciesProduct.area <> " farePoliciesCount=" <> show (length farePoliciesWithSpotRide) <> " selectedFarePoliciesCount=" <> show (length selectedFarePolicies) <> " tripCategories=" <> show possibleTripOption.tripCategories
  logInfo $ "DEBUG: selectedFarePolicies tripCategories=" <> show (map (\fp -> (fp.tripCategory, fp.vehicleServiceTier)) selectedFarePolicies)
  (estimates', quotes) <- withTimeAPI "search" "buildEstimatesAndQuotes" $ foldrM (\fp acc -> processPolicy buildEstimateHelper buildQuoteHelper fp configVersionMap acc mbAreaForVST) ([], []) selectedFarePolicies
  logInfo $ "DEBUG: estimates count=" <> show (length estimates') <> " quotes count=" <> show (length quotes)
  when (null estimates' && null quotes) $ logError $ "No estimates or quotes generated for searchRequestId: " <> searchReq.id.getId <> ", transactionId: " <> sReq.transactionId <> ", selectedFarePoliciesCount: " <> show (length selectedFarePolicies) <> ", riderPreferredOption: " <> show searchReq.riderPreferredOption <> ", tripCategory: " <> show searchReq.tripCategory <> ", hasToLocation: " <> show (isJust searchReq.toLocation)

  let mbAutoMaxFare = find (\est -> est.vehicleServiceTier == AUTO_RICKSHAW) estimates' <&> (.maxFare)
  estimates <-
    if isNothing reserveRideEstimate
      then do
        return $ maybe estimates' (\_ -> map (\DEst.Estimate {..} -> DEst.Estimate {eligibleForUpgrade = False, ..}) estimates') mbAutoMaxFare
      else do
        est <- transformReserveRideEsttoEst (fromJust reserveRideEstimate)
        return [est]

  withTimeAPI "search" "createEstimates" . void $ mapConcurrentlyInChunks 5 "createEstimate" QEst.create estimates
  withTimeAPI "search" "createQuotes" . void $ mapConcurrentlyInChunks 5 "createQuote" QQuote.create quotes

  unless sReq.isShadowSearch $ do
    forM_ estimates $ \est -> triggerEstimateEvent EstimateEventData {estimate = est, merchantId = merchantId'}
    fork "BPP search-stage ride-value histograms" $ do
      searchCityLabel <- SML.getCityLabel merchantOpCityId
      let searchMerchantLabel = merchant.shortId.getShortId
          searchDistEdges = SML.distanceBucketEdges transporterConfig
      forM_ estimates $ \est -> do
        let estVst = show est.vehicleServiceTier
            estDistBucket = SML.distanceBucketLabel searchDistEdges est.estimatedDistance
            estDistMeters = realToFrac (fromMaybe 0 est.estimatedDistance) :: Double
            estFareValue = realToFrac est.maxFare :: Double
        when (estDistMeters > 0) $
          Metrics.observePricePerKm searchMerchantLabel searchCityLabel estVst estDistBucket "search" (estFareValue / (estDistMeters / 1000))
        whenJust (est.fareParams >>= (.congestionCharge)) $ \congestionChargeVal ->
          Metrics.observeCongestionCharge searchMerchantLabel searchCityLabel estVst estDistBucket "search" (realToFrac congestionChargeVal)
      unless (null estimates) $ do
        let searchDistMeters = realToFrac (fromMaybe 0 mbDistance) :: Double
            searchDistBucket = SML.distanceBucketLabel searchDistEdges mbDistance
        when (searchDistMeters > 0) $
          Metrics.observeRideDistanceMeters searchMerchantLabel searchCityLabel "all" searchDistBucket "search" searchDistMeters

  driverInfoQuotes <- withTimeAPI "search" "addNearestDriverInfoQuotes" $ addNearestDriverInfo merchantOpCityId driverPool quotes configVersionMap (mbAreaForVST >>= SL.pickupSpecialZoneIdFromArea)
  driverInfoEstimates <- withTimeAPI "search" "addNearestDriverInfoEstimates" $ addNearestDriverInfo merchantOpCityId driverPool estimates configVersionMap (mbAreaForVST >>= SL.pickupSpecialZoneIdFromArea)
  buildDSearchResp fromLocation toLocation stops spcllocationTag searchMetricsMVar driverInfoQuotes driverInfoEstimates specialLocName specialLocationSupportNumber allFarePoliciesProduct.fareSettlementType now possibleTripOption.schedule sReq.isMultimodalSearch mbDuration
  where
    --   Check if the pickup gate supports queueing and get default driver extra.
    -- The pickupGateId is now extracted directly from the Area tag.
    getSpecialZoneQueueInfo :: SL.Area -> DLoc.Location -> Flow (Bool, Maybe HighPrecMoney, Maybe Text)
    getSpecialZoneQueueInfo SL.Default _ = pure (False, Nothing, Nothing)
    getSpecialZoneQueueInfo area fromLocation = do
      let pickupLatLong = LatLong fromLocation.lat fromLocation.lon
          mbSlId = case area of
            SL.Pickup slId _ -> Just slId
            SL.PickupDrop slId _ _ -> Just slId
            _ -> Nothing
      mbPickupZone <- case mbSlId of
        Just slId -> findGateInfoByLatLongWithinRadius slId pickupLatLong 2000.0
        Nothing -> pure Nothing
      logDebug $
        "getSpecialZoneQueueInfo area=" <> show area
          <> " pickupLatLong="
          <> show pickupLatLong
          <> " slId="
          <> show mbSlId
          <> " gateFound="
          <> show (isJust mbPickupZone)
          <> " canQueueUp="
          <> show ((.canQueueUpOnGate) <$> mbPickupZone)
      if ((.canQueueUpOnGate) <$> mbPickupZone) == Just True
        then pure (True, fmap (toHighPrecMoney . Money) . (.defaultDriverExtra) =<< mbPickupZone, (.id.getId) <$> mbPickupZone)
        else pure (False, Nothing, Nothing)

    combineFarePoliciesProducts :: [FarePoliciesProduct] -> FarePoliciesProduct
    combineFarePoliciesProducts products =
      FarePoliciesProduct
        { farePolicies = concatMap farePolicies products,
          area = maybe SL.Default (.area) $ listToMaybe products,
          specialLocationTag = listToMaybe products >>= (.specialLocationTag),
          specialLocationName = listToMaybe products >>= (.specialLocationName),
          specialLocationSupportNumber = listToMaybe products >>= (.specialLocationSupportNumber),
          fareSettlementType = listToMaybe products >>= (.fareSettlementType),
          mbPickupDropArea = listToMaybe products >>= (.mbPickupDropArea),
          -- Any trip category's: they all come from the same pickup and drop points.
          pickupArea = listToMaybe (mapMaybe (.pickupArea) products),
          dropArea = listToMaybe (mapMaybe (.dropArea) products),
          vehicleServiceTierMap = foldMap (.vehicleServiceTierMap) products
        }

    processPolicy ::
      (Bool -> DVST.VehicleServiceTier -> DFP.FullFarePolicy -> Flow DEst.Estimate) ->
      (Bool -> DVST.VehicleServiceTier -> DFP.FullFarePolicy -> Flow DQuote.Quote) ->
      DFP.FullFarePolicy ->
      [LYT.ConfigVersionMap] ->
      ([DEst.Estimate], [DQuote.Quote]) ->
      Maybe SL.Area ->
      Flow ([DEst.Estimate], [DQuote.Quote])
    processPolicy buildEstimateHelper buildQuoteHelper fp _configVersionMap (estimates, quotes) mbAreaForVST = do
      mbVehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityIdInRideFlow fp.vehicleServiceTier merchantOpCityId (mbAreaForVST >>= SL.pickupSpecialZoneIdFromArea)
      -- Resolve domain discount using the correct email domain per billing category
      mbBusinessDiscount <- CQDDC.resolveDomainDiscountPercentage merchantOpCityId sReq.businessEmailDomain sReq.businessEmailDomain SLT.BUSINESS fp.vehicleServiceTier
      mbPersonalDiscount <- CQDDC.resolveDomainDiscountPercentage merchantOpCityId sReq.emailDomain sReq.businessEmailDomain SLT.PERSONAL fp.vehicleServiceTier
      let fp' = fp{DFullFarePolicy.businessDiscountPercentage = mbBusinessDiscount <|> fp.businessDiscountPercentage, DFullFarePolicy.personalDiscountPercentage = mbPersonalDiscount <|> fp.personalDiscountPercentage} :: DFP.FullFarePolicy
      case mbVehicleServiceTierItem of
        Just vehicleServiceTierItem -> do
          isAllowed <- VSTAR.isAreaAllowedForVSTMaybe vehicleServiceTierItem mbAreaForVST
          unless isAllowed $
            logInfo $ "VST " <> show fp.vehicleServiceTier <> " skipped due to area restrictions for area: " <> show mbAreaForVST
          if isAllowed
            then case tripCategoryToPricingPolicy fp'.tripCategory of
              EstimateBased {..} -> buildEstimateHelper nightShiftOverlapChecking vehicleServiceTierItem fp' >>= \est -> pure (est : estimates, quotes)
              QuoteBased {..} -> buildQuoteHelper nightShiftOverlapChecking vehicleServiceTierItem fp' >>= \quote -> pure (estimates, quote : quotes)
            else pure (estimates, quotes)
        Nothing -> do
          logError $ "Vehicle service tier not found for " <> show fp'.vehicleServiceTier
          pure (estimates, quotes)

    buildDSearchResp fromLocation toLocation stops specialLocationTag searchMetricsMVar quotes estimates specialLocationName specialLocationSupportNumber fareSettlementType now startTime isMultimodalSearch mbEstimatedDuration = do
      merchantPaymentMethods <- CQMPM.findAllByMerchantOpCityId merchantOpCityId
      let paymentMethodsInfo = DMPM.mkPaymentMethodInfo <$> merchantPaymentMethods
      return $
        DSearchRes
          { provider = merchant,
            bapId = sReq.bapId,
            isScheduled = possibleTripOption.isScheduled,
            reservedTime = interCityReservedTime startTime sReq.returnTime <$> mbEstimatedDuration,
            ..
          }

    selectFarePolicy distance duration mbIsAutoRickshawAllowed mbIsTwoWheelerAllowed mbVehicleServiceTier =
      filter (\farePolicy -> isValid farePolicy mbVehicleServiceTier)
      where
        isValid farePolicy Nothing = checkDistanceBounds farePolicy && checkExtendUpto farePolicy && vehicleAllowedOnTollRoute farePolicy
        isValid farePolicy (Just vehicleServiceTier) = farePolicy.vehicleServiceTier == vehicleServiceTier && checkDistanceBounds farePolicy && checkExtendUpto farePolicy && vehicleAllowedOnTollRoute farePolicy

        vehicleAllowedOnTollRoute farePolicy = case farePolicy.vehicleServiceTier of
          AUTO_RICKSHAW -> fromMaybe True mbIsAutoRickshawAllowed
          AUTO_PLUS -> fromMaybe True mbIsAutoRickshawAllowed
          BIKE -> fromMaybe True mbIsTwoWheelerAllowed
          _ -> True

        checkDistanceBounds farePolicy = maybe True checkBounds farePolicy.allowedTripDistanceBounds

        checkBounds bounds = bounds.minAllowedTripDistance <= distance && distance <= bounds.maxAllowedTripDistance

        checkExtendUpto farePolicy = case farePolicy.farePolicyDetails of
          DFP.RentalDetails det -> checkLimits det
          _ -> True
          where
            checkLimits det =
              let distInKm = distance.getMeters `div` 1000
                  timeInHr = duration.getSeconds `div` 3600
                  includedKm = (timeInHr * det.includedKmPerHr.getKilometers)
                  maxAllowed = min (min det.maxAdditionalKmsLimit.getKilometers includedKm) (det.totalAdditionalKmsLimit.getKilometers - includedKm)
               in distInKm - includedKm <= maxAllowed

    addNammaTags :: Y.TagData -> Flow ()
    addNammaTags tagData = do
      newSearchTags <- withTryCatch "computeNammaTags:Search" (LYDL.computeNammaTagsWithDebugLog LYDL.Driver (cast tagData.searchRequest.merchantOperatingCityId) Yudhishthira.Search (Just tagData.searchRequest.transactionId) tagData)
      let tags = tagData.searchRequest.searchTags <> eitherToMaybe newSearchTags
      QSR.updateSearchTags tags tagData.searchRequest.id

    mkBapMetaData :: Flow BapMetadata
    mkBapMetaData = do
      now <- getCurrentTime
      return $
        BapMetadata
          { id = Id sReq.bapId,
            domain = Just $ show Domain.MOBILITY,
            name = "THIRD PARTY BAP",
            logoUrl = Nothing, -- TODO: Parse this from on_search req
            staticTermsUrl = Nothing, -- populated later, if at all, by Beckn.OnDemand.Utils.OndcScheduledRide.Common (ONDC scheduled-ride pilot only)
            offlineContract = Nothing, -- populated later, if at all, by Beckn.OnDemand.Utils.OndcScheduledRide.Common (ONDC scheduled-ride pilot only)
            supportEmail = Nothing,
            supportPhone = Nothing,
            supportUrl = Nothing,
            createdAt = now,
            updatedAt = now
          }

    getVehicleServiceTierForMeterRideSearch :: Maybe Bool -> Maybe (Id DP.Person) -> [LYT.ConfigVersionMap] -> Flow (Maybe STT.ServiceTierType)
    getVehicleServiceTierForMeterRideSearch (Just True) (Just driverId) _configVersionMap = do
      QVehicle.findById driverId >>= \case
        Just vehicle -> do
          mbVst <- CQVST.findByServiceTierTypeAndCityIdInRideFlow (DVST.castVariantToServiceTier vehicle.variant) merchantOpCityId Nothing
          pure $ mbVst <&> (.serviceTierType)
        Nothing -> pure Nothing
    getVehicleServiceTierForMeterRideSearch _ _ _ = pure Nothing

addNearestDriverInfo ::
  (HasField "vehicleServiceTier" a ServiceTierType) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe (NonEmpty DriverPoolResult) ->
  [a] ->
  [LYT.ConfigVersionMap] ->
  Maybe Text ->
  Flow [(a, DVST.VehicleServiceTier, Maybe NearestDriverInfo, Maybe BaseUrl)]
addNearestDriverInfo merchantOpCityId Nothing estdOrQuotes _configInExperimentVersions mbSpecialLocationId = do
  forM estdOrQuotes $ \estdOrQuote -> do
    vehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityIdInRideFlow estdOrQuote.vehicleServiceTier merchantOpCityId mbSpecialLocationId >>= fromMaybeM (VehicleServiceTierNotFound (show estdOrQuote.vehicleServiceTier))
    return (estdOrQuote, vehicleServiceTierItem, Nothing, vehicleServiceTierItem.vehicleIconUrl)
addNearestDriverInfo merchantOpCityId (Just driverPool) estdOrQuotes _configInExperimentVersions mbSpecialLocationId = do
  let mapOfDPRByServiceTier = foldl (\m dpr -> M.insertWith (<>) dpr.serviceTier (pure dpr) m) mempty driverPool
  traverse (matchInputWithNearestDriver mapOfDPRByServiceTier) estdOrQuotes
  where
    matchInputWithNearestDriver ::
      (HasField "vehicleServiceTier" a ServiceTierType) =>
      M.Map ServiceTierType (NonEmpty DriverPoolResult) ->
      a ->
      Flow (a, DVST.VehicleServiceTier, Maybe NearestDriverInfo, Maybe BaseUrl)
    matchInputWithNearestDriver driverPools input = do
      vehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityIdInRideFlow input.vehicleServiceTier merchantOpCityId mbSpecialLocationId >>= fromMaybeM (VehicleServiceTierNotFound (show input.vehicleServiceTier))
      let driverPool' = M.lookup input.vehicleServiceTier driverPools
      case driverPool' of
        Nothing -> return (input, vehicleServiceTierItem, Nothing, vehicleServiceTierItem.vehicleIconUrl)
        Just dp -> do
          let driverLatLongs = fmap (\x -> LatLong x.lat x.lon) dp
              distanceToNearestDriver = NE.head dp & (.distanceToPickup)
              locationId = NE.head dp & (.driverId) & (.getId)
              nearestDriverInfo = NearestDriverInfo {..}
          return (input, vehicleServiceTierItem, Just nearestDriverInfo, vehicleServiceTierItem.vehicleIconUrl)

-- considerDriversForSearch is permanently off platform-wide (confirmed product decision, not
-- a today-only default), so the general driver-pool computation this used to gate is dead
-- code and has been removed entirely. The only check left is the per-tier
-- availabilityCheckConfig one (e.g. Mahila Shakti's) -- that one always ran independent of
-- this flag and must keep doing so, since "always show regardless of any real driver nearby"
-- is exactly the bad UX it exists to prevent for a small, tag-gated cohort. Tiers without a
-- dedicated availabilityCheckConfig keep the platform's existing "always show" behaviour.
selectDriversAndMatchFarePolicies :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> DLoc.Location -> DSR.SearchRequest -> Bool -> SL.Area -> [DFP.FullFarePolicy] -> Flow ([DriverPoolResult], [DFP.FullFarePolicy])
selectDriversAndMatchFarePolicies merchant merchantOpCityId fromLocation searchReq isScheduled area farePolicies = do
  cityServiceTiers <- CQVST.findAllByMerchantOpCityIdInRideFlow merchantOpCityId (SL.pickupSpecialZoneIdFromArea area)
  let vstByType = M.fromList $ map (\vst -> (vst.serviceTierType, vst)) cityServiceTiers
      needsLiveCheck fp =
        not (isScheduled || skipDriverPoolCheck fp.tripCategory)
          && isJust (M.lookup fp.vehicleServiceTier vstByType >>= (.availabilityCheckConfig))
      -- One nearByTagDriverIds call per distinct vehicleServiceTier, not per fare policy --
      -- farePolicies is built by concatenating results across possibleTripOption.tripCategories,
      -- so the same tier commonly appears more than once here; querying LTS once per duplicate
      -- would be redundant, sequential, avoidable latency on every search with a configured tier.
      tiersNeedingLiveCheck =
        M.fromList
          [ (fp.vehicleServiceTier, cfg)
            | fp <- farePolicies,
              needsLiveCheck fp,
              Just cfg <- [M.lookup fp.vehicleServiceTier vstByType >>= (.availabilityCheckConfig)]
          ]
  nearbyByTier <-
    forM (M.toList tiersNeedingLiveCheck) $ \(tier, cfg) ->
      (tier,cfg,) <$> LTSFlow.nearByTagDriverIds fromLocation.lat fromLocation.lon (show tier) cfg.radiusMeters.getMeters merchant.id
  availabilityByTier <-
    fmap M.fromList $
      forM nearbyByTier $ \(tier, cfg, mbDriverIds) ->
        (tier,) <$> maybe (pure True) (hasMinDriversWithMetPreferences merchant searchReq cfg.minDriverCount) mbDriverIds
  let checkAvailabilityConfigOnly fp =
        if isScheduled || skipDriverPoolCheck fp.tripCategory
          then True
          else case M.lookup fp.vehicleServiceTier vstByType >>= (.availabilityCheckConfig) of
            Nothing -> True
            Just _ -> fromMaybe True (M.lookup fp.vehicleServiceTier availabilityByTier)
  pure ([], filter checkAvailabilityConfigOnly farePolicies)

-- | Whether at least minDriverCount nearby drivers have their own preferences fully met by this ride, read and
-- scored the way auto-assign does; a driver with no pool data doesn't count. The pool data is read in one batch,
-- then lock-refreshed and scored 5 * minDriverCount drivers at a time, stopping once enough match or after 10 rounds.
-- If the read fails the tier is hidden.
hasMinDriversWithMetPreferences :: DM.Merchant -> DSR.SearchRequest -> Int -> [Id DP.Person] -> Flow Bool
hasMinDriversWithMetPreferences merchant searchReq requiredDrivers driverIds
  | requiredDrivers <= 0 = pure True
  | length (take requiredDrivers driverIds) < requiredDrivers = pure False
  | otherwise = do
    now <- getCurrentTime
    result <-
      withTryCatch "getDriverPoolDataBatch:estimatePreferenceCheck" $
        DPD.getDriverPoolDataBatch (map cast (take (maxProcessingChunks * processingChunkSize) driverIds)) >>= countMatches now 0
    case result of
      Left err -> do
        logError $ "Estimate preference check failed, hiding the tier: " <> show err
        pure False
      Right hasEnough -> pure hasEnough
  where
    maxProcessingChunks = 10
    processingChunkSize = 5 * requiredDrivers
    countMatches _ _ [] = pure False
    countMatches now matchedCount remainingDrivers = do
      let (currentChunk, nextDrivers) = splitAt processingChunkSize remainingDrivers
      refreshedChunk <- DPDBuilder.refreshPreferenceLocks merchant.onlinePayment (fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled) currentChunk
      let newMatchedCount = matchedCount + length (take (requiredDrivers - matchedCount) (filter (meetsPreferences now) refreshedChunk))
      if newMatchedCount >= requiredDrivers then pure True else countMatches now newMatchedCount nextDrivers
    meetsPreferences now dpd = computePreferenceMatchScore (driverPreferenceChecks searchReq searchReq.estimatedDistance (preferencesOf now dpd)) == 1.0
    preferencesOf now dpd =
      DriverPreferences
        { driverTags = YTools.convertTags (YTools.filterExpiredTags' now (fromMaybe [] dpd.driverTag)),
          minRideDistance = dpd.tripDistanceMinThreshold,
          maxRideDistance = dpd.tripDistanceMaxThreshold,
          isPetModeEnabled = dpd.isPetModeEnabled
        }

buildSearchRequest ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    HasField "searchRequestExpirationSeconds" r NominalDiffTime,
    HasField "searchRequestExpirationSecondsForMultimodal" r NominalDiffTime,
    HasField "cloudType" r (Maybe CloudType)
  ) =>
  DSearchReq ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe HighPrecMoney ->
  UTCTime ->
  Bool ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DRD.RiderDetails ->
  DLoc.Location ->
  Maybe DLoc.Location ->
  Maybe Meters ->
  Maybe Seconds ->
  Maybe Seconds ->
  Maybe Text ->
  Maybe Text ->
  SL.Area ->
  Maybe SL.Area ->
  Maybe SL.Area ->
  Maybe HighPrecMoney ->
  Maybe [Text] ->
  Maybe [Text] ->
  Maybe Bool ->
  Maybe Bool ->
  Currency ->
  DistanceUnit ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  [DLoc.Location] ->
  Maybe (Id DP.Person) ->
  [ConfigVersionMap] ->
  m DSR.SearchRequest
buildSearchRequest DSearchReq {..} bapCity mbPickupGateId mbSpecialZoneGateId mbDefaultDriverExtra startTime isScheduled providerId merchantOpCityId cancellationDues fromLocation mbToLocation mbDistance mbDuration mbStaticDuration specialLocationTag mbSpecialLocName area mbPickupArea mbDropArea tollCharges tollNames tollIds isCustomerPrefferedSearchRoute isBlockedRoute currency distanceUnit fromLocGeohash toLocGeohash dynamicPricingLogicVersion stops' mbDriverInfo configVersionMap = do
  uuid <- generateGUID
  now <- getCurrentTime
  cloudType <- asks (.cloudType)
  validTill <-
    case isMultimodalSearch of
      Just True -> do
        searchRequestExpirationSecondsForMultimodal <- asks (.searchRequestExpirationSecondsForMultimodal)
        return $ searchRequestExpirationSecondsForMultimodal `addUTCTime` startTime
      _ -> do
        searchRequestExpirationSeconds <- asks (.searchRequestExpirationSeconds)
        return $ searchRequestExpirationSeconds `addUTCTime` startTime
  pure
    DSR.SearchRequest
      { id = Id uuid,
        messageId = Nothing,
        area = Just area,
        -- The pickup and drop special locations, whichever fare was picked.
        pickupArea = mbPickupArea,
        dropArea = mbDropArea,
        bapCity = Just bapCity,
        bapCountry = Just bapCountry,
        autoAssignEnabled = Nothing,
        merchantOperatingCityId = merchantOpCityId,
        toLocation = mbToLocation,
        estimatedDistance = mbDistance,
        estimatedDuration = mbDuration,
        estimatedStaticDuration = mbStaticDuration,
        riderId = Nothing,
        riderName = Nothing,
        createdAt = now,
        driverDefaultExtraFee = mbDefaultDriverExtra,
        pickupZoneGateId = mbSpecialZoneGateId,
        pickupGateId = mbPickupGateId,
        customerCancellationDues = Just (maybe 0 (.cancellationDues) cancellationDues),
        customerCancellationDuesTaxBreakup = cancellationDues >>= (.cancellationDuesTaxBreakup),
        customerCancellationDuesCommission = cancellationDues >>= (.cancellationDuesCommission),
        customerCancellationDuesCommissionTaxBreakup = cancellationDues >>= (.cancellationDuesCommissionTaxBreakup),
        currency,
        roundTrip = Just roundTrip,
        isAdvanceBookingEnabled = False,
        searchTags = Nothing,
        tripCategory = Nothing,
        poolingLogicVersion = Nothing,
        poolingConfigVersion = Nothing,
        stops = stops',
        hasStops = Just . not $ null stops',
        driverIdForSearch = mbDriverInfo,
        rescheduledFromBookingId = Nothing, -- set by 'handler' once validated
        configInExperimentVersions = configVersionMap,
        parcelType = Nothing,
        parcelQuantity = Nothing,
        preferSafetyPlus = False,
        isPetRide = False,
        numberOfLuggages = numberOfLuggages,
        numberOfCheckInBags = Nothing,
        numberOfCabinBags = Nothing,
        numberOfPassengers = Nothing,
        cloudType = cloudType,
        specialLocationName = mbSpecialLocName,
        ..
      }

tollDetailsForVehicleServiceTier :: Maybe TollInfo -> ServiceTierType -> (Maybe HighPrecMoney, Maybe [Text], Maybe [Text])
tollDetailsForVehicleServiceTier Nothing _ = (Nothing, Nothing, Nothing)
tollDetailsForVehicleServiceTier (Just tollInfo) vehicleServiceTier =
  tollChargeDetailsToMaybe $
    case vehicleServiceTier of
      AUTO_RICKSHAW -> tollInfo.autoRickshawTollChargeDetails
      AUTO_PLUS -> tollInfo.autoRickshawTollChargeDetails
      BIKE -> tollInfo.twoWheelerTollChargeDetails
      _ -> TollChargeDetails tollInfo.tollCharges tollInfo.tollNames tollInfo.tollIds
  where
    tollChargeDetailsToMaybe TollChargeDetails {..}
      | tollCharges > 0 && not (null tollNames) = (Just tollCharges, Just tollNames, Just tollIds)
      | otherwise = (Nothing, Nothing, Nothing)

-- | Pickup special-location gates keyed by gate id, fetched once per search (empty if no pickup zone).
buildNavGateMap ::
  (EsqDBFlow m r, CacheFlow m r, EsqDBReplicaFlow m r) =>
  Maybe Text ->
  m (M.Map Text GExtra.GateInfo)
buildNavGateMap Nothing = pure M.empty
buildNavGateMap (Just slId) = do
  gates <- getGatesBySpecialLocationIdCached (Id slId)
  pure $ M.fromList $ map (\(g, _) -> (g.id.getId, g)) gates

-- | Per-tripCategory pickup-gate navigation instruction, resolved purely from the gate map.
resolveGateNavigationInstruction :: M.Map Text GExtra.GateInfo -> Maybe SL.Area -> Text -> Maybe Text
resolveGateNavigationInstruction gateMap mbArea tripCategoryKey = do
  gateId <- mbArea >>= SL.pickupGateIdFromArea
  gate <- M.lookup gateId gateMap
  GExtra.navigationInstructionFor gate tripCategoryKey

buildQuote ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    HasField "searchRequestExpirationSeconds" r NominalDiffTime
  ) =>
  Id DMOC.MerchantOperatingCity ->
  DSR.SearchRequest ->
  Id DM.Merchant ->
  UTCTime ->
  Bool ->
  Maybe UTCTime ->
  Bool ->
  Maybe Meters ->
  Maybe Seconds ->
  Maybe Text ->
  Maybe TollInfo ->
  Maybe Bool ->
  Maybe Bool ->
  M.Map Text GExtra.GateInfo ->
  Bool ->
  DVST.VehicleServiceTier ->
  DFP.FullFarePolicy ->
  m DQuote.Quote
buildQuote merchantOpCityId searchRequest transporterId pickupTime isScheduled returnTime roundTrip mbDistance mbDuration specialLocationTag mbTollInfo isCustomerPrefferedSearchRoute isBlockedRoute navGateMap nightShiftOverlapChecking vehicleServiceTierItem fullFarePolicy = do
  let dist = fromMaybe 0 mbDistance
      (vehicleTollCharges, vehicleTollNames, _) = tollDetailsForVehicleServiceTier mbTollInfo fullFarePolicy.vehicleServiceTier
  fareParams <-
    FC.calculateFareParameters
      CalculateFareParametersParams
        { farePolicy = fullFarePolicy,
          sharing = Nothing,
          computationPhase = FCEstimate,
          mbCapConfig = Nothing,
          mbEstimateFareParams = Nothing,
          paymentChargeDetails = Nothing,
          buyerOfferDiscount = Nothing,
          actualDistance = Just dist,
          rideTime = pickupTime,
          returnTime,
          roundTrip,
          waitingTime = Nothing,
          stopWaitingTimes = [],
          actualRideDuration = Nothing,
          vehicleAge = Nothing,
          driverSelectedFare = Nothing,
          customerExtraFee = Nothing,
          negativeFareAdjustment = Nothing,
          petCharges = Nothing,
          addOnCharges = Nothing,
          negotiatedFareDelta = Nothing,
          rideEditCharge = Nothing,
          acUpgradeCharge = Nothing,
          nightShiftCharge = Nothing,
          estimatedCongestionCharge = Nothing,
          isScheduled = isScheduled,
          customerCancellationDues = searchRequest.customerCancellationDues,
          customerCancellationDuesTaxBreakup = searchRequest.customerCancellationDuesTaxBreakup,
          nightShiftOverlapChecking = nightShiftOverlapChecking,
          estimatedDistance = searchRequest.estimatedDistance,
          estimatedRideDuration = searchRequest.estimatedDuration,
          estimatedRideStaticDuration = searchRequest.estimatedStaticDuration,
          timeDiffFromUtc = Nothing,
          tollCharges = vehicleTollCharges,
          isManualTollCharge = False,
          currency = searchRequest.currency,
          noOfStops = length searchRequest.stops,
          shouldApplyBusinessDiscount = False,
          shouldApplyPersonalDiscount = True,
          distanceUnit = searchRequest.distanceUnit,
          merchantOperatingCityId = merchantOpCityId,
          mbAdditonalChargeCategories = Nothing,
          numberOfLuggages = searchRequest.numberOfLuggages,
          excessLuggageHalfUnits = Nothing,
          pickupGateId = searchRequest.pickupGateId,
          fareSettlementType = fullFarePolicy.fareSettlementType,
          isParkingFeeExempt = False
        }
  let estimatedFare = fareSum fareParams (Just [])
  quoteId <- Id <$> generateGUID
  void $
    if keepFarePolicyForWholeTrip isScheduled fullFarePolicy.tripCategory
      then cacheFarePolicyByScheduledEstOrQuoteId quoteId.getId pickupTime returnTime fullFarePolicy
      else cacheFarePolicyByQuoteId quoteId.getId fullFarePolicy
  now <- getCurrentTime
  -- Keeping quote expiry as search request expiry. Slack discussion: https://juspay.slack.com/archives/C0139KHBFU1/p1683349807003679
  searchRequestExpirationSeconds <- asks (.searchRequestExpirationSeconds)
  let validTill = searchRequestExpirationSeconds `addUTCTime` now
      estimatedFinishTime = (\duration -> fromIntegral duration `addUTCTime` now) <$> mbDuration
      isTollApplicable = isTollApplicableForTrip fullFarePolicy.vehicleServiceTier fullFarePolicy.tripCategory
      navigationInstruction = resolveGateNavigationInstruction navGateMap fullFarePolicy.mbArea (show fullFarePolicy.tripCategory)
      -- Only derived spot quotes get the spot label; native (e.g. airport) OTP quotes keep the tier's own name.
      isSpotRideQuote = fullFarePolicy.isDerived == Just True
      -- Dashboard-configured spotServiceTierName wins when set; otherwise "Spot " <> the
      -- tier's normal name (e.g. "Spot Auto").
      vehicleServiceTierDisplayName =
        if isSpotRideQuote
          then fromMaybe ("Spot " <> vehicleServiceTierItem.name) vehicleServiceTierItem.spotServiceTierName
          else vehicleServiceTierItem.name
  pure
    DQuote.Quote
      { id = quoteId,
        searchRequestId = searchRequest.id,
        providerId = transporterId,
        distance = mbDistance,
        vehicleServiceTier = fullFarePolicy.vehicleServiceTier,
        vehicleServiceTierName = Just vehicleServiceTierDisplayName,
        tripCategory = fullFarePolicy.tripCategory,
        farePolicy = Just $ DFP.fullFarePolicyToFarePolicy fullFarePolicy,
        tollNames = if isTollApplicable then vehicleTollNames else Nothing,
        createdAt = now,
        updatedAt = now,
        currency = searchRequest.currency,
        distanceUnit = searchRequest.distanceUnit,
        merchantOperatingCityId = Just merchantOpCityId,
        area = fullFarePolicy.mbArea >>= (\a -> if a == SL.Default then Nothing else Just (SL.areaToText a)),
        addOnData = [],
        isDerived = isSpotRideQuote,
        ..
      }

buildEstimate ::
  (EsqDBFlow m r, CacheFlow m r, EsqDBReplicaFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Currency ->
  DistanceUnit ->
  Maybe DSR.SearchRequest ->
  UTCTime ->
  Bool ->
  Maybe UTCTime ->
  Bool ->
  Maybe Meters ->
  Maybe Text ->
  Maybe Text ->
  Maybe TollInfo ->
  Maybe Bool ->
  Maybe Bool ->
  Int ->
  Maybe Seconds ->
  DTMT.TransporterConfig ->
  M.Map Text GExtra.GateInfo ->
  Bool ->
  DVST.VehicleServiceTier ->
  DFP.FullFarePolicy ->
  m DEst.Estimate
buildEstimate merchantId merchantOperatingCityId currency distanceUnit mbSearchReq startTime isScheduled returnTime roundTrip mbDistance specialLocationTag mbSpecialLocName mbTollInfo isCustomerPrefferedSearchRoute isBlockedRoute noOfStops mbEstimatedDuration transporterConfig navGateMap nightShiftOverlapChecking vehicleServiceTierItem fullFarePolicy = do
  let dist = fromMaybe 0 mbDistance -- TODO: Fix Later
      isAmbulanceEstimate = isAmbulanceTrip fullFarePolicy.tripCategory
      (vehicleTollCharges, vehicleTollNames, vehicleTollIds) = tollDetailsForVehicleServiceTier mbTollInfo fullFarePolicy.vehicleServiceTier
  (minFareParams, maxFareParams) <- do
    let params =
          CalculateFareParametersParams
            { farePolicy = fullFarePolicy,
              sharing = Nothing,
              computationPhase = FCEstimate,
              mbCapConfig = Nothing,
              mbEstimateFareParams = Nothing,
              paymentChargeDetails = Nothing,
              buyerOfferDiscount = Nothing,
              actualDistance = Just dist,
              rideTime = startTime,
              returnTime,
              roundTrip,
              waitingTime = Nothing,
              stopWaitingTimes = [],
              actualRideDuration = Nothing,
              vehicleAge = Nothing,
              driverSelectedFare = Nothing,
              customerExtraFee = Nothing,
              negativeFareAdjustment = Nothing,
              petCharges = Nothing,
              addOnCharges = Nothing,
              negotiatedFareDelta = Nothing,
              rideEditCharge = Nothing,
              acUpgradeCharge = Nothing,
              nightShiftCharge = Nothing,
              customerCancellationDues = mbSearchReq >>= (.customerCancellationDues),
              customerCancellationDuesTaxBreakup = mbSearchReq >>= (.customerCancellationDuesTaxBreakup),
              estimatedCongestionCharge = Nothing,
              isScheduled = isScheduled,
              nightShiftOverlapChecking = nightShiftOverlapChecking,
              estimatedDistance = Nothing,
              estimatedRideDuration = mbEstimatedDuration,
              estimatedRideStaticDuration = mbSearchReq >>= (.estimatedStaticDuration),
              timeDiffFromUtc = Nothing,
              tollCharges = vehicleTollCharges,
              isManualTollCharge = False,
              noOfStops,
              currency,
              distanceUnit,
              shouldApplyBusinessDiscount = False,
              shouldApplyPersonalDiscount = False,
              merchantOperatingCityId = merchantOperatingCityId,
              mbAdditonalChargeCategories = Nothing,
              numberOfLuggages = mbSearchReq >>= (.numberOfLuggages),
              excessLuggageHalfUnits = Nothing,
              pickupGateId = mbSearchReq >>= (.pickupGateId),
              fareSettlementType = fullFarePolicy.fareSettlementType,
              isParkingFeeExempt = False
            }
    fareParamsMax <- FC.calculateFareParameters params
    fareParamsMin <-
      if isAmbulanceEstimate
        then FC.calculateFareParameters params {SharedLogic.FareCalculator.vehicleAge = Just 100000} -- high value
        else return fareParamsMax
    return (fareParamsMin, fareParamsMax)
  let businessDiscount = if isJust fullFarePolicy.businessDiscountPercentage then fullFarePolicy.businessDiscountPercentage >>= computeRideDiscount maxFareParams.fareParametersDetails maxFareParams.baseFare maxFareParams.congestionCharge maxFareParams.nightShiftCharge maxFareParams.stopCharges maxFareParams.minimumFareAddition else Nothing
  let personalDiscount = if isJust fullFarePolicy.personalDiscountPercentage then fullFarePolicy.personalDiscountPercentage >>= computeRideDiscount maxFareParams.fareParametersDetails maxFareParams.baseFare maxFareParams.congestionCharge maxFareParams.nightShiftCharge maxFareParams.stopCharges maxFareParams.minimumFareAddition else Nothing
  estimateId <- Id <$> generateGUID
  now <- getCurrentTime
  void $
    if keepFarePolicyForWholeTrip isScheduled fullFarePolicy.tripCategory
      then cacheFarePolicyByScheduledEstOrQuoteId estimateId.getId startTime returnTime fullFarePolicy
      else cacheFarePolicyByEstimateId estimateId.getId fullFarePolicy
  rideCommissionCharges <- FC.calculateCommission minFareParams (Just fullFarePolicy)
  let cancellationDuesCommissionCharges = FC.calculateCancellationDuesCommission (mbSearchReq >>= (.customerCancellationDuesCommission)) minFareParams
  -- The estimate carries ONE commission figure: ride + cancellation.
  let commissionCharges = case (rideCommissionCharges, cancellationDuesCommissionCharges) of
        (Nothing, Nothing) -> Nothing
        (a, b) -> Just (fromMaybe 0 a + fromMaybe 0 b)
  let pickupChargesMaxx = case fullFarePolicy.farePolicyDetails of
        DFP.ProgressiveDetails progressiveDetails ->
          if progressiveDetails.pickupCharges.pickupChargesMin == progressiveDetails.pickupCharges.pickupChargesMax then 0 else progressiveDetails.pickupCharges.pickupChargesMax - progressiveDetails.pickupCharges.pickupChargesMin
        _ -> 0
  let mbDriverExtraFeeBounds = DFP.findDriverExtraFeeBoundsByDistance dist <$> fullFarePolicy.driverExtraFeeBounds
      minFare = fareSum minFareParams (Just []) + maybe 0.0 (.minFee) mbDriverExtraFeeBounds
      maxFare = fareSum maxFareParams (Just []) + maybe 0.0 (.maxFee) mbDriverExtraFeeBounds + pickupChargesMaxx
  let isTollApplicable = isTollApplicableForTrip fullFarePolicy.vehicleServiceTier fullFarePolicy.tripCategory
      navigationInstruction = resolveGateNavigationInstruction navGateMap fullFarePolicy.mbArea (show fullFarePolicy.tripCategory)
  pure
    DEst.Estimate
      { id = estimateId,
        requestId = maybe (Id "") (.id) mbSearchReq,
        vehicleServiceTier = fullFarePolicy.vehicleServiceTier,
        vehicleServiceTierName = Just vehicleServiceTierItem.name,
        driverExtraFeeBounds = mbDriverExtraFeeBounds,
        tripCategory = fullFarePolicy.tripCategory,
        estimatedDistance = mbDistance,
        estimatedDuration = maybe Nothing (.estimatedDuration) mbSearchReq,
        fromLocGeohash = maybe Nothing (.fromLocGeohash) mbSearchReq,
        currency,
        fareParams = Just maxFareParams,
        farePolicy = Just $ DFP.fullFarePolicyToFarePolicy fullFarePolicy,
        tipOptions = fullFarePolicy.tipOptions,
        negativeFareSuggestion = mkNegativeFareSuggestion transporterConfig fullFarePolicy mbDistance maxFareParams,
        specialLocationTag = specialLocationTag,
        specialLocationName = mbSpecialLocName,
        isScheduled = isScheduled,
        tollNames = if isTollApplicable then vehicleTollNames else Nothing,
        tollIds = if isTollApplicable then vehicleTollIds else Nothing,
        dpVersion = fullFarePolicy.dpVersion,
        congestionMultiplier = DFP.congestionChargeMultiplierToCentesimal <$> fullFarePolicy.congestionChargeMultiplier,
        createdAt = now,
        updatedAt = now,
        eligibleForUpgrade = False,
        supplyDemandRatioToLoc = fullFarePolicy.mbSupplyDemandRatioToLoc,
        supplyDemandRatioFromLoc = fullFarePolicy.mbSupplyDemandRatioFromLoc,
        mbActualQARFromLocGeohash = fullFarePolicy.mbActualQARFromLocGeohash,
        mbActualQARCity = fullFarePolicy.mbActualQARCity,
        smartTipSuggestion = fullFarePolicy.smartTipSuggestion,
        smartTipReason = fullFarePolicy.smartTipReason,
        shadowSurgeMultiplier = fullFarePolicy.shadowSurgeMultiplier,
        shadowSurgeVersion = fullFarePolicy.shadowSurgeVersion,
        fareAdjustmentId = fullFarePolicy.fareAdjustmentId,
        fareAdjustmentArm = fullFarePolicy.fareAdjustmentArm,
        merchantId = Just merchantId,
        merchantOperatingCityId = Just merchantOperatingCityId,
        mbActualQARCityPast = (.mbActualQARCityPast) =<< fullFarePolicy.congestionChargeData,
        mbActualQARFromLocGeohashDistance = (.mbActualQARFromLocGeohashDistance) =<< fullFarePolicy.congestionChargeData,
        mbActualQARFromLocGeohashDistancePast = (.mbActualQARFromLocGeohashDistancePast) =<< fullFarePolicy.congestionChargeData,
        mbActualQARFromLocGeohashPast = (.mbActualQARFromLocGeohashPast) =<< fullFarePolicy.congestionChargeData,
        mbCongestionCity = (.mbCongestionCity) =<< fullFarePolicy.congestionChargeData,
        mbCongestionCityPast = (.mbCongestionCityPast) =<< fullFarePolicy.congestionChargeData,
        mbCongestionFromLocGeohash = (.mbCongestionFromLocGeohash) =<< fullFarePolicy.congestionChargeData,
        mbCongestionFromLocGeohashDistance = (.mbCongestionFromLocGeohashDistance) =<< fullFarePolicy.congestionChargeData,
        mbCongestionFromLocGeohashDistancePast = (.mbCongestionFromLocGeohashDistancePast) =<< fullFarePolicy.congestionChargeData,
        mbCongestionFromLocGeohashPast = (.mbCongestionFromLocGeohashPast) =<< fullFarePolicy.congestionChargeData,
        area = fullFarePolicy.mbArea >>= (\a -> if a == SL.Default then Nothing else Just (SL.areaToText a)),
        ..
      }

mkNegativeFareSuggestion ::
  DTMT.TransporterConfig ->
  DFP.FullFarePolicy ->
  Maybe Meters ->
  DFareParameters.FareParameters ->
  Maybe HighPrecMoney
mkNegativeFareSuggestion transporterConfig fullFarePolicy mbDistance fareParams = do
  threshold <- transporterConfig.negativeFareAdjustmentCongestionThreshold
  minDistanceMeters <- transporterConfig.negativeFareAdjustmentMinDistanceMeters
  maxAmount <- transporterConfig.negativeFareAdjustmentMaxAmount
  distance <- mbDistance
  congestionChargeMultiplier <- fullFarePolicy.congestionChargeMultiplier
  let (partOfNightShiftCharge, _, _) = countFullFareOfParamsDetails fareParams.fareParametersDetails
      fullRideCost = fareParams.baseFare + partOfNightShiftCharge
      congestionBase = case congestionChargeMultiplier of
        DFP.BaseFareAndExtraDistanceFare _ -> fullRideCost
        DFP.ExtraDistanceFare _ -> partOfNightShiftCharge
      congestion = realToFrac (DFP.congestionChargeMultiplierToCentesimal congestionChargeMultiplier) :: Double
  if distance.getMeters < minDistanceMeters || congestion <= threshold
    then Nothing
    else
      let rawDiscount = negate (congestion - threshold) * realToFrac congestionBase.getHighPrecMoney :: Double
       in Just $ HighPrecMoney (realToFrac (max rawDiscount (fromIntegral maxAmount)))

validateRequest :: DM.Merchant -> DSearchReq -> Flow ValidatedDSearchReq
validateRequest merchant sReq = do
  isValueAddNP <- CQVAN.isValueAddNP sReq.bapId
  -- This checks for origin serviceability too
  NearestOperatingAndSourceCity {nearestOperatingCity, sourceCity} <- getNearestOperatingAndSourceCity merchant sReq.pickupLocation
  let bapCity = nearestOperatingCity.city
  merchantOpCity <- CQMOC.getMerchantOpCity merchant (Just bapCity)
  let (cityDistanceUnit, merchantOpCityId) = (merchantOpCity.distanceUnit, merchantOpCity.id)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist merchantOpCityId.getId)
  let stopsForIntercityCheck = if sReq.riderPreferredOption == DRPO.Rental then map (.gps) sReq.stops else []
  (isInterCity, isCrossCity, destinationTravelCityName, interStateDestination) <- checkForIntercityOrCrossCity transporterConfig sReq.dropLocation stopsForIntercityCheck sReq.toSpecialLocationId sourceCity merchant
  now <- getCurrentTime
  -- the one decision of whether this search is a scheduled ride (isScheduledForSearch), read from here by everything
  -- downstream (the search request, estimates and quotes, the on_search's pickup window); never made again. The lead
  -- time window was checked before the ACK (API.Beckn.Search, validateScheduledBookingWindowForSearch), where the BAP
  -- hears of it; not again here, where it would fail in silence.
  let possibleTripOption = getPossibleTripOption now transporterConfig sReq isInterCity isCrossCity destinationTravelCityName
      isMeterRideSearch = sReq.isMeterRideSearch
      isReserveRide = sReq.isReserveRide
      reserveRideEstimate = sReq.reserveRideEstimate
      numberOfLuggages = sReq.numberOfLuggages
  whenJust numberOfLuggages $ \n ->
    when (n < 0) $ throwError (InvalidRequest "Number of luggages must be non-negative")
  whenJust numberOfLuggages $ \n ->
    whenJust transporterConfig.maxNumberOfLuggages $ \maxN ->
      when (n > maxN) $ throwError (InvalidRequest $ "Number of luggages exceeds maximum allowed: " <> show maxN)
  driverIdForSearch <- mapM getDriverIdFromIdentifier $ bool Nothing sReq.driverIdentifier isValueAddNP
  rescheduledFromBookingId <- maybe (pure Nothing) (validateRescheduledBooking sReq.bapId merchant.id merchantOpCityId) $ bool Nothing sReq.rescheduledFromBookingId isValueAddNP
  return ValidatedDSearchReq {..}

-- | Rider reschedule: the booking being replaced, if that booking was made through the same BAP with
-- this merchant in this city (the search reaches every merchant). Anything else is ignored, never an
-- error: the search then just prices a new ride.
validateRescheduledBooking :: Text -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Flow (Maybe (Id DBooking.Booking))
validateRescheduledBooking bapId merchantId merchantOpCityId oldBookingId = do
  mbOldBooking <- QRB.findById (Id oldBookingId)
  case mfilter (\b -> b.bapId == bapId && b.providerId == merchantId && b.merchantOperatingCityId == merchantOpCityId) mbOldBooking of
    Nothing -> do
      logWarning $ "Reschedule: booking " <> oldBookingId <> " not found for this BAP, merchant and city; ignored"
      pure Nothing
    Just oldBooking -> pure (Just oldBooking.id)

data IsIntercityReq = IsIntercityReq
  { pickupLatLong :: LatLong,
    mbDropLatLong :: Maybe LatLong
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data IsIntercityResp = IsIntercityResp
  { isInterCity :: Bool,
    isCrossCity :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

getIsInterCity :: Id DM.Merchant -> Maybe Text -> IsIntercityReq -> Flow IsIntercityResp
getIsInterCity merchantId apiKey IsIntercityReq {..} = do
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  NearestOperatingAndSourceCity {nearestOperatingCity, sourceCity} <- getNearestOperatingAndSourceCity merchant pickupLatLong
  let bapCity = nearestOperatingCity.city
  merchantOpCity <- CQMOC.getMerchantOpCity merchant (Just bapCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist merchantOpCity.id.getId)
  (isInterCity, isCrossCity, _, _) <- checkForIntercityOrCrossCity transporterConfig mbDropLatLong [] Nothing sourceCity merchant
  return $ IsIntercityResp {..}

checkForIntercityOrCrossCity :: DTMT.TransporterConfig -> Maybe LatLong -> [LatLong] -> Maybe (Id SL.SpecialLocation) -> CityState -> DM.Merchant -> Flow (Bool, Bool, Maybe Text, Maybe Context.IndianState)
checkForIntercityOrCrossCity transporterConfig mbDropLocation stops mbToSpecialLocationId sourceCity merchant = do
  case (mbDropLocation, mbToSpecialLocationId) of
    (Just dropLoc, Nothing) -> do
      (destinationCityState, mbDestinationTravelCityName) <- getDestinationCity merchant dropLoc -- This checks for destination serviceability too
      if destinationCityState.city == sourceCity.city && destinationCityState.city /= Context.City "AnyCity"
        then
          findFirstCrossCityStop stops >>= \case
            Just city -> pure (True, False, Just city, Nothing)
            Nothing -> pure (False, False, Nothing, Nothing)
        else do
          mbMerchantState <- CQMS.findByMerchantIdAndState merchant.id sourceCity.state
          let allowedStates = maybe [sourceCity.state] (.allowedDestinationStates) mbMerchantState
              interStateDestination = interStateDestinationOf sourceCity destinationCityState
          -- Destination states should be in the allowed states of the origin state
          if destinationCityState.state `elem` allowedStates
            then do
              if destinationCityState.city `elem` transporterConfig.crossTravelCities
                then return (True, True, mbDestinationTravelCityName, interStateDestination)
                else return (True, False, mbDestinationTravelCityName, interStateDestination)
            else throwError (RideNotServiceableInState $ show destinationCityState.state)
    _ -> pure (False, False, Nothing, Nothing)
  where
    findFirstCrossCityStop [] = pure Nothing
    findFirstCrossCityStop (s : rest) = do
      (stopCityState, mbStopCityName) <- getDestinationCity merchant s
      if stopCityState.city /= sourceCity.city && stopCityState.city /= Context.City "AnyCity"
        then pure (mbStopCityName <|> Just (show stopCityState.city))
        else findFirstCrossCityStop rest

isScheduledForSearch :: DTMT.TransporterConfig -> UTCTime -> DSearchReq -> Bool
isScheduledForSearch tConf now dsReq =
  maybe True not dsReq.isMultimodalSearch && (tConf.scheduleRideBufferTime `addUTCTime` now < dsReq.pickupTime || dsReq.isSchedule == Just True)

validateScheduledBookingWindowForSearch :: Id DMOC.MerchantOperatingCity -> DSearchReq -> Flow ()
validateScheduledBookingWindowForSearch merchantOpCityId sReq = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist merchantOpCityId.getId)
  now <- getCurrentTime
  when (isScheduledForSearch transporterConfig now sReq) $
    case SWV.validateScheduledBookingWindow transporterConfig.scheduledRideConfig.minLeadTime transporterConfig.scheduledRideConfig.maxLeadTime now sReq.pickupTime of
      Left err -> throwError err
      Right () -> pure ()

getPossibleTripOption :: UTCTime -> DTMT.TransporterConfig -> DSearchReq -> Bool -> Bool -> Maybe Text -> TripOption
getPossibleTripOption now tConf dsReq isInterCity isCrossCity destinationTravelCityName = do
  let (schedule, isScheduled) =
        if isScheduledForSearch tConf now dsReq
          then (dsReq.pickupTime, True)
          else (now, False)
      tripCategories = getTripCategories tConf dsReq isScheduled isInterCity isCrossCity destinationTravelCityName
  TripOption {..}

getTripCategories :: DTMT.TransporterConfig -> DSearchReq -> Bool -> Bool -> Bool -> Maybe Text -> [TripCategory]
getTripCategories tConf dsReq isScheduled isInterCity isCrossCity destinationTravelCityName = do
  let mbMinInterCityDistance = tConf.tripConfig >>= (.interCity) >>= (.minDistance)
      belowInterCityDistanceThreshold = case (mbMinInterCityDistance, dsReq.routeDistance) of
        (Just minDistance, Just routeDistance) -> routeDistance < minDistance
        _ -> False
      shouldFallbackToOneWay =
        isInterCity
          && not isCrossCity
          && dsReq.riderPreferredOption == DRPO.InterCity
          && belowInterCityDistanceThreshold
          && not dsReq.roundTrip
      -- Cross-city trips, rentals and round trips retain their dedicated products.
      shouldUseInterCity = isInterCity && not shouldFallbackToOneWay
      oneWayBundle =
        if isScheduled
          then [OneWay OneWayRideOtp, OneWay OneWayOnDemandStaticOffer]
          else [OneWay OneWayRideOtp, OneWay OneWayOnDemandDynamicOffer]
      -- Local (non-intercity) bundle, scoped to what the rider actually asked for.
      -- Cuts wasted DB/ML work for categories the rider didn't pick.
      localBundleForPreference = case dsReq.riderPreferredOption of
        DRPO.OneWay -> oneWayBundle
        DRPO.InterCity | shouldFallbackToOneWay -> oneWayBundle
        DRPO.Rental ->
          [Rental OnDemandStaticOffer, Rental RideOtp]
        DRPO.Ambulance ->
          [Ambulance OneWayOnDemandDynamicOffer | not isScheduled]
        DRPO.Delivery ->
          [Delivery OneWayOnDemandDynamicOffer | not isScheduled]
        DRPO.EasyBooking ->
          -- Only OnDemandStaticOffer wired up for now — RideOtp deliberately deferred
          -- to a follow-up PR (mirrors Rental's own two-mode dispatch above once added).
          [EasyBooking OnDemandStaticOffer]
        _ -> []
      tripCategories =
        if checkIfMeterRideSearch dsReq.isMeterRideSearch
          then [OneWay MeterRide]
          else do
            case dsReq.dropLocation of
              Just _ -> case dsReq.riderPreferredOption of
                DRPO.Rental
                  | shouldUseInterCity ->
                    [IntercityRental OnDemandStaticOffer destinationTravelCityName, IntercityRental RideOtp destinationTravelCityName]
                _ ->
                  if shouldUseInterCity
                    then interCityTripCategories isCrossCity isScheduled destinationTravelCityName
                    else localBundleForPreference
              -- FIX (per review): rerouting this whole branch through localBundleForPreference
              -- had a much bigger blast radius than intended — riderPreferredOption falls
              -- back to OneWay in several places (no tag, unparseable tag, unrecognized
              -- category code from an external BPP), and localBundleForPreference's catch-all
              -- (`_ -> []`) would then return zero categories for InterCity/PublicTransport/
              -- FixedRoute, or OneWay categories that need a destination we don't have here.
              -- Scoped down to only carve out EasyBooking; every other preference keeps the
              -- exact previous hardcoded-to-Rental behavior for destination-less searches.
              Nothing -> case dsReq.riderPreferredOption of
                DRPO.EasyBooking -> [EasyBooking OnDemandStaticOffer]
                _ -> [Rental OnDemandStaticOffer, Rental RideOtp]

  tripCategories
  where
    checkIfMeterRideSearch isMeterRideSearch = case isMeterRideSearch of
      Just isMeterRide -> isMeterRide
      Nothing -> False

-- | Candidate trip categories for inter-city / cross-city searches.
-- 'InterCity OneWayOnDemandDynamicOffer' is intentionally excluded: the Beckn v2 wire
-- encoding collapses all InterCity variants to @"INTER_CITY"@, which BAP decodes as
-- 'InterCity OneWayOnDemandStaticOffer' (QuoteBased). Emitting DynamicOffer estimates
-- alongside StaticOffer quotes causes BPP estimate IDs to be stored in BAP's quote table,
-- shadow valid static quotes on client dedup, and fail @/init@ with @QUOTE_NOT_FOUND@.
interCityTripCategories :: Bool -> Bool -> Maybe Text -> [TripCategory]
interCityTripCategories isCrossCity isScheduled destinationTravelCityName =
  if isCrossCity
    then
      [CrossCity OneWayOnDemandStaticOffer destinationTravelCityName, CrossCity OneWayRideOtp destinationTravelCityName]
        <> [CrossCity OneWayOnDemandDynamicOffer destinationTravelCityName | not isScheduled]
    else [InterCity OneWayOnDemandStaticOffer destinationTravelCityName, InterCity OneWayRideOtp destinationTravelCityName]

getDriverIdFromIdentifier :: DRL.DriverIdentifier -> Flow (Id DP.Person)
getDriverIdFromIdentifier driverInfo =
  case driverInfo._type of
    DRL.REFERRAL_CODE -> do
      driverReferralLinkage <- QDR.findByRefferalCode (Id driverInfo.value) >>= fromMaybeM (DriverNotFoundForReferralCode driverInfo.value)
      return driverReferralLinkage.driverId
    DRL.VEHICLE_NUMBER -> do
      vehicle <- QVeh.findByRegistrationNo driverInfo.value >>= fromMaybeM (VehicleDoesNotExist $ "registration number:" +|| driverInfo.value ||+ ".")
      return vehicle.driverId

data NearestOperatingAndSourceCity = NearestOperatingAndSourceCity
  { nearestOperatingCity :: CityState,
    sourceCity :: CityState
  }

data CityState = CityState
  { city :: Context.City,
    state :: Context.IndianState
  }

getNearestOperatingAndSourceCity :: DM.Merchant -> LatLong -> Flow NearestOperatingAndSourceCity
getNearestOperatingAndSourceCity merchant pickupLatLong = do
  let geoRestriction = merchant.geofencingConfig.origin
  let merchantCityState = CityState {city = merchant.city, state = merchant.state}
  case geoRestriction of
    Unrestricted -> do
      pure $ NearestOperatingAndSourceCity {nearestOperatingCity = merchantCityState, sourceCity = merchantCityState}
    Regions regions -> do
      {-
        Below logic is to find the nearest operating city for the pickup location.
        If the pickup location is in the operating city, then return the city.
        If the pickup location is not in the city, then return the nearest city for that state else the merchant default city.
      -}
      geoms <- B.runInReplica $ QGeometry.findGeometriesContaining pickupLatLong regions
      case filter (\geom -> geom.city /= Context.City "AnyCity") geoms of
        [] ->
          find (\geom -> geom.city == Context.City "AnyCity") geoms & \case
            Just anyCityGeom -> do
              cities <- CQMOC.findAllByMerchantIdAndState merchant.id anyCityGeom.state >>= mapM (\m -> return (distanceBetweenInMeters pickupLatLong m.location, m.city))
              let nearestOperatingCity = maybe merchantCityState (\p -> CityState {city = snd p, state = anyCityGeom.state}) (listToMaybe $ sortBy (comparing fst) cities)
              return $ NearestOperatingAndSourceCity {sourceCity = CityState {city = anyCityGeom.city, state = anyCityGeom.state}, nearestOperatingCity}
            Nothing -> do
              logError $ "No geometry found for pickupLatLong: " <> show pickupLatLong <> " for regions: " <> show regions
              throwError RideNotServiceable
        (g : _) -> do
          -- Nearest operating city and source city are same
          let operatingCityState = CityState {city = g.city, state = g.state}
          return $ NearestOperatingAndSourceCity {nearestOperatingCity = operatingCityState, sourceCity = operatingCityState}

-- | The drop's state when it isn't the pickup's, for pricing outside search: state entry permits are
-- charged only then. Nothing when either location is outside the merchant's regions.
getInterStateDestination :: Id DM.Merchant -> LatLong -> LatLong -> Flow (Maybe Context.IndianState)
getInterStateDestination merchantId pickupLoc dropLoc = do
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  result <- withTryCatch "getInterStateDestination" $ do
    NearestOperatingAndSourceCity {sourceCity} <- getNearestOperatingAndSourceCity merchant pickupLoc
    (destinationCityState, _) <- getDestinationCity merchant dropLoc
    pure $ interStateDestinationOf sourceCity destinationCityState
  pure $ join (eitherToMaybe result)

interStateDestinationOf :: CityState -> CityState -> Maybe Context.IndianState
interStateDestinationOf pickupCity dropCity = bool Nothing (Just dropCity.state) (dropCity.state /= pickupCity.state)

getDestinationCity :: DM.Merchant -> LatLong -> Flow (CityState, Maybe Text)
getDestinationCity merchant dropLatLong = do
  let geoRestriction = merchant.geofencingConfig.destination
  case geoRestriction of
    Unrestricted -> return (CityState {city = merchant.city, state = merchant.state}, Nothing)
    Regions regions -> do
      geoms <- B.runInReplica $ QGeometry.findGeometriesContaining dropLatLong regions
      case filter (\geom -> geom.city /= Context.City "AnyCity") geoms of
        [] ->
          find (\geom -> geom.city == Context.City "AnyCity") geoms & \case
            Just anyCityGeom -> do
              interTravelCities <- CQITC.findByMerchantIdAndState merchant.id anyCityGeom.state >>= mapM (\m -> return (distanceBetweenInMeters dropLatLong (LatLong m.lat m.lng), m.cityName))
              mbNearestCity <-
                if null interTravelCities
                  then do
                    operatingCities <- CQMOC.findAllByMerchantIdAndState merchant.id anyCityGeom.state >>= mapM (\m -> return (distanceBetweenInMeters dropLatLong m.location, show m.city))
                    return $ snd <$> listToMaybe (sortBy (comparing fst) operatingCities)
                  else do
                    intercityTravelAreas <- CQITC.findInterCityAreasContainingGps dropLatLong
                    return $ (.cityName) <$> listToMaybe intercityTravelAreas
              return (CityState {city = anyCityGeom.city, state = anyCityGeom.state}, mbNearestCity)
            Nothing -> do
              logError $ "No geometry found for dropLatLong: " <> show dropLatLong <> " for regions: " <> show regions
              throwError RideNotServiceable
        (g : _) -> return (CityState {city = g.city, state = g.state}, Just $ show g.city)

buildSearchReqLocation :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Maybe BA.Address -> Maybe Maps.Language -> LatLong -> m DLoc.Location
buildSearchReqLocation merchantId merchantOpCityId sessionToken address customerLanguage latLong@Maps.LatLong {..} = do
  updAddress <- case address of
    Just loc
      | fromMaybe Maps.ENGLISH customerLanguage == Maps.ENGLISH && isJust loc.ward ->
        pure $
          Address
            { areaCode = loc.area_code,
              street = loc.street,
              door = loc.door,
              city = loc.city,
              state = loc.state,
              country = loc.country,
              building = loc.building,
              area = loc.ward,
              full_address = decodeAddress loc
            }
    _ -> do
      logError $ "Reverse geocoding location " <> show latLong <> " as the BAP address is unusable, bapAddress: " <> show address <> ", customerLanguage: " <> show customerLanguage
      getAddressByGetPlaceName merchantId merchantOpCityId sessionToken latLong
  id <- Id <$> generateGUID
  now <- getCurrentTime
  let createdAt = now
      updatedAt = now
  pure $
    DLoc.Location
      { address =
          DLoc.LocationAddress
            { areaCode = (address >>= (.area_code)) <|> updAddress.areaCode,
              street = (address >>= (.street)) <|> updAddress.street,
              door = (address >>= (.door)) <|> updAddress.door,
              city = (address >>= (.city)) <|> updAddress.city,
              state = (address >>= (.state)) <|> updAddress.state,
              country = (address >>= (.country)) <|> updAddress.country,
              building = (address >>= (.building)) <|> updAddress.building,
              area = (address >>= (.ward)) <|> updAddress.area,
              fullAddress = (address >>= decodeAddress) <|> updAddress.full_address,
              instructions = Nothing,
              extras = Nothing
            },
        merchantId = Just merchantId,
        merchantOperatingCityId = Just merchantOpCityId,
        ..
      }

dropAreaOverrideCategories :: [Text]
dropAreaOverrideCategories = ["SureAirport", "SureMetro", "SureStation"]

withDropSpecialLocationArea :: Maybe Text -> Maybe Text -> DLoc.Location -> DLoc.Location
withDropSpecialLocationArea mbSpecialLocationTag mbSpecialLocationName location =
  case (T.splitOn "_" <$> mbSpecialLocationTag, mbSpecialLocationName) of
    (Just (_ : dropCategory : "PriorityDrop" : _), Just name)
      | dropCategory `elem` dropAreaOverrideCategories -> location{DLocation.address = location.address{DLocationAddress.area = Just name}}
    _ -> location

getAddressByGetPlaceName :: ServiceFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> LatLong -> m Address
getAddressByGetPlaceName merchantId merchantOpCityId sessionToken latLong = do
  pickupRes <-
    DMaps.getPlaceName merchantId merchantOpCityId Nothing $
      Maps.GetPlaceNameReq
        { getBy = Maps.ByLatLong latLong,
          sessionToken = Just sessionToken,
          language = Nothing
        }
  pure $ mkLocation pickupRes

decodeAddress :: BA.Address -> Maybe Text
decodeAddress BA.Address {..} = do
  let raw = catMaybes [door, building, street, locality, city, state, country]
      tokens = filter (not . T.null) $ map (T.strip . stripPincode) $ concatMap (T.splitOn ",") raw
      deduped = dedupCI tokens
  if null deduped
    then Nothing
    else Just $ T.intercalate ", " deduped

stripPincode :: Text -> Text
stripPincode = T.strip . T.unwords . filter (not . isPincode) . T.words
  where
    isPincode t = T.length t == 6 && T.all isDigit t

dedupCI :: [Text] -> [Text]
dedupCI = go []
  where
    go _ [] = []
    go seen (x : xs)
      | key `elem` seen = go seen xs
      | otherwise = x : go (key : seen) xs
      where
        key = T.toLower x

transformReserveRideEsttoEst :: (EsqDBFlow m r, CacheFlow m r, EsqDBReplicaFlow m r) => DBppEstimate.BppEstimate -> m DEst.Estimate
transformReserveRideEsttoEst DBppEstimate.BppEstimate {..} = do
  farePolicy <- QFPolicy.findFarePolicyFromDB (fromMaybe "" farePolicyId)
  fareParams <- QFP.findById (fromMaybe "" fareParamsId)
  let businessDiscount = case (farePolicy, fareParams) of
        (Just farePolicy', Just params) -> if isJust farePolicy'.businessDiscountPercentage then farePolicy'.businessDiscountPercentage >>= computeRideDiscount params.fareParametersDetails params.baseFare params.congestionCharge params.nightShiftCharge params.stopCharges params.minimumFareAddition else Nothing
        _ -> Nothing
  let personalDiscount = case (farePolicy, fareParams) of
        (Just farePolicy', Just params) -> if isJust farePolicy'.personalDiscountPercentage then farePolicy'.personalDiscountPercentage >>= computeRideDiscount params.fareParametersDetails params.baseFare params.congestionCharge params.nightShiftCharge params.stopCharges params.minimumFareAddition else Nothing
        _ -> Nothing
  return
    DEst.Estimate
      { commissionCharges = Nothing,
        area = Nothing,
        navigationInstruction = Nothing,
        shadowSurgeMultiplier = Nothing,
        shadowSurgeVersion = Nothing,
        fareAdjustmentId = Nothing,
        fareAdjustmentArm = Nothing,
        negativeFareSuggestion = Nothing,
        ..
      }

searchTxnDedupKey :: Text -> Text -> Text
searchTxnDedupKey txnId mId = "Driver:Search:TxnDedup-" <> txnId <> ":" <> mId
