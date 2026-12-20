{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Search where

import API.Types.UI.RiderLocation (BusLocation)
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Tags as Beckn
import Control.Applicative ((<|>))
import Control.Monad
import Data.Aeson
import qualified Data.Aeson.Text as AT
import Data.Default.Class
import qualified Data.Geohash as Geohash
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Encoding as TE
import qualified Data.Time as Time
import Domain.Action.UI.HotSpot
import qualified Domain.Action.UI.Serviceability as DSrv
import Domain.Types (GatewayAndRegistryService (..))
import qualified Domain.Types.CachedRouteResponse as DCachedRouteResponse
import qualified Domain.Types.Client as DC
import qualified Domain.Types.CustomerBlockTransactions as DCBT
import Domain.Types.Extra.LeanFlow (LeanFlowFeature (HOTSPOT))
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import Domain.Types.HotSpot hiding (address, updatedAt)
import Domain.Types.HotSpotConfig
import qualified Domain.Types.Location as Location
import Domain.Types.Merchant
import qualified Domain.Types.MerchantConfig as Fields
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.NyRegularSubscription as Fields
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.Person as Person
import qualified Domain.Types.PersonDisability as Fields
import qualified Domain.Types.PersonFlowStatus as DPFS
import qualified Domain.Types.RecentLocation as DTRL
import qualified Domain.Types.RefereeLink as DRL
import Domain.Types.RiderConfig
import qualified Domain.Types.RiderPreferredOption as DRPO
import Domain.Types.SavedReqLocation
import qualified Domain.Types.SearchRequest as DSearchReq
import qualified Domain.Types.SearchRequest as SearchRequest
import qualified Kernel.Beam.Functions as B
import Kernel.External.Encryption
import Kernel.External.Maps
import qualified Kernel.External.Maps.Utils as Search
import Kernel.Prelude hiding (drop)
import Kernel.Storage.Clickhouse.Config
import Kernel.Storage.Esqueleto hiding (isNothing)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Types.Version
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTimeAPI)
import Kernel.Utils.Version
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.JourneyModule.Utils as JMU
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import Lib.SessionizerMetrics.Types.Event
import qualified Lib.Types.SpecialLocation as Fields
import Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.MerchantConfig as SMC
import qualified SharedLogic.Referral as Referral
import qualified SharedLogic.Reschedule as SReschedule
import SharedLogic.Search
import qualified SharedLogic.Search as SLS
import qualified SharedLogic.Serviceability as Serviceability
import Storage.Beam.Toll ()
import Storage.Beam.Yudhishthira ()
import qualified Storage.CachedQueries.Merchant as QMerc
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.CachedQueries.SavedReqLocation as CSavedLocation
import qualified Storage.CachedQueries.SystemConfigs.LeanFlow as CQLF
import Storage.ConfigPilot.Config.HotSpotConfig (HotSpotConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantConfig (MerchantConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.CachedRouteResponse as QCachedRouteResponse
import qualified Storage.Queries.NyRegularSubscription as QNyRegularSubscription
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonDisability as PD
import qualified Storage.Queries.SearchRequest as QSearchRequest
import qualified Toll.SharedLogic.TollsDetector as TollsDetector
-- import Tools.DynamicLogic (getConfigVersionMapForStickiness)
import Tools.Error
import qualified Tools.EventTracking as ET
import Tools.FlowHandling (setTxnIdForPerson)
import qualified Tools.Maps as Maps
import qualified Tools.Metrics as Metrics
import Tools.Metrics.BAPMetrics.Types

type SearchRequestFlow m r =
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    EventStreamFlow m r,
    ClickhouseFlow m r,
    HasBAPMetrics m r,
    HasFlowEnv m r '["nyGatewayUrl" ::: BaseUrl, "cloudType" ::: Maybe CloudType],
    HasFlowEnv m r '["ondcGatewayUrl" ::: BaseUrl],
    HasFlowEnv m r '["searchRequestExpiry" ::: Maybe Seconds],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    HasField "hotSpotExpiry" r Seconds
  )

hotSpotUpdate ::
  SearchRequestFlow m r =>
  Id Merchant ->
  Maybe SavedReqLocation ->
  SearchReqLocation ->
  Maybe Bool ->
  Maybe HotSpotConfig ->
  m ()
hotSpotUpdate merchantId mbFavourite origin isSourceManuallyMoved mbHotSpotConfig = case mbFavourite of
  Just SavedReqLocation {isMoved = savedIsMoved} ->
    frequencyUpdator merchantId origin.gps (Just origin.address) (bool NonManualSaved ManualSaved (savedIsMoved == Just True)) mbHotSpotConfig
  Nothing ->
    frequencyUpdator merchantId origin.gps (Just origin.address) (bool NonManualPickup ManualPickup (isSourceManuallyMoved == Just True)) mbHotSpotConfig

updateForSpecialLocation ::
  SearchRequestFlow m r =>
  Id Merchant ->
  SearchReqLocation ->
  Maybe Bool ->
  Maybe HotSpotConfig ->
  m ()
updateForSpecialLocation merchantId origin mbIsSpecialLocation mbHotSpotConfig = do
  case mbIsSpecialLocation of
    Just isSpecialLocation -> do
      when isSpecialLocation $ frequencyUpdator merchantId origin.gps (Just origin.address) SpecialLocation mbHotSpotConfig
    Nothing -> do
      specialLocationBody <- QSpecialLocation.findSpecialLocationByLatLong origin.gps
      case specialLocationBody of
        Just _ -> frequencyUpdator merchantId origin.gps (Just origin.address) SpecialLocation mbHotSpotConfig
        Nothing -> return ()

extractSearchDetails :: UTCTime -> SearchReq -> SearchDetails
extractSearchDetails now = \case
  OneWaySearch reqDetails@OneWaySearchReq {..} ->
    SearchDetails
      { riderPreferredOption = DRPO.OneWay,
        roundTrip = False,
        stops = fromMaybe [] stops <> fromMaybe [] (fmap (: []) destination),
        startTime = fromMaybe now startTime,
        returnTime = Nothing,
        hasStops = reqDetails.stops >>= \s -> Just $ not (null s),
        driverIdentifier_ = driverIdentifier,
        routeCode = Nothing,
        destinationStopCode = Nothing,
        originStopCode = Nothing,
        vehicleCategory = Nothing,
        currentLocation = Nothing,
        busLocationData = [],
        numberOfLuggages = numberOfLuggages,
        fromSpecialLocationId = Nothing,
        toSpecialLocationId = Nothing,
        city = Nothing,
        ..
      }
  RentalSearch RentalSearchReq {..} ->
    SearchDetails
      { riderPreferredOption = DRPO.Rental,
        roundTrip = False,
        stops = fromMaybe [] stops,
        -- Last element is the drop; only the rest are intermediate stops.
        hasStops = stops >>= \s -> Just (length s > 1),
        returnTime = Nothing,
        driverIdentifier_ = Nothing,
        routeCode = Nothing,
        destinationStopCode = Nothing,
        originStopCode = Nothing,
        platformType = Nothing,
        vehicleCategory = Nothing,
        currentLocation = Nothing,
        busLocationData = [],
        numberOfLuggages = numberOfLuggages,
        fromSpecialLocationId = Nothing,
        toSpecialLocationId = Nothing,
        enforceTollRoute = Nothing,
        city = Nothing,
        ..
      }
  -- New EasyBooking category: destination-less like Rental, but no stops/route fields to fill.
  EasyBookingSearch EasyBookingSearchReq {..} ->
    SearchDetails
      { riderPreferredOption = DRPO.EasyBooking,
        roundTrip = False,
        stops = [],
        hasStops = Nothing,
        returnTime = Nothing,
        driverIdentifier_ = Nothing,
        routeCode = Nothing,
        destinationStopCode = Nothing,
        originStopCode = Nothing,
        platformType = Nothing,
        vehicleCategory = Nothing,
        currentLocation = Nothing,
        busLocationData = [],
        fromSpecialLocationId = Nothing,
        toSpecialLocationId = Nothing,
        enforceTollRoute = Nothing,
        fareParametersInRateCard = Nothing,
        placeNameSource = Nothing,
        recentLocationId = Nothing,
        city = Nothing,
        rescheduledFromBookingId = Nothing,
        ..
      }
  InterCitySearch InterCitySearchReq {..} ->
    SearchDetails
      { riderPreferredOption = DRPO.InterCity,
        stops = fromMaybe [] stops,
        hasStops = Nothing,
        driverIdentifier_ = Nothing,
        routeCode = Nothing,
        destinationStopCode = Nothing,
        originStopCode = Nothing,
        vehicleCategory = Nothing,
        currentLocation = Nothing,
        busLocationData = [],
        numberOfLuggages = numberOfLuggages,
        fromSpecialLocationId = Nothing,
        toSpecialLocationId = Nothing,
        enforceTollRoute = Nothing,
        city = Nothing,
        ..
      }
  AmbulanceSearch OneWaySearchReq {..} ->
    SearchDetails
      { riderPreferredOption = DRPO.Ambulance,
        roundTrip = False,
        stops = maybe [] pure destination,
        startTime = fromMaybe now startTime,
        returnTime = Nothing,
        hasStops = Nothing,
        driverIdentifier_ = driverIdentifier,
        routeCode = Nothing,
        destinationStopCode = Nothing,
        originStopCode = Nothing,
        platformType = Nothing,
        vehicleCategory = Nothing,
        currentLocation = Nothing,
        busLocationData = [],
        numberOfLuggages = numberOfLuggages,
        fromSpecialLocationId = Nothing,
        toSpecialLocationId = Nothing,
        city = Nothing,
        rescheduledFromBookingId = Nothing,
        ..
      }
  DeliverySearch OneWaySearchReq {..} ->
    SearchDetails
      { riderPreferredOption = DRPO.Delivery,
        roundTrip = False,
        stops = maybe [] pure destination,
        startTime = fromMaybe now startTime,
        returnTime = Nothing,
        hasStops = Nothing,
        driverIdentifier_ = driverIdentifier,
        routeCode = Nothing,
        destinationStopCode = Nothing,
        originStopCode = Nothing,
        platformType = Nothing,
        vehicleCategory = Nothing,
        currentLocation = Nothing,
        busLocationData = [],
        numberOfLuggages = numberOfLuggages,
        fromSpecialLocationId = Nothing,
        toSpecialLocationId = Nothing,
        city = Nothing,
        rescheduledFromBookingId = Nothing,
        ..
      }
  PTSearch PublicTransportSearchReq {..} ->
    SearchDetails
      { riderPreferredOption = DRPO.PublicTransport,
        stops = maybe [] pure destination,
        hasStops = Nothing,
        driverIdentifier_ = Nothing,
        roundTrip = False,
        isSourceManuallyMoved = Nothing,
        isSpecialLocation = Nothing,
        startTime = fromMaybe now startTime,
        returnTime = Nothing,
        isReallocationEnabled = Nothing,
        isSilentReallocationEnabled = Nothing,
        fareParametersInRateCard = Nothing,
        quotesUnifiedFlow = Nothing,
        placeNameSource = Nothing,
        destinationStopCode = Just destinationStopCode,
        originStopCode = Just originStopCode,
        busLocationData = fromMaybe [] busLocationData,
        numberOfLuggages = Nothing,
        fromSpecialLocationId = Nothing,
        toSpecialLocationId = Nothing,
        enforceTollRoute = Nothing,
        city = Nothing,
        rescheduledFromBookingId = Nothing,
        ..
      }
  FixedRouteSearch FixedRouteSearchReq {..} ->
    SearchDetails
      { riderPreferredOption = DRPO.FixedRoute,
        origin = origin,
        stops = [destination],
        hasStops = Nothing,
        driverIdentifier_ = Nothing,
        roundTrip = False,
        isSourceManuallyMoved = Nothing,
        isSpecialLocation = Nothing,
        startTime = fromMaybe now startTime,
        returnTime = Nothing,
        isReallocationEnabled = Nothing,
        isSilentReallocationEnabled = Nothing,
        fareParametersInRateCard = Nothing,
        quotesUnifiedFlow = Nothing,
        placeNameSource = Nothing,
        destinationStopCode = Nothing,
        originStopCode = Nothing,
        busLocationData = [],
        numberOfLuggages = numberOfLuggages,
        routeCode = Nothing,
        vehicleCategory = Nothing,
        platformType = Nothing,
        currentLocation = Nothing,
        recentLocationId = Nothing,
        fromSpecialLocationId = Just fromSpecialLocationId,
        toSpecialLocationId = Just toSpecialLocationId,
        city = Nothing,
        enforceTollRoute = Nothing,
        rescheduledFromBookingId = Nothing
      }

{-
# /search
#  -> Make one normal search to BAP (no change in this)
#     => create entry in search table
#     => initiate search to BPP
#  -> check if metro route possible (we have to add this logic in BAP itself as BPP always expect metro stations)
#     => if yes, then make a search to metro BPP with metro stations
#         => create entry in frfs search table with along with parent search id (multi-modal parent search id)
#     => also make a first and last miles search to BPP with parent search id as above search id (multi-modal parent search id)
-}
search ::
  SearchRequestFlow m r =>
  Id Person.Person ->
  SearchReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe (Id DC.Client) ->
  Maybe Text ->
  Bool ->
  Bool ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe (DMOC.MerchantOperatingCity -> RiderConfig -> m ()) ->
  m SearchRes
search personId req' bundleVersion clientVersion clientConfigVersion_ mbRnVersion mbClient device isDashboardRequest_ justMultimodalSearch multimodalSearchRequestId mbEnableSyncSearch mbIsWhatsappRequest mbOnCityResolved = do
  now <- getCurrentTime
  -- Rescheduling: only the pickup time is the app's; the trip is the booking's.
  (req, mbRescheduledBooking) <- SReschedule.withRescheduledBookingTrip personId req'
  let SearchDetails {..} = extractSearchDetails now req
  let isReservedRideSearch = case req of
        OneWaySearch OneWaySearchReq {isReserveRide} -> fromMaybe False isReserveRide
        _ -> False
  validateStartAndReturnTime now startTime returnTime

  let isDashboardRequest = isDashboardRequest_ || isNothing quotesUnifiedFlow -- Don't get confused with this, it is done to handle backward compatibility so that in both dashboard request or mobile app request without quotesUnifiedFlow can be consider same
  person <- JMU.measureLatency (QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)) "DSearch person"
  let phoneNumber = fmap encryptedHashedToText person.mobileNumber
  logDebug $ "phoneNumber: to debug" <> fromMaybe "No Mobile Number" phoneNumber
  tag <- case person.hasDisability of
    Just True -> B.runInReplica $ fmap (.tag) <$> PD.findByPersonId personId
    _ -> return Nothing

  let parseDomain mbEmail = T.drop 1 . T.strip . snd <$> (mbEmail >>= (\e -> if T.isInfixOf "@" e then Just (T.breakOn "@" e) else Nothing))
  decryptedEmail <- JMU.measureLatency (mapM decrypt person.email) "DSearch decryptEmails"
  decryptedBusinessEmail <-
    if person.businessProfileVerified == Just True
      then JMU.measureLatency (mapM decrypt person.businessEmail) "DSearch decryptEmails"
      else pure Nothing
  let emailDomain = parseDomain decryptedEmail
      businessEmailDomain = parseDomain decryptedBusinessEmail

  merchant <- QMerc.findById person.merchantId >>= fromMaybeM (MerchantNotFound person.merchantId.getId)
  let txnCity = show merchant.defaultCity
  -- Rescheduling: fail before any price is shown if this booking cannot move to this time. The
  -- old booking's BPP booking id goes to the BPP, which retires its copy at the new booking's confirm.
  rescheduledBppBookingId <- case mbRescheduledBooking of
    Nothing -> pure Nothing
    Just oldBooking -> SReschedule.validateRescheduleSearch personId merchant oldBooking startTime

  let sourceLatLong = origin.gps
  let stopsLatLong = if isJust fromSpecialLocationId then [] else map (.gps) stops
  originCity <- case city of
    Just c -> return c
    Nothing -> withTimeAPI "rideSearch" "validateServiceability" $ JMU.measureLatency (Serviceability.validateServiceability sourceLatLong stopsLatLong person) "DSearch validateServiceability"

  unless (justMultimodalSearch || null stopsLatLong) $ updateRideSearchHotSpot person origin merchant isSourceManuallyMoved isSpecialLocation

  -- merchant operating city of search-request-origin-location
  merchantOperatingCity <-
    CQMOC.findByMerchantIdAndCity merchant.id originCity
      >>= fromMaybeM
        ( MerchantOperatingCityNotFound $
            "merchantId: " <> merchant.id.getId <> " ,city: " <> show originCity
        )
  let merchantOperatingCityId = merchantOperatingCity.id
  let isMeterRide = getIsMeterRideSearch req
  searchRequestId <- generateGUID
  when (isMeterRide == Just True && person.role /= Person.METER_RIDE_DUMMY) $
    throwError (InvalidRequest $ "Only meter dummy guy is allowed to do this")
  configVersionMap <- pure [] -- getConfigVersionMapForStickiness (cast merchantOperatingCityId) -- TODO: we aren't using it as such for now, will put proper values later
  riderCfg <- withTimeAPI "rideSearch" "getRiderConfig" $ getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound merchantOperatingCityId.getId)
  whenJust mbOnCityResolved $ \onCityResolved -> onCityResolved merchantOperatingCity riderCfg
  whenJust numberOfLuggages $ \n ->
    when (n < 0) $ throwError (InvalidRequest "Number of luggages must be non-negative")
  whenJust numberOfLuggages $ \n ->
    whenJust riderCfg.maxNumberOfLuggages $ \maxN ->
      when (n > maxN) $ throwError (InvalidRequest $ "Number of luggages exceeds maximum allowed: " <> show maxN)
  (RouteDetails {..}, mbDiscoveredSpecialLocId, mbDiscoveredDropSpecialLocId) <- withTimeAPI "rideSearch" "getRouteDetails" $ JMU.measureLatency (getRouteDetails person merchantOperatingCity searchRequestId stopsLatLong sourceLatLong roundTrip originCity riderCfg isMeterRide req) "DSearch getRouteDetails"
  fromLocation <- withTimeAPI "rideSearch" "buildFromLocation" $ JMU.measureLatency (buildSearchReqLoc merchant.id merchantOperatingCityId origin) "DSearch buildSearchReqLoc origin"
  stopLocations <- withTimeAPI "rideSearch" "buildStopLocations" $ JMU.measureLatency (buildSearchReqLoc merchant.id merchantOperatingCityId `mapM` stops) "DSearch buildSearchReqLoc stops"
  let enrichedOrigin = SearchReqLocation {gps = origin.gps, address = fromLocation.address}
      enrichedStops =
        zipWith
          (\stopLoc loc -> SearchReqLocation {gps = stopLoc.gps, address = loc.address})
          stops
          stopLocations
  let driverIdentifier' = driverIdentifier_ <|> (person.referralCode >>= \refCode -> bool Nothing (mkDriverIdentifier refCode) $ shouldPriortiseDriver person riderCfg refCode)
  searchRequest' <-
    buildSearchRequest
      searchRequestId
      mbClient
      person
      fromLocation
      merchantOperatingCity
      (lastMaybe stopLocations) ---(Now - As it's drop which would be last element of stops list) --------------- (Earlier - Take first stop, handle multiple stops later)
      (convertMetersToDistance merchantOperatingCity.distanceUnit <$> longestRouteDistance)
      (convertMetersToDistance merchantOperatingCity.distanceUnit <$> shortestRouteDistance)
      startTime
      returnTime
      roundTrip
      bundleVersion
      clientVersion
      clientConfigVersion_
      mbRnVersion
      device
      tag
      shortestRouteDuration
      shortestRouteStaticDuration
      riderPreferredOption
      merchantOperatingCity.distanceUnit
      person.totalRidesCount
      isDashboardRequest_
      placeNameSource
      hasStops
      (safeInit stopLocations)
      driverIdentifier'
      configVersionMap
      isMeterRide
      recentLocationId
      routeCode
      destinationStopCode
      originStopCode
      vehicleCategory
      isReservedRideSearch
      justMultimodalSearch
      multimodalSearchRequestId
      busLocationData
      fromSpecialLocationId
      toSpecialLocationId
      mbDiscoveredSpecialLocId
      mbDiscoveredDropSpecialLocId
      mbEnableSyncSearch
      mbIsWhatsappRequest
      (Just routeCacheUsed)
      isSilentReallocationEnabled
      (if isSilentReallocationEnabled == Just True then riderCfg.silentReallocationWindowSeconds else Nothing)
  let searchRequest = searchRequest' {SearchRequest.rescheduledFromBookingId = getId <$> rescheduledFromBookingId}

  Metrics.incrementSearchRequestCount merchant.name merchantOperatingCity.id.getId

  Metrics.startSearchMetrics merchant.name searchRequest.id.getId
  -- triggerSearchEvent SearchEventData {searchRequest = searchRequest}
  withTimeAPI "rideSearch" "createSearchRequest" $ JMU.measureLatency (QSearchRequest.createDSReqWithNewLocations searchRequest) "DSearch createSearchRequest"
  -- Cache person -> current txnId so subsequent rider UI requests resolve
  -- dynamic-logic rollout / config-pilot config stickily for this transaction.
  setTxnIdForPerson person.id searchRequest.id.getId
  fork "event_tracking: user_searched" $
    ET.trackEvent merchant.id merchantOperatingCityId $
      ET.UserSearched
        (getId person.id)
        fromLocation.lat
        fromLocation.lon
        ((.lat) <$> searchRequest.toLocation)
        ((.lon) <$> searchRequest.toLocation)
  -- A pending booking fee is the rider's only route back to the pay-fee screen and cannot be
  -- re-derived once gone (Confirm.hs sets it once, at confirm). Clearing it here stranded them on
  -- ACTIVE_BOOKINGS with the fee still owed -- for a search whose results are refused anyway,
  -- since the unpaid booking is still active (Quote.hs:294-295 -> processActiveBooking). Every
  -- other status is transient screen state and is still reset.
  JMU.measureLatency
    ( do
        mbFlowStatus <- QPFS.getStatus person.id
        case mbFlowStatus of
          Just DPFS.WAITING_FOR_BOOKING_FEE_PAYMENT {} -> pure ()
          _ -> QPFS.clearCache person.id
    )
    "DSearch personFlowStatus"
  fork "updating search counters" $ unless isDashboardRequest_ $ fraudCheck person merchantOperatingCity searchRequest
  let updatedPerson = backfillCustomerNammaTags person
  reservePricingTag <-
    if isReservedRideSearch
      then do
        case req of
          OneWaySearch OneWaySearchReq {subscriptionId} -> do
            nyRegularSubscription <- QNyRegularSubscription.findById (fromMaybe "" subscriptionId)
            let metadata = (.metadata) <$> nyRegularSubscription
            if isJust metadata
              then return [(Beckn.RESERVED_PRICING_TAG, Just (encodeToText (fromJust metadata)))]
              else return []
          _ -> return []
      else return []
  gatewayUrl <-
    case merchant.gatewayAndRegistryPriorityList of
      (NY : _) -> asks (.nyGatewayUrl)
      _ -> asks (.ondcGatewayUrl)
  -- the BPP stamps reallocation tries as silent-window hits or misses, so it needs the window length.
  -- It is the value persisted on the search request, so the BPP stamp and the rider-side window
  -- opened on a driver cancel (Beckn.OnUpdate) always come from the same experiment toss.
  let silentWindowSeconds = searchRequest.silentReallocationWindowSeconds
  return $
    SearchRes -- TODO: cleanup this reponse field based on what is not required for beckn type conversions
      { searchRequest = searchRequest,
        gatewayUrl = gatewayUrl,
        searchRequestExpiry = searchRequest.validTill,
        city = originCity,
        distance = shortestRouteDistance,
        duration = shortestRouteDuration,
        taggings = getTags tag searchRequest reservePricingTag updatedPerson shortestRouteDistance shortestRouteDuration returnTime roundTrip ((.points) <$> shortestRouteInfo) multipleRoutes txnCity isReallocationEnabled isDashboardRequest fareParametersInRateCard isMeterRide phoneNumber numberOfLuggages (searchRequest.fromSpecialLocationId) (searchRequest.toSpecialLocationId) emailDomain businessEmailDomain silentWindowSeconds rescheduledBppBookingId,
        riderGender = Just (show person.gender),
        origin = enrichedOrigin,
        stops = enrichedStops,
        ..
      }
  where
    getIsMeterRideSearch rqst = case rqst of
      OneWaySearch reqData -> reqData.isMeterRideSearch
      _ -> Just False

    mkDriverIdentifier :: Text -> Maybe DRL.DriverIdentifier
    mkDriverIdentifier refCode = DRL.mkDriverIdentifier (Just DRL.REFERRAL_CODE) (Just refCode)

    shouldPriortiseDriver :: Person.Person -> RiderConfig -> Text -> Bool
    shouldPriortiseDriver person riderCfg refCode = riderCfg.isFirstReferredRideEnabled && isFirstRideFor person && not (Referral.isCustomerReferralCode refCode)

    isFirstRideFor :: Person.Person -> Bool
    isFirstRideFor person = person.totalRidesCount == Just 0

    personVehicleCategory :: Person.Person -> Maybe Enums.VehicleCategory
    personVehicleCategory person = SLS.mostFrequent person.lastUsedVehicleCategories

    backfillCustomerNammaTags :: Person.Person -> Person.Person
    backfillCustomerNammaTags Person.Person {..} =
      if isNothing customerNammaTags
        then do
          let genderTag = LYT.TagNameValueExpiry $ "Gender#" <> show gender -- handle it properly later
          Person.Person {customerNammaTags = Just [genderTag], ..}
        else Person.Person {..}

    getTags tag searchRequest reservePricingTag person distance duration returnTime roundTrip mbPoints mbMultipleRoutes txnCity mbIsReallocationEnabled isDashboardRequest mbfareParametersInRateCard isMeterRideSearch phoneNumber numberOfLuggages mbFromSpecialLocationId mbToSpecialLocationId mbEmailDomain mbBusinessEmailDomain mbSilentWindowSeconds mbRescheduledBppBookingId = do
      let isReallocationEnabled = fromMaybe False mbIsReallocationEnabled
      let fareParametersInRateCard = fromMaybe False mbfareParametersInRateCard
      let reserveTag = case searchRequest.searchMode of
            Just SearchRequest.RESERVE -> [(Beckn.RESERVED_RIDE_TAG, Just "True")]
            _ -> []
      Just $
        def{Beckn.fulfillmentTags =
              reserveTag
                ++ reservePricingTag -- Add the reserve tag here
                ++ [ (Beckn.DISTANCE_INFO_IN_M, show . (.getMeters) <$> distance),
                     (Beckn.DURATION_INFO_IN_S, show . (.getSeconds) <$> duration),
                     (Beckn.RETURN_TIME, show <$> returnTime),
                     (Beckn.ROUND_TRIP, Just $ show roundTrip),
                     (Beckn.NUMBER_OF_LUGGAGE, show <$> numberOfLuggages),
                     (Beckn.RESCHEDULED_FROM_BOOKING_ID, mbRescheduledBppBookingId),
                     (Beckn.WAYPOINTS, LT.toStrict . TE.decodeUtf8 . encode <$> mbPoints),
                     (Beckn.MULTIPLE_ROUTES, LT.toStrict . TE.decodeUtf8 . encode <$> mbMultipleRoutes),
                     (Beckn.IS_METER_RIDE_SEARCH, show <$> isMeterRideSearch),
                     (Beckn.IS_REALLOCATION_ENABLED, Just $ show isReallocationEnabled),
                     (Beckn.IS_SILENT_REALLOCATION_ENABLED, show <$> searchRequest.isSilentReallocationEnabled),
                     (Beckn.SILENT_REALLOCATION_WINDOW_SECONDS, show . (.getSeconds) <$> mbSilentWindowSeconds),
                     (Beckn.FARE_PARAMETERS_IN_RATECARD, Just $ show fareParametersInRateCard),
                     (Beckn.DRIVER_IDENTITY, searchRequest.driverIdentifier <&> LT.toStrict . AT.encodeToLazyText),
                     (Beckn.IS_MULTIMODAL_SEARCH, Just $ show justMultimodalSearch),
                     (Beckn.FROM_SPECIAL_LOCATION_ID, mbFromSpecialLocationId),
                     (Beckn.TO_SPECIAL_LOCATION_ID, mbToSpecialLocationId)
                   ],
            Beckn.paymentTags =
              [(Beckn.STRIPE_TEST, Just $ show True) | person.paymentMode == Just DMPM.TEST]
                ++ [ (Beckn.SETTLEMENT_AMOUNT, Nothing),
                     (Beckn.DELAY_INTEREST, Just "0"),
                     (Beckn.SETTLEMENT_BASIS, Just "INVOICE_RECIEPT"),
                     (Beckn.MANDATORY_ARBITRATION, Just "TRUE"),
                     (Beckn.COURT_JURISDICTION, Just txnCity)
                   ],
            Beckn.personTags =
              [ (Beckn.CUSTOMER_LANGUAGE, (Just . show) searchRequest.language),
                (Beckn.CUSTOMER_VEHICLE_CATEGORY, maybe Nothing (Just . show) (personVehicleCategory person)),
                (Beckn.DASHBOARD_USER, (Just . show) isDashboardRequest),
                (Beckn.CUSTOMER_DISABILITY, (decode . encode) tag),
                (Beckn.CUSTOMER_NAMMA_TAGS, show @Text @[Text] . fmap ((.getTagNameValue) . Yudhishthira.removeTagExpiry) <$> person.customerNammaTags),
                (Beckn.USER_OS_TYPE, show . (.deviceType) <$> searchRequest.clientDevice),
                (Beckn.USER_OS_VERSION, (.deviceVersion) <$> searchRequest.clientDevice),
                (Beckn.USER_MODEL_NAME, (.deviceModel) <$> searchRequest.clientDevice),
                (Beckn.USER_MANUFACTURER, searchRequest.clientDevice >>= (.deviceManufacturer)),
                (Beckn.USER_BUNDLE_VERSION, versionToText <$> searchRequest.clientBundleVersion),
                (Beckn.USER_SDK_VERSION, versionToText <$> searchRequest.clientSdkVersion),
                (Beckn.USER_BACKEND_APP_VERSION, searchRequest.backendAppVersion),
                (Beckn.RIDER_PREFERRED_OPTION, Just . show $ searchRequest.riderPreferredOption),
                (Beckn.EMAIL_DOMAIN, mbEmailDomain),
                (Beckn.BUSINESS_EMAIL_DOMAIN, mbBusinessEmailDomain)
              ]
                ++ maybe [] (\pn -> [(Beckn.CUSTOMER_PHONE_NUMBER, Just pn)]) phoneNumber
           }

    lastMaybe [] = Nothing
    lastMaybe xs = Just $ last xs

    validateStartAndReturnTime :: SearchRequestFlow m r => UTCTime -> UTCTime -> Maybe UTCTime -> m ()
    validateStartAndReturnTime now startTime returnTime = do
      whenJust returnTime $ \rt -> do
        when (rt <= startTime) $ throwError (InvalidRequest "Return time should be greater than start time")
      when ((120 `addUTCTime` startTime) < now && not justMultimodalSearch) $ throwError (InvalidRequest "Ride time should only be future time") -- 2 mins buffer
    getRouteDetails ::
      SearchRequestFlow m r =>
      DPerson.Person ->
      DMOC.MerchantOperatingCity ->
      Id SearchRequest.SearchRequest ->
      [LatLong] ->
      LatLong ->
      Bool ->
      Context.City ->
      RiderConfig ->
      Maybe Bool ->
      SearchReq ->
      m (RouteDetails, Maybe Text, Maybe Text)
    getRouteDetails person merchantOperatingCity searchRequestId stopsLatLong sourceLatLong roundTrip originCity riderCfg isMeterRide = \case
      OneWaySearch oneWayReq -> processOneWaySearch person merchantOperatingCity searchRequestId stopsLatLong sourceLatLong roundTrip riderCfg isMeterRide oneWayReq.enforceTollRoute oneWayReq.shouldCacheRoute
      AmbulanceSearch _ -> processOneWaySearch person merchantOperatingCity searchRequestId stopsLatLong sourceLatLong roundTrip riderCfg isMeterRide Nothing Nothing
      InterCitySearch _ -> processOneWaySearch person merchantOperatingCity searchRequestId stopsLatLong sourceLatLong roundTrip riderCfg isMeterRide Nothing Nothing
      RentalSearch rentalReq -> processRentalSearch person rentalReq stopsLatLong
      EasyBookingSearch easyBookingReq -> processEasyBookingSearch person easyBookingReq originCity
      DeliverySearch _ -> processOneWaySearch person merchantOperatingCity searchRequestId stopsLatLong sourceLatLong roundTrip riderCfg isMeterRide Nothing Nothing
      PTSearch _ -> do
        return
          ( RouteDetails
              { longestRouteDistance = Nothing,
                shortestRouteDistance = Nothing,
                shortestRouteDuration = Nothing,
                shortestRouteStaticDuration = Nothing,
                shortestRouteInfo = Nothing,
                multipleRoutes = Nothing,
                routeCacheUsed = False
              },
            Nothing,
            Nothing
          )
      FixedRouteSearch _ -> do
        return
          ( RouteDetails
              { longestRouteDistance = Just 0,
                shortestRouteDistance = Just 0,
                shortestRouteDuration = Just 0,
                shortestRouteStaticDuration = Just 0,
                shortestRouteInfo = Nothing,
                multipleRoutes = Nothing,
                routeCacheUsed = False
              },
            Nothing,
            Nothing
          )

    processOneWaySearch ::
      SearchRequestFlow m r =>
      DPerson.Person ->
      DMOC.MerchantOperatingCity ->
      Id SearchRequest.SearchRequest ->
      [LatLong] ->
      LatLong ->
      Bool ->
      RiderConfig ->
      Maybe Bool ->
      Maybe Bool ->
      Maybe Bool ->
      m (RouteDetails, Maybe Text, Maybe Text)
    processOneWaySearch person merchantOperatingCity searchRequestId stopsLatLong sourceLatLong roundTrip riderConfig isMeterRide mbEnforceTollRoute mbShouldCacheRoute = do
      destinationLatLong <- case lastMaybe stopsLatLong of
        Just latLong -> return (Just latLong)
        Nothing -> do
          case isMeterRide of
            Just True -> return Nothing
            _ -> throwError (InvalidRequest "Destination is required for Non-Meter Ride  OneWay Search ")
      latLongs <-
        if roundTrip
          then case destinationLatLong of
            Just latLong -> return [sourceLatLong, latLong, sourceLatLong]
            Nothing -> throwError (InvalidRequest "Destination is required for Round Trips ")
          else return $ sourceLatLong : stopsLatLong
      (routeDetails, mbDiscoveredSpecialLocId) <- calculateDistanceAndRoutes riderConfig merchantOperatingCity person searchRequestId latLongs mbEnforceTollRoute isDashboardRequest_ mbShouldCacheRoute
      mbDiscoveredDropSpecialLocId <- case destinationLatLong of
        Just dropLatLong -> fmap (.id.getId) <$> QSpecialLocation.findSpecialLocationByLatLong' dropLatLong
        Nothing -> pure Nothing
      pure (routeDetails, mbDiscoveredSpecialLocId, mbDiscoveredDropSpecialLocId)

    processRentalSearch :: SearchRequestFlow m r => DPerson.Person -> RentalSearchReq -> [LatLong] -> m (RouteDetails, Maybe Text, Maybe Text)
    processRentalSearch person rentalReq stopsLatLong = do
      case stopsLatLong of
        [] -> return (RouteDetails Nothing (Just rentalReq.estimatedRentalDistance) (Just rentalReq.estimatedRentalDuration) Nothing (Just (RouteInfo (Just rentalReq.estimatedRentalDuration) Nothing (Just rentalReq.estimatedRentalDistance) Nothing Nothing [] [] Nothing Nothing Nothing Nothing)) Nothing False, Nothing, Nothing)
        (stop : _) -> do
          void $ Serviceability.validateServiceability stop [] person
          return (RouteDetails Nothing (Just rentalReq.estimatedRentalDistance) (Just rentalReq.estimatedRentalDuration) Nothing (Just (RouteInfo (Just rentalReq.estimatedRentalDuration) Nothing (Just rentalReq.estimatedRentalDistance) Nothing Nothing [] [] Nothing Nothing Nothing Nothing)) Nothing False, Nothing, Nothing)

    -- No destination, no rider-given distance/duration estimate at all — the quote shown
    -- will just be the base fare from the regular (Progressive) fare policy; the real fare
    -- gets computed from actual GPS distance at end-ride.
    processEasyBookingSearch :: SearchRequestFlow m r => DPerson.Person -> EasyBookingSearchReq -> Context.City -> m (RouteDetails, Maybe Text, Maybe Text)
    processEasyBookingSearch _person _easyBookingReq _originCity =
      return
        ( RouteDetails
            { longestRouteDistance = Just 0,
              shortestRouteDistance = Just 0,
              shortestRouteDuration = Just 0,
              shortestRouteStaticDuration = Just 0,
              shortestRouteInfo = Nothing,
              multipleRoutes = Nothing,
              routeCacheUsed = False
            },
          Nothing,
          Nothing
        )

    updateRideSearchHotSpot :: SearchRequestFlow m r => DPerson.Person -> SearchReqLocation -> Merchant -> Maybe Bool -> Maybe Bool -> m ()
    updateRideSearchHotSpot person origin merchant isSourceManuallyMoved isSpecialLocation = do
      fork "ride search geohash frequencyUpdater" $ do
        hotSpotExcluded <- CQLF.isFeatureExcluded HOTSPOT
        unless hotSpotExcluded $ do
          HotSpotConfig {..} <- getOneConfig (HotSpotConfigDimensions {merchantOperatingCityId = "", merchantId = merchant.id.getId}) Nothing >>= fromMaybeM (InternalError "config not found for merchant")
          when (shouldSaveSearchHotSpot && shouldTakeHotSpot) do
            let mbHotSpotConfig = Just $ HotSpotConfig {..}
            mbFavourite <- CSavedLocation.findByLatLonAndRiderId person.id origin.gps
            hotSpotUpdate person.merchantId mbFavourite origin isSourceManuallyMoved mbHotSpotConfig
            updateForSpecialLocation person.merchantId origin isSpecialLocation mbHotSpotConfig

    fraudCheck :: SearchRequestFlow m r => DPerson.Person -> DMOC.MerchantOperatingCity -> SearchRequest.SearchRequest -> m ()
    fraudCheck person merchantOperatingCity searchRequest = do
      merchantConfigs <- getConfig (MerchantConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
      SMC.updateSearchFraudCounters person.id merchantConfigs
      mFraudDetected <- SMC.anyFraudDetected person.id merchantOperatingCity.id merchantConfigs (Just searchRequest)
      whenJust mFraudDetected $ \mc -> SMC.blockCustomer person.id (Just mc.id) (Just "Blocked by fraud detection") DCBT.Application Nothing

buildSearchRequest ::
  SearchRequestFlow m r =>
  Id SearchRequest.SearchRequest ->
  Maybe (Id DC.Client) ->
  DPerson.Person ->
  Location.Location ->
  DMOC.MerchantOperatingCity ->
  Maybe Location.Location ->
  Maybe Distance ->
  Maybe Distance ->
  UTCTime ->
  Maybe UTCTime ->
  Bool ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Seconds ->
  Maybe Seconds ->
  DRPO.RiderPreferredOption ->
  DistanceUnit ->
  Maybe Int ->
  Bool ->
  Maybe Text ->
  Maybe Bool ->
  [Location.Location] ->
  Maybe DRL.DriverIdentifier ->
  [LYT.ConfigVersionMap] ->
  Maybe Bool ->
  Maybe (Id DTRL.RecentLocation) ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Enums.VehicleCategory ->
  Bool ->
  Bool ->
  Maybe Text ->
  [BusLocation] ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Seconds ->
  m SearchRequest.SearchRequest
buildSearchRequest searchRequestId mbClientId person pickup merchantOperatingCity mbDrop mbMaxDistance mbDistance startTime returnTime roundTrip bundleVersion clientVersion clientConfigVersion clientRnVersion device disabilityTag duration staticDuration riderPreferredOption distanceUnit totalRidesCount isDashboardRequest mbPlaceNameSource hasStops stops mbDriverReferredInfo configVersionMap isMeterRide recentLocationId routeCode destinationStopCode originStopCode vehicleCategory isReservedRideSearch justMultimodalSearch multimodalSearchRequestId busLocationData fromSpecialLocationId toSpecialLocationId discoveredSpecialLocationId discoveredDropSpecialLocationId mbEnableSyncSearch mbIsWhatsappRequest mbRouteCacheUsed mbIsSilentReallocationEnabled mbSilentReallocationWindowSeconds = do
  let searchMode =
        if isReservedRideSearch
          then Just SearchRequest.RESERVE
          else Nothing
  now <- getCurrentTime
  validTill <- getSearchRequestExpiry startTime
  cloudType <- asks (.cloudType)
  deploymentVersion <- asks (.version)
  return
    SearchRequest.SearchRequest
      { id = searchRequestId,
        startTime,
        returnTime,
        roundTrip = Just roundTrip,
        validTill = validTill,
        riderId = person.id,
        fromLocation = pickup,
        toLocation = mbDrop,
        distance = mbDistance,
        maxDistance = mbMaxDistance,
        merchantId = person.merchantId,
        merchantOperatingCityId = merchantOperatingCity.id,
        clientId = mbClientId,
        createdAt = now,
        estimatedRideDuration = duration,
        estimatedRideStaticDuration = staticDuration,
        device = device,
        hasStops,
        clientBundleVersion = bundleVersion,
        clientSdkVersion = clientVersion,
        clientReactNativeVersion = clientRnVersion,
        clientDevice = getDeviceFromText device,
        clientConfigVersion = clientConfigVersion,
        backendConfigVersion = Nothing,
        backendAppVersion = Just deploymentVersion.getDeploymentVersion,
        language = person.language,
        customerExtraFee = Nothing,
        negativeFareAdjustment = Nothing,
        autoAssignEnabled = Nothing,
        autoAssignEnabledV2 = Nothing,
        selectedPaymentMethodId = Nothing,
        selectedPaymentInstrument = Nothing,
        isPetRide = Nothing,
        isAdvanceBookingEnabled = Nothing,
        availablePaymentMethods = [],
        riderPreferredOption, -- this is just to store the rider preference for the ride type to handle backward compatibility
        distanceUnit,
        stops,
        totalRidesCount,
        isDashboardRequest = Just isDashboardRequest,
        isWhatsappRequest = mbIsWhatsappRequest,
        placeNameSource = mbPlaceNameSource,
        initiatedBy = Nothing,
        driverIdentifier = mbDriverReferredInfo,
        hasMultimodalSearch = Just False,
        configInExperimentVersions = configVersionMap,
        isMeterRideSearch = isMeterRide,
        numberOfPassengers = Nothing,
        numberOfCheckInBags = Nothing,
        numberOfCabinBags = Nothing,
        destinationStopCode = destinationStopCode,
        originStopCode = originStopCode,
        allJourneysLoaded = Just False,
        searchMode = searchMode,
        isMultimodalSearch = Just justMultimodalSearch,
        onSearchFailed = Nothing,
        offersFraudCheckFailureReason = Nothing,
        cloudType = cloudType,
        syncSearch = mbEnableSyncSearch,
        -- Only the better-route-point shadow built in SharedLogic.BetterRoutePointSearch
        -- sets these; a search the customer actually made is never a shadow of anything.
        parentSearchRequestId = Nothing,
        -- Set later, by SharedLogic.BetterRoutePointSearch, if a suggestion is found.
        hasBetterPointSuggestion = Nothing,
        betterPointWalkToPickup = Nothing,
        betterPointWalkFromDrop = Nothing,
        betterPointRideDistanceSaved = Nothing,
        routeCacheUsed = mbRouteCacheUsed,
        isSilentReallocationEnabled = mbIsSilentReallocationEnabled,
        silentReallocationWindowSeconds = mbSilentReallocationWindowSeconds,
        rescheduledFromBookingId = Nothing, -- set by 'search' for a reschedule search
        isScheduled = Nothing, -- what the provider says of the search, set by its on_search (Domain.Action.Beckn.OnSearch)
        ..
      }
  where
    getSearchRequestExpiry :: SearchRequestFlow m r => UTCTime -> m UTCTime
    getSearchRequestExpiry time = do
      searchRequestExpiry <- maybe 1800 fromIntegral <$> asks (.searchRequestExpiry)
      pure $ addUTCTime (fromInteger searchRequestExpiry) time

routeCacheGeohashPrecision :: Int
routeCacheGeohashPrecision = 9

routeCacheMaxAge :: NominalDiffTime
routeCacheMaxAge = fromInteger (30 * 24 * 60 * 60)

getLocalHourOfDay :: Seconds -> UTCTime -> Int
getLocalHourOfDay timeDiffFromUtc now =
  let localTime = addUTCTime (fromIntegral timeDiffFromUtc.getSeconds) now
   in Time.todHour (Time.timeToTimeOfDay (Time.utctDayTime localTime)) + 1

calculateDistanceAndRoutes ::
  SearchRequestFlow m r =>
  RiderConfig ->
  DMOC.MerchantOperatingCity ->
  DPerson.Person ->
  Id SearchRequest.SearchRequest ->
  [LatLong] ->
  Maybe Bool -> -- mbEnforceTollRoute, echoed from the serviceability response by the UI
  Bool ->
  Maybe Bool ->
  m (RouteDetails, Maybe Text)
calculateDistanceAndRoutes riderConfig merchantOperatingCity person searchRequestId latLongs mbEnforceTollRoute isDashboardRequest mbShouldCacheRoute = do
  now <- getCurrentTime
  let neLatLongs = NE.fromList latLongs
      sourceLatLong = NE.head neLatLongs
      destLatLong = NE.last neLatLongs
      cacheEnabled = mbShouldCacheRoute == Just True
      cacheReadEnabled = riderConfig.enableRouteCacheRead == Just True
      hourOfDay = getLocalHourOfDay riderConfig.timeDiffFromUtc now
      isPointToPointTrip = length latLongs == 2
      mbPickupGeohash = T.pack <$> Geohash.encode routeCacheGeohashPrecision (sourceLatLong.lat, sourceLatLong.lon)
      mbDropGeohash = T.pack <$> Geohash.encode routeCacheGeohashPrecision (destLatLong.lat, destLatLong.lon)
      mbCacheKey = if isPointToPointTrip then (,) <$> mbPickupGeohash <*> mbDropGeohash else Nothing

  mbSpecialLocation <- withTimeAPI "rideSearch" "findSpecialLocationByLatLong" $ QSpecialLocation.findSpecialLocationByLatLongFull sourceLatLong

  let mbSpecialLocationEnforceToll = QSpecialLocation.filterGates mbSpecialLocation True >>= (.enforceTollRoute)
  mbRedisFlag :: Maybe Bool <- Redis.safeGet (DSrv.enforceTollRouteRedisKey person.id)
  let mustEnforceToll = fromMaybe False mbEnforceTollRoute || fromMaybe False mbRedisFlag || fromMaybe False mbSpecialLocationEnforceToll
      isAvoidTollEffective = if mustEnforceToll then False else riderConfig.isAvoidToll
      finalEffectiveToll = if isDashboardRequest then not <$> mbEnforceTollRoute else Just isAvoidTollEffective

  mbCacheEntry <-
    case (cacheReadEnabled, mbCacheKey) of
      (True, Just (pickupGeohash, dropGeohash)) -> QCachedRouteResponse.findByRiderIdAndGeohashAndHourRangeAndToll person.id pickupGeohash dropGeohash hourOfDay finalEffectiveToll
      _ -> pure Nothing
  let mbFreshCacheEntry = mfilter (\entry -> Time.diffUTCTime now entry.createdAt <= routeCacheMaxAge) mbCacheEntry
      isDurationDeviationAcceptable entry =
        case (entry.durationStaticDurationDiff, riderConfig.routeCacheMaxDurationDeviation) of
          (Just diff, Just maxDeviation) -> diff <= maxDeviation
          _ -> True
      mbCachedRawRoutes = (.routes) <$> mfilter isDurationDeviationAcceptable mbFreshCacheEntry
      staleEntryExists = isJust mbCacheEntry && isNothing mbFreshCacheEntry

  rawRoutes <- case mbCachedRawRoutes of
    Just cachedRoutes -> do
      logInfo $ "Route cache hit for rider " <> person.id.getId <> " at hour " <> show hourOfDay
      pure cachedRoutes
    Nothing -> do
      let request =
            Maps.GetRoutesReq
              { waypoints = neLatLongs,
                calcPoints = True,
                mode = Just Maps.CAR
              }
      withTimeAPI "rideSearch" "getRoutes" $ JMU.measureLatency (Maps.getRoutes finalEffectiveToll person.id person.merchantId (Just merchantOperatingCity.id) (Just searchRequestId.getId) request) "DSearch Maps.getRoutes"
  when (isNothing mbFreshCacheEntry && (cacheEnabled || staleEntryExists)) $
    whenJust mbCacheKey $ \(pickupGeohash, dropGeohash) ->
      fork "caching route response" $
        upsertCachedRouteResponse person merchantOperatingCity pickupGeohash dropGeohash hourOfDay finalEffectiveToll rawRoutes riderConfig.distanceWeightage now

  finalRoutes <-
    if mustEnforceToll
      then withTimeAPI "rideSearch" "filterRoutesPreferringToll" $ TollsDetector.filterRoutesPreferringToll merchantOperatingCity.id.getId rawRoutes
      else pure rawRoutes

  let distanceWeightage = riderConfig.distanceWeightage
      durationWeightage = 100 - distanceWeightage
      (shortestRouteInfo, shortestRouteIndex) = Search.getEfficientRouteInfo finalRoutes distanceWeightage durationWeightage
      longestRouteDistance = (.distance) =<< Search.getLongestRouteDistance finalRoutes
      shortestRouteDistance = (.distance) =<< shortestRouteInfo
      shortestRouteDuration = (.duration) =<< shortestRouteInfo
      shortestRouteStaticDuration = (.staticDuration) =<< shortestRouteInfo
      mbDiscoveredSpecialLocId = fmap (.id.getId) mbSpecialLocation
      routeCacheUsed = isJust mbCachedRawRoutes
  return (RouteDetails {multipleRoutes = Just $ Search.updateEfficientRoutePosition finalRoutes shortestRouteIndex, ..}, mbDiscoveredSpecialLocId)

upsertCachedRouteResponse ::
  SearchRequestFlow m r =>
  DPerson.Person ->
  DMOC.MerchantOperatingCity ->
  Text ->
  Text ->
  Int ->
  Maybe Bool ->
  [Maps.RouteInfo] ->
  Int ->
  UTCTime ->
  m ()
upsertCachedRouteResponse person merchantOperatingCity pickupGeohash dropGeohash hourOfDay avoidToll routes distanceWeightage now = do
  QCachedRouteResponse.deleteByRiderIdAndGeohashAndHourAndToll person.id pickupGeohash dropGeohash hourOfDay avoidToll
  newId <- generateGUID
  let (shortestRouteInfo, _) = Search.getEfficientRouteInfo routes distanceWeightage (100 - distanceWeightage)
  QCachedRouteResponse.create $
    DCachedRouteResponse.CachedRouteResponse
      { id = newId,
        riderId = person.id,
        pickupGeohash = pickupGeohash,
        dropGeohash = dropGeohash,
        hourOfDay = hourOfDay,
        avoidToll = avoidToll,
        distance = (.distance) =<< shortestRouteInfo,
        duration = (.duration) =<< shortestRouteInfo,
        durationStaticDurationDiff = mkDurationStaticDurationDiff shortestRouteInfo,
        routes = routes,
        merchantId = Just person.merchantId,
        merchantOperatingCityId = Just merchantOperatingCity.id,
        createdAt = now,
        updatedAt = now
      }

mkDurationStaticDurationDiff :: Maybe Maps.RouteInfo -> Maybe Seconds
mkDurationStaticDurationDiff mbRouteInfo = do
  routeInfo <- mbRouteInfo
  duration <- routeInfo.duration
  staticDuration <- routeInfo.staticDuration
  pure . Seconds $ duration.getSeconds - staticDuration.getSeconds
