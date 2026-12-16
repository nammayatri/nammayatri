{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.Search
  ( DSearch.SearchReq (..),
    DSearch.SearchRes (..),
    SearchResp (..),
    DSearch.OneWaySearchReq (..),
    DSearch.PublicTransportSearchReq (..),
    DSearch.RentalSearchReq (..),
    DSearch.SearchReqLocation (..),
    API,
    SearchAPI,
    SuggestedFareAPI,
    SuggestedFareReq (..),
    SuggestedFarePoint (..),
    search',
    search,
    handler,
    searchTrigger',
  )
where

import qualified API.Beckn.OnSearch as BeckOnSearch
import qualified API.Types.UI.CRIS as Fields
import qualified API.Types.UI.MultimodalConfirm as ApiTypes
import qualified API.Types.UI.RiderLocation as RL
import qualified API.UI.CancelSearch as CancelSearch
import qualified Beckn.ACL.Cancel as ACL
import qualified Beckn.ACL.Search as TaxiACL
import qualified Beckn.Types.Core.Taxi.API.Search as BecknSearchAPI
import qualified BecknV2.FRFS.Enums as Spec
import qualified BecknV2.OnDemand.Enums
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Tags as BecknTags
import Control.Applicative ((<|>))
import qualified Control.Concurrent.MVar as MVar
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Data.Aeson
import qualified Data.HashMap.Strict as HM
import Data.List (sortOn)
import qualified Data.Text as T
import qualified Domain.Action.Beckn.OnSearch as DOnSearch
import qualified Domain.Action.UI.Cancel as DCancel
import qualified Domain.Action.UI.MultimodalConfirm as DMC
import qualified Domain.Action.UI.Quote as DQuote
import qualified Domain.Action.UI.Search as DSearch
import qualified Domain.Types.Booking as Booking
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.CancellationReason as SCR
import qualified Domain.Types.Client as DC
import qualified Domain.Types.Estimate as Fields
import qualified Domain.Types.EstimateStatus as Estimate
import Domain.Types.FRFSRouteDetails (gtfsIdtoDomainCode)
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Journey as Journey
import qualified Domain.Types.JourneyLeg as DJourneyLeg
import Domain.Types.LocationAddress (LocationAddress)
import qualified Domain.Types.Merchant as Merchant
import Domain.Types.MerchantOperatingCity
import Domain.Types.MultimodalPreferences as DMP
import qualified Domain.Types.Person as Person
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.SearchRequest as SearchRequest
import qualified Domain.Types.Trip as DTrip
import Domain.Utils (mapConcurrentlyInChunks)
import Environment
import qualified EulerHS.Language as L
import EulerHS.Types (Awaitable, AwaitingError (..))
import qualified EulerHS.Types as ET
import ExternalBPP.ExternalAPI.CallAPI as CallAPI
import ExternalBPP.ExternalAPI.Subway.CRIS.RouteFareV3 as RouteFareV3
import ExternalBPP.ExternalAPI.Subway.CRIS.SDKData
import Kernel.External.Encryption
import Kernel.External.Maps.Google.MapsClient.Types
import Kernel.External.Maps.Types
import qualified Kernel.External.Maps.Types as MapsTypes
import qualified Kernel.External.MultiModal.Interface as MInterface
import qualified Kernel.External.MultiModal.Interface as MultiModal
import Kernel.External.MultiModal.Interface.Types as MultiModalTypes
import qualified Kernel.External.MultiModal.Interface.Types as MultiModalLeg (MultiModalLeg (..))
import qualified Kernel.External.MultiModal.Interface.Types as MultiModalRouteDetails (MultiModalRouteDetails (..))
import qualified Kernel.External.Slack.Flow as SF
import Kernel.External.Slack.Types (SlackConfig)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics
import qualified Kernel.Types.Beckn.Domain as BecknDomain
import Kernel.Types.Common hiding (id)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter
import Kernel.Types.Version
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTimeAPI)
import Kernel.Utils.SlidingWindowLimiter
import Kernel.Utils.Version
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.JourneyLeg.Taxi as JLT
import qualified Lib.JourneyModule.Base as JM
import qualified Lib.JourneyModule.Types as JMTypes
import qualified Lib.JourneyModule.Utils as JMU
import Servant hiding (throwError)
import qualified SharedLogic.BetterRoutePointCache as BRPC
import qualified SharedLogic.BetterRoutePointSearch as BRPS
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.GatewayLookup as GatewayLookup
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import SharedLogic.Search as DSearch
import qualified SharedLogic.SyncSearchDispatch as SSD
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Estimate as QEstimate
import qualified Storage.Queries.Person as Person
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSearchRequestLite
import qualified Storage.Queries.Ride as QR
import qualified Storage.Queries.SearchRequest as QSearchRequest
import Tools.Auth
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.FlowHandling (withFlowHandlerAPIPersonId)
import qualified Tools.Maps as Maps
import qualified Tools.MultiModal as TMultiModal
import TransactionLogs.Types

-------- Search Flow --------

-- /rideSearch response. Defined here (not in SharedLogic.Search) so it can
-- carry a typed Maybe DQuote.GetQuotesRes inline payload without creating a
-- circular import — Domain.Action.UI.Quote already imports SharedLogic.Search
-- for unrelated helpers.
data SearchResp = SearchResp
  { searchId :: Id SearchRequest.SearchRequest,
    searchExpiry :: UTCTime,
    routeInfo :: Maybe Maps.RouteInfo,
    -- Inline /rideSearch/:id/results payload populated for onUs flows when
    -- /internal/sync_search returns within the HTTP timeout. Carries the
    -- exact same shape as a successful GET /rideSearch/:id/results response,
    -- so the frontend can render quotes/estimates without an extra poll.
    -- Frontend contract: when present, render directly; when null, fall back
    -- to polling /rideSearch/:id/results (legacy behaviour).
    -- Backward-compatible: legacy clients ignore the unknown field.
    results :: Maybe DQuote.GetQuotesRes,
    -- | Whether walk-and-save shapes were detected for this search. They are measured, built
    -- and priced in the background, so poll 'alternateSuggestions' on /rideSearch/:id/results
    -- until 'allLoaded'; it may settle with none if the walks fail the cap on the map.
    hasAlternates :: Maybe Bool
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data MultimodalWarning
  = NoSingleModeRoutes
  | NoUserPreferredFirstJourney
  | NoPublicTransportRoutes
  deriving (Generic, FromJSON, ToJSON, ToSchema)

data MultimodalSearchResp = MultimodalSearchResp
  { searchId :: Id SearchRequest.SearchRequest,
    searchExpiry :: UTCTime,
    journeys :: [DQuote.JourneyData],
    firstJourney :: Maybe DQuote.JourneyData,
    firstJourneyInfo :: Maybe ApiTypes.JourneyInfoResp,
    showMultimodalWarning :: Bool,
    multimodalWarning :: Maybe MultimodalWarning,
    crisSdkToken :: Maybe Text,
    viaRoutes :: [JMU.ViaRouteDetails]
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

type API =
  SearchAPI
    :<|> SuggestedFareAPI
    :<|> "multimodalSearch"
      :> TokenAuth
      :> ReqBody '[JSON] DSearch.SearchReq
      :> Header "initateJourney" Bool
      :> Header "x-bundle-version" Version
      :> Header "x-client-version" Version
      :> Header "x-config-version" Version
      :> Header "x-rn-version" Text
      :> Header "client-id" (Id DC.Client)
      :> Header "x-device" Text
      :> Header "is-dashboard-request" Bool
      :> Header "imei-number" Text
      :> Header "departure-time" UTCTime
      :> Header "x-client-features" Text
      :> QueryParam "filterServiceAndJrnyType" Bool
      :> QueryParam "newServiceTiers" [Spec.ServiceTierType]
      :> QueryParam "hasPasses" Bool
      :> QueryParam "enforceFRFSPass" Bool
      :> Post '[JSON] MultimodalSearchResp

type SearchAPI =
  "rideSearch"
    :> TokenAuth
    :> ReqBody '[JSON] DSearch.SearchReq
    :> Header "x-bundle-version" Version
    :> Header "x-client-version" Version
    :> Header "x-config-version" Version
    :> Header "x-rn-version" Text
    :> Header "client-id" (Id DC.Client)
    :> Header "x-device" Text
    :> Header "is-dashboard-request" Bool
    :> QueryParam "filterServiceAndJrnyType" Bool
    :> QueryParam "newServiceTiers" [Spec.ServiceTierType]
    :> QueryParam "enableSyncSearch" Bool
    :> QueryParam "hasPasses" Bool
    :> QueryParam "enforceFRFSPass" Bool
    :> Post '[JSON] SearchResp

-- | Prices one walk-and-save shape the customer asked for.
--
-- /rideSearch/ lists the shapes it found but only prices the one it would pick; this is
-- how the rest get a fare, and equally how a shape the customer invented gets one, by
-- nudging a suggested marker somewhere they would rather be picked up. Either way it is
-- the same thing: a point a short walk from where they said, priced as a search of its own
-- against the route the parent search already resolved.
type SuggestedFareAPI =
  "rideSearch"
    :> "suggestedFare"
    :> TokenAuth
    :> ReqBody '[JSON] SuggestedFareReq
    :> Post '[JSON] DQuote.SuggestedEstimates

-- | An endpoint the customer chose, with what their own geocoder calls it. The address is
-- optional because the app does not always have one to hand; when it is missing the
-- backend reverse-geocodes the point rather than leaving the parent's address on a
-- location that is no longer there.
data SuggestedFarePoint = SuggestedFarePoint
  { gps :: MapsTypes.LatLong,
    address :: Maybe LocationAddress
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- | At least one of the two ends has to move -- with neither, this is just the search the
-- customer already has.
data SuggestedFareReq = SuggestedFareReq
  { parentSearchId :: Id SearchRequest.SearchRequest,
    suggestedPickup :: Maybe SuggestedFarePoint,
    suggestedDrop :: Maybe SuggestedFarePoint
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

handler :: FlowServer API
handler = search :<|> suggestedFare :<|> multimodalSearchHandler

allRoutesLoadedKey :: Text -> Text
allRoutesLoadedKey searchReqId = "allRoutesLoaded:" <> searchReqId

cacheAllRoutesLoadedKey :: Text -> Bool -> Flow ()
cacheAllRoutesLoadedKey searchReqId allRoutesLoaded = do
  let key = allRoutesLoadedKey searchReqId
  Redis.setExp key allRoutesLoaded 600

getAllRoutesLoadedKey :: Text -> Flow Bool
getAllRoutesLoadedKey searchReqId = do
  let key = allRoutesLoadedKey searchReqId
  Redis.safeGet key >>= \case
    Just allRoutesLoaded -> return allRoutesLoaded
    Nothing -> return False

getDoMultimodalSearch :: DSearch.SearchReq -> Maybe Bool
getDoMultimodalSearch = \case
  DSearch.OneWaySearch DSearch.OneWaySearchReq {doMultimodalSearch} -> doMultimodalSearch
  DSearch.RentalSearch DSearch.RentalSearchReq {doMultimodalSearch} -> doMultimodalSearch
  DSearch.InterCitySearch DSearch.InterCitySearchReq {doMultimodalSearch} -> doMultimodalSearch
  DSearch.AmbulanceSearch DSearch.OneWaySearchReq {doMultimodalSearch} -> doMultimodalSearch
  DSearch.DeliverySearch DSearch.OneWaySearchReq {doMultimodalSearch} -> doMultimodalSearch
  DSearch.PTSearch DSearch.PublicTransportSearchReq {doMultimodalSearch} -> doMultimodalSearch
  DSearch.FixedRouteSearch DSearch.FixedRouteSearchReq {doMultimodalSearch} -> doMultimodalSearch
  -- EasyBooking has no multimodal search concept (destination-less, single-tier only).
  DSearch.EasyBookingSearch DSearch.EasyBookingSearchReq {} -> Nothing

search :: (Id Person.Person, Id Merchant.Merchant) -> DSearch.SearchReq -> Maybe Version -> Maybe Version -> Maybe Version -> Maybe Text -> Maybe (Id DC.Client) -> Maybe Text -> Maybe Bool -> Maybe Bool -> Maybe [Spec.ServiceTierType] -> Maybe Bool -> Maybe Bool -> Maybe Bool -> FlowHandler SearchResp
search (personId, merchantId) req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbClientId mbDevice mbIsDashboardRequest mbFilterServiceAndJrnyType mbNewServiceTiers mbEnableSyncSearch mbHasPasses mbEnforceFRFSPass = withFlowHandlerAPIPersonId personId $ search' (personId, merchantId) req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbClientId mbDevice mbIsDashboardRequest mbFilterServiceAndJrnyType mbNewServiceTiers mbEnableSyncSearch Nothing mbHasPasses mbEnforceFRFSPass

-- mbIsWhatsappRequest is not a client-facing API param (this handler is the HTTP route);
-- it's only ever True when the WhatsApp bot calls search' directly, in-process
-- (WhatsappBot/Adapter/Backend.hs), bypassing this HTTP entry point entirely.
search' :: (Id Person.Person, Id Merchant.Merchant) -> DSearch.SearchReq -> Maybe Version -> Maybe Version -> Maybe Version -> Maybe Text -> Maybe (Id DC.Client) -> Maybe Text -> Maybe Bool -> Maybe Bool -> Maybe [Spec.ServiceTierType] -> Maybe Bool -> Maybe Bool -> Maybe Bool -> Maybe Bool -> Flow SearchResp
search' (personId, merchantId) req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbClientId mbDevice mbIsDashboardRequest mbFilterServiceAndJrnyType mbNewServiceTiers mbEnableSyncSearch mbIsWhatsappRequest mbHasPasses mbEnforceFRFSPass = withPersonIdLogTag personId $
  withTimeAPI "rideSearch" "total" $ do
    let isDashboardRequest = fromMaybe False mbIsDashboardRequest
    unless isDashboardRequest $ checkSearchRateLimit personId
    fork "updating person versions" $ updateVersions personId mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice
    merchant <- CQM.findById (cast merchantId) >>= fromMaybeM (MerchantNotFound merchantId.getId)
    -- TODO : remove this code after multiple search req issue get fixed from frontend
    --BEGIN
    whenJust merchant.stuckRideAutoCancellationBuffer $ \stuckRideAutoCancellationBuffer -> do
      mbSReq <- QSearchRequestLite.findLastSearchRequestInKVLite personId
      shouldCancelPrevSearch <- maybe (return False) (checkValidSearchReq merchant.scheduleRideBufferTime) mbSReq
      when shouldCancelPrevSearch $ do
        fork "handle multiple search request issue" $ do
          case mbSReq of
            Just sReq -> do
              mbEstimate <- QEstimate.findBySRIdAndStatusesInKV sReq.id [Estimate.DRIVER_QUOTE_REQUESTED, Estimate.GOT_DRIVER_QUOTE]
              case mbEstimate of
                Just estimate -> do
                  resp <- withTryCatch "cancelSearch:search" $ CancelSearch.cancelSearch' (personId, merchantId) estimate.id
                  case resp of
                    Left _ -> void $ handleBookingCancellation merchantId personId stuckRideAutoCancellationBuffer sReq.id req
                    Right _ -> pure ()
                Nothing -> void $ handleBookingCancellation merchantId personId stuckRideAutoCancellationBuffer sReq.id req
            _ -> pure ()
    -- TODO : remove this code after multiple search req issue get fixed from frontend
    --END
    dSearchRes <- withTimeAPI "rideSearch" "domainSearch" $ DSearch.search personId req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbClientId mbDevice isDashboardRequest False Nothing mbEnableSyncSearch mbIsWhatsappRequest Nothing
    dispatchRes <- withTimeAPI "rideSearch" "dispatchSearchToBpp" $ dispatchSearchToBpp merchantId req dSearchRes mbEnableSyncSearch
    fork "Multimodal Search" $ do
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = dSearchRes.searchRequest.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound dSearchRes.searchRequest.merchantOperatingCityId.getId)
      let mbDoMultimodalSearch = getDoMultimodalSearch req
      if riderConfig.makeMultiModalSearch && (isNothing mbDoMultimodalSearch || fromMaybe False mbDoMultimodalSearch)
        then void (multiModalSearch dSearchRes.searchRequest riderConfig riderConfig.initiateFirstMultimodalJourney True req personId Nothing mbFilterServiceAndJrnyType mbNewServiceTiers mbHasPasses mbEnforceFRFSPass False Nothing Nothing (pure ()))
        else QSearchRequest.updateAllJourneysLoaded (Just True) dSearchRes.searchRequest.id
    return $
      SearchResp
        { searchId = dSearchRes.searchRequest.id,
          searchExpiry = dSearchRes.searchRequestExpiry,
          routeInfo = dSearchRes.shortestRouteInfo,
          results = dispatchRes.inlineResults,
          hasAlternates = Just dispatchRes.hasAlternates
        }
  where
    -- TODO : remove this code after multiple search req issue get fixed from frontend
    --BEGIN
    checkValidSearchReq scheduleRideBufferTime sReq = do
      now <- getCurrentTime
      let isNonScheduled = diffUTCTime sReq.startTime sReq.createdAt < scheduleRideBufferTime
          isValid = sReq.validTill > now
      return $ isNonScheduled && isValid

maxConcurrentRouteBuilds :: Int
maxConcurrentRouteBuilds = 4

maxConcurrentJourneysFirstRouteBuilds :: Int
maxConcurrentJourneysFirstRouteBuilds = 16

firstJourneyAtHead :: Maybe DQuote.JourneyData -> [DQuote.JourneyData] -> [DQuote.JourneyData]
firstJourneyAtHead Nothing journeys = journeys
firstJourneyAtHead (Just firstJourney) journeys = firstJourney : filter (\journey -> journey.journeyId /= firstJourney.journeyId) journeys

allJourneysWaitBudget :: NominalDiffTime
allJourneysWaitBudget = 1.2

maxConcurrentJourneyPricing :: Int
maxConcurrentJourneyPricing = 4

journeysFirstOtherPricingWait :: ET.Microseconds
journeysFirstOtherPricingWait = ET.Microseconds 5000000

hasJourneysFirstClientFeature :: Maybe Text -> Bool
hasJourneysFirstClientFeature = maybe False (elem "JOURNEYS_FIRST" . map T.strip . T.splitOn ",")

isPTSearchReq :: DSearch.SearchReq -> Bool
isPTSearchReq = \case
  DSearch.PTSearch _ -> True
  _ -> False

mkMultimodalTransitRoutesReq :: DRC.RiderConfig -> DMP.JourneyOptionsSortingType -> Bool -> Maybe UTCTime -> LatLngV2 -> LatLngV2 -> GetTransitRoutesReq
mkMultimodalTransitRoutesReq riderConfig sortingType isSingleMode mbDepartureTime fromLocation toLocation =
  GetTransitRoutesReq
    { origin = WayPointV2 {location = LocationV2 {latLng = LatLngV2 {latitude = fromLocation.latitude, longitude = fromLocation.longitude}}},
      destination = WayPointV2 {location = LocationV2 {latLng = LatLngV2 {latitude = toLocation.latitude, longitude = toLocation.longitude}}},
      arrivalTime = Nothing,
      departureTime = mbDepartureTime,
      mode = Nothing,
      transitPreferences = Nothing,
      transportModes = Nothing,
      minimumWalkDistance = riderConfig.minimumWalkDistance,
      permissibleModes = fromMaybe [] riderConfig.permissibleModes,
      maxAllowedPublicTransportLegs = riderConfig.maxAllowedPublicTransportLegs,
      sortingType = JMU.convertSortingType sortingType,
      walkSpeed = if isSingleMode then riderConfig.singleModeWalkSpeed else Nothing
    }

prefetchTransitRoutes :: Id Person.Person -> DSearch.SearchReq -> Maybe UTCTime -> MerchantOperatingCity -> DRC.RiderConfig -> Awaitable (Either Text ApiTypes.MultimodalUserPreferences) -> Flow (Maybe (MultiModalTypes.MultiModalServiceConfig, MultiModalTypes.GetTransitRoutesReq, Maybe MultiModalTypes.MultiModalResponse))
prefetchTransitRoutes personId req' mbDepartureTime merchantOperatingCity cityRiderConfig userPreferencesPrefetch = do
  now <- getCurrentTime
  let searchDetails = DSearch.extractSearchDetails now req'
  transitServiceReq <- TMultiModal.getTransitServiceReq merchantOperatingCity.merchantId merchantOperatingCity.id
  case (transitServiceReq, lastMay searchDetails.stops) of
    (MultiModalTypes.OTPTransitConfig _, Just destinationStop) -> do
      userPreferences <- awaitUserPreferences personId merchantOperatingCity.merchantId (Just userPreferencesPrefetch)
      let transitRoutesReq =
            mkMultimodalTransitRoutesReq
              cityRiderConfig
              (fromMaybe DMP.FASTEST userPreferences.journeyOptionsSortingType)
              False
              mbDepartureTime
              (LatLngV2 {latitude = searchDetails.origin.gps.lat, longitude = searchDetails.origin.gps.lon})
              (LatLngV2 {latitude = destinationStop.gps.lat, longitude = destinationStop.gps.lon})
      transitRoutes <- MultiModal.getTransitRoutes Nothing (Just merchantOperatingCity.id.getId) transitServiceReq transitRoutesReq
      pure (Just (transitServiceReq, transitRoutesReq, transitRoutes))
    _ -> pure Nothing

awaitUserPreferences :: Id Person.Person -> Id Merchant.Merchant -> Maybe (Awaitable (Either Text ApiTypes.MultimodalUserPreferences)) -> Flow ApiTypes.MultimodalUserPreferences
awaitUserPreferences personId merchantId mbUserPreferencesPrefetch =
  case mbUserPreferencesPrefetch of
    Nothing -> fetchUserPreferences
    Just userPreferencesPrefetch ->
      L.await Nothing userPreferencesPrefetch >>= \case
        Right userPreferences -> pure userPreferences
        Left err -> do
          logError $ "Multimodal user preferences prefetch failed, reading them again: " <> show err
          fetchUserPreferences
  where
    fetchUserPreferences = DMC.getMultimodalUserPreferences (Just personId, merchantId)

syncSearchTimeoutMicros :: ET.Microseconds
syncSearchTimeoutMicros = ET.Microseconds 5000000 -- 5 seconds

withDpInputsPublishTag :: DSearch.SearchRes -> DSearch.SearchRes
withDpInputsPublishTag res =
  res {DSearch.taggings = addPublishTag <$> res.taggings}
  where
    addPublishTag taggings = taggings {BecknTags.fulfillmentTags = taggings.fulfillmentTags <> [(BecknTags.PUBLISH_DYNAMIC_PRICING_INPUTS, Just "True")]}

-- | The inline /rideSearch/:id/results payload when the sync path produced one, and whether
-- any walk-and-save shape is being priced in the background for this search.
data DispatchRes = DispatchRes
  { inlineResults :: Maybe DQuote.GetQuotesRes,
    hasAlternates :: Bool
  }

dispatchSearchToBpp :: Id Merchant.Merchant -> DSearch.SearchReq -> DSearch.SearchRes -> Maybe Bool -> Flow DispatchRes
dispatchSearchToBpp merchantId req dSearchRes mbEnableSyncSearch = do
  mbRiderConfig <- withTimeAPI "rideSearch" "getRiderConfigForDispatch" $ getConfig (RiderConfigDimensions {merchantOperatingCityId = dSearchRes.searchRequest.merchantOperatingCityId.getId}) Nothing
  shouldSync <-
    if fromMaybe False mbEnableSyncSearch
      then do
        let mbSyncCfg = mbRiderConfig >>= (.syncSearchDispatchConfig)
            mbFromSpecialLocId = Id <$> dSearchRes.searchRequest.fromSpecialLocationId
        pure $ SSD.shouldDispatchSync mbSyncCfg req mbFromSpecialLocId
      else pure False
  mbDetected <- case mbRiderConfig of
    Just riderConfig -> fmap (riderConfig,) <$> JMU.measureLatency (pure $! BRPS.detectBetterRoute riderConfig dSearchRes) "betterRoutePoint.detect"
    Nothing -> pure Nothing
  whenJust mbDetected $ \(riderConfig, detected) -> do
    void . withTryCatch "betterRoutePointMarkSuggestion" $ QSearchRequest.updateHasBetterPointSuggestion dSearchRes.searchRequest.id
    fork "betterRoutePointSuggestions" $ do
      withTryCatch "betterRoutePointSuggestions" (priceSuggestions riderConfig detected) >>= \case
        Right () -> pure ()
        Left e -> logError $ "better_route_point: suggestions failed, continuing without them: " <> T.pack (show e)
      BRPC.markAlternatesDispatched dSearchRes.searchRequest.id dSearchRes.searchRequestExpiry
  let dispatch reqV =
        GatewayLookup.dispatchToGateway
          dSearchRes.merchant.id
          BecknDomain.MOBILITY
          "search"
          reqV
          (\url r -> void $ CallBPP.searchV2 url r merchantId)
          (\url mappedAction jsonBody -> void $ CallBPP.callBecknAPIUnsigned mappedAction url jsonBody)
  let hasAlternates = isJust mbDetected
      -- Same trigger as 'mbDpPublishKey': when a shape was detected, ask the BPP to publish
      -- this search's dynamic-pricing inputs so the shadows price on them.
      parentBecknRes = maybe dSearchRes (const $ withDpInputsPublishTag dSearchRes) mbDetected
  if shouldSync
    then do
      becknTaxiReqV2 <- withTimeAPI "rideSearch" "buildBecknSearchReqV2" $ TaxiACL.buildSearchReqV2 parentBecknRes
      logDebug $ "Beckn Taxi Request V2: " <> T.pack (show (encode becknTaxiReqV2))
      fork "search cabs" $ dispatch becknTaxiReqV2
      -- Publishes this search's dynamic-pricing inputs when a suggestion exists, so the
      -- shadow prices on the same congestion instead of its own drop's.
      let mbDpPublishKey = mbDetected $> dSearchRes.searchRequest.id.getId
      inlineResults <- withTimeAPI "rideSearch" "awaitSyncSearch" $ awaitSyncSearchWithTimeout dSearchRes becknTaxiReqV2 mbDpPublishKey
      pure DispatchRes {inlineResults, hasAlternates}
    else do
      fork "search cabs" . withShortRetry $ do
        becknTaxiReqV2 <- TaxiACL.buildSearchReqV2 parentBecknRes
        let generatedJson = encode becknTaxiReqV2
        logDebug $ "Beckn Taxi Request V2: " <> T.pack (show generatedJson)
        dispatch becknTaxiReqV2
      -- Async path: nothing to join on. The shadow's estimates are persisted by its inline
      -- on_search, and /rideSearch/results picks them up via parentSearchRequestId.
      pure DispatchRes {inlineResults = Nothing, hasAlternates}
  where
    priceSuggestions riderConfig detected = do
      shadows <- JMU.measureLatency (BRPS.buildSuggestedSearchRes riderConfig dSearchRes detected) "betterRoutePoint.total"
      forM_ shadows $ \shadowRes ->
        priceSuggestedSearch dSearchRes shadowRes [] >>= \case
          Just _ -> pure ()
          Nothing ->
            logWarning $
              "better_route_point: no fare for shape " <> shadowRes.searchRequest.id.getId
                <> " of parent "
                <> dSearchRes.searchRequest.id.getId

-- | Sends one shadow search to the BPP and reads its answer back as the customer-facing
-- suggestion. 'Nothing' whenever the BPP does not answer with estimates: a suggestion is
-- an extra, so failing to price one is never allowed to fail the thing it sits beside.
priceSuggestedSearch :: DSearch.SearchRes -> DSearch.SearchRes -> [DQuote.SuggestedOption] -> Flow (Maybe DQuote.SuggestedEstimates)
priceSuggestedSearch parentRes suggestedRes alternatives = do
  becknReq <- withTimeAPI "rideSearch" "betterRoutePointBuildBecknReq" $ TaxiACL.buildSearchReqV2 suggestedRes
  eRes <-
    withTryCatch "betterRoutePointSearch:syncSearch" $
      withTimeAPI "rideSearch" "betterRoutePointBppSyncSearch" $
        JMU.measureLatency
          ( CallBPP.searchV2Sync
              parentRes.merchant.driverOfferBaseUrl
              parentRes.merchant.driverOfferMerchantId
              parentRes.merchant.driverOfferApiKey
              True
              -- Priced against the customer's own search's dynamic-pricing inputs, so a
              -- suggestion is never charged congestion that search escaped.
              (Just parentRes.searchRequest.id.getId)
              becknReq
          )
          "betterRoutePoint.bppSyncSearch"
  case eRes of
    Left e -> do
      logWarning $ "better_route_point: sync_search failed for shadow " <> suggestedRes.searchRequest.id.getId <> ": " <> T.pack (show e)
      pure Nothing
    Right onSearchReq ->
      withTryCatch "betterRoutePointSearch:processOnSearch" (withTimeAPI "rideSearch" "betterRoutePointInlineOnSearch" $ JMU.measureLatency (BeckOnSearch.processOnSearchInline onSearchReq) "betterRoutePoint.inlineOnSearch") >>= \case
        Right (Just onSearchResult) ->
          DQuote.mkSuggestedEstimates suggestedRes.searchRequest onSearchResult.estimates alternatives Nothing
        Right Nothing -> pure Nothing
        Left e -> do
          logError $ "better_route_point: inline on_search failed for shadow " <> suggestedRes.searchRequest.id.getId <> ": " <> T.pack (show e)
          pure Nothing

suggestedFare :: (Id Person.Person, Id Merchant.Merchant) -> SuggestedFareReq -> FlowHandler DQuote.SuggestedEstimates
suggestedFare (personId, merchantId) req = withFlowHandlerAPIPersonId personId $ suggestedFare' (personId, merchantId) req

-- | How /rideSearch/ paid for a shape it offered: priced before the search answered, or
-- left to the background pass. All this decides is whether a fare that has not arrived yet
-- is still on its way and worth waiting for.
data OfferedShapePricing = PricedInline | PricedInBackground

suggestedFare' :: (Id Person.Person, Id Merchant.Merchant) -> SuggestedFareReq -> Flow DQuote.SuggestedEstimates
suggestedFare' (personId, merchantId) req = withPersonIdLogTag personId $
  withTimeAPI "suggestedFare" "total" $ do
    when (isNothing req.suggestedPickup && isNothing req.suggestedDrop) $
      throwError (InvalidRequest "A suggested fare needs a moved pickup, a moved drop, or both")
    parent <- QSearchRequest.findById req.parentSearchId >>= fromMaybeM (SearchRequestDoesNotExist req.parentSearchId.getId)
    -- The parent search is the customer's own; nobody else gets to spawn searches off it.
    unless (parent.riderId == personId) $ throwError AccessDenied
    now <- getCurrentTime
    when (parent.validTill < now) $ throwError (InvalidRequest "Search request expired")
    -- Without the context there is no route to trim and no way to know this search ever
    -- had a suggestion, so there is nothing to price.
    ctx <- BRPC.getSuggestedSearchCtx req.parentSearchId >>= fromMaybeM (InvalidRequest "No walk-and-save suggestion is available for this search")
    -- The other shapes stay on offer whichever way this is answered: pricing one is not
    -- choosing it, and the customer should still be able to go back and price another.
    let offeredAlternatives = DQuote.mkSuggestedOption <$> ctx.alternates
        mbChosenPickup = (.gps) <$> req.suggestedPickup
        mbChosenDrop = (.gps) <$> req.suggestedDrop
    -- /rideSearch already sent the provider a search for every shape it offered, so a
    -- request for one of those is answered from that search -- waiting for it while it is
    -- still in flight -- and never by running a second one for the same shape.
    offeredShadowFor ctx mbChosenPickup mbChosenDrop >>= \case
      Just offered -> fareForOfferedShape parent offered offeredAlternatives
      Nothing -> priceFreshShadow ctx parent offeredAlternatives mbChosenPickup mbChosenDrop
  where
    -- The shadow /rideSearch made for this shape, paired with whether its fare was left to
    -- the background pass. An alternate carries its shape in the context and is matched
    -- without touching storage; the shape priced inline does not, so it is read back and
    -- compared -- one lookup, and only when no alternate matched.
    offeredShadowFor ctx mbChosenPickup mbChosenDrop = runMaybeT $
      case BRPS.offeredAlternateFor ctx.alternates mbChosenPickup mbChosenDrop of
        Just alternate -> do
          alternateShadow <- MaybeT $ QSearchRequest.findById alternate.searchId
          pure (alternateShadow, PricedInBackground)
        Nothing -> do
          inlineSearchId <- hoistMaybe ctx.inlineSearchId
          inlineShadow <- MaybeT $ QSearchRequest.findById inlineSearchId
          guard $ BRPS.isShadowForShape mbChosenPickup mbChosenDrop inlineShadow
          pure (inlineShadow, PricedInline)

    fareForOfferedShape parent (offeredShadow, howPriced) offeredAlternatives = do
      shadowEstimates <- case howPriced of
        -- The inline shape was priced before the search answered, so by the time anyone can
        -- ask about it there is nothing left to wait for: it either has a fare or the
        -- provider declined to give it one.
        PricedInline -> QEstimate.findAllBySRId offeredShadow.id
        PricedInBackground -> awaitBackgroundFare parent.id offeredShadow.id
      logInfo $
        "better_route_point: answering suggested fare for parent " <> req.parentSearchId.getId
          <> " from the search already run for this shape, "
          <> offeredShadow.id.getId
      DQuote.mkSuggestedEstimates
        (BRPS.withChosenAddresses ((.address) =<< req.suggestedPickup) ((.address) =<< req.suggestedDrop) offeredShadow)
        shadowEstimates
        offeredAlternatives
        Nothing
        -- The provider was already asked about this exact shape and gave no fare for it.
        -- Asking again is the duplicate search this endpoint is here to stop making, so the
        -- customer is told the same thing a failed pricing has always told them.
        >>= fromMaybeM (InvalidRequest "No fare could be fetched for the suggested pickup or drop")

    -- Waits out the background pass when it has not priced this shape yet. The pass takes a
    -- provider round trip per shape and marks itself dispatched only once it has finished
    -- with all of them, so no estimates and no marker means the fare is still coming, and
    -- waiting for it is the whole job.
    --
    -- Twenty attempts at 250ms is ~5s, the same budget the sync search path allows itself,
    -- and 97% of shadow fares have landed by then (median 1s, 90th percentile 3s, measured
    -- over a day of them). Waiting is bounded rather than unbounded because the customer is
    -- sitting in front of it; what the wait must never become is a second search.
    awaitBackgroundFare parentId shadowId = go (20 :: Int)
      where
        go attemptsLeft = do
          shadowEstimates <- QEstimate.findAllBySRId shadowId
          if not (null shadowEstimates) || attemptsLeft <= 0
            then pure shadowEstimates
            else do
              dispatched <- BRPC.alternatesDispatched parentId
              -- The marker is written after the last alternate has been through the provider,
              -- so re-reading here cannot miss a fare that landed between the two reads.
              if dispatched
                then QEstimate.findAllBySRId shadowId
                else threadDelayMilliSec 250 >> go (attemptsLeft - 1)

    -- A shape of the customer's own -- a marker they dragged somewhere we never offered --
    -- has no search behind it, so this one does reach the provider. It is also the only
    -- branch that spends the search allowance: answering from a search /rideSearch already
    -- ran is not a new search, and should not cost the customer one.
    priceFreshShadow ctx parent offeredAlternatives mbChosenPickup mbChosenDrop = do
      checkSearchRateLimit personId
      merchant <- CQM.findById (cast merchantId) >>= fromMaybeM (MerchantNotFound merchantId.getId)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = parent.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound parent.merchantOperatingCityId.getId)
      parentRes <- BRPC.restoreSearchRes ctx parent merchant
      betterRoute <- BRPS.resolveBetterRoute riderConfig parentRes mbChosenPickup mbChosenDrop
      -- Whatever name the app already has for the point, and no lookup when it has none:
      -- naming costs a reverse-geocode, and select is where that is worth paying, for the
      -- one point the customer actually chose.
      shadowRes <- BRPS.buildShadowSearchRes parentRes betterRoute ((.address) =<< req.suggestedPickup) ((.address) =<< req.suggestedDrop)
      priceSuggestedSearch parentRes shadowRes offeredAlternatives
        >>= fromMaybeM (InvalidRequest "No fare could be fetched for the suggested pickup or drop")

awaitSyncSearchWithTimeout :: DSearch.SearchRes -> BecknSearchAPI.SearchReqV2 -> Maybe Text -> Flow (Maybe DQuote.GetQuotesRes)
awaitSyncSearchWithTimeout dSearchRes becknTaxiReqV2 mbDpPublishKey = do
  let txnId = dSearchRes.searchRequest.id.getId
  awaitable <- awaitableFork "syncSearchDispatch" $ trySyncSearch dSearchRes becknTaxiReqV2 mbDpPublishKey
  L.await (Just syncSearchTimeoutMicros) awaitable >>= \case
    Right r -> pure r
    Left AwaitingTimeout -> do
      logWarning $ "sync_search exceeded timeout for txn " <> txnId <> "; returning legacy /rideSearch response"
      pure Nothing
    Left (ForkedFlowError e) -> do
      logError $ "sync_search fork failed for txn " <> txnId <> ": " <> e
      pure Nothing

trySyncSearch :: DSearch.SearchRes -> BecknSearchAPI.SearchReqV2 -> Maybe Text -> Flow (Maybe DQuote.GetQuotesRes)
trySyncSearch dSearchRes becknTaxiReqV2 mbDpPublishKey = do
  let txnId = dSearchRes.searchRequest.id.getId
      bppUrl = dSearchRes.merchant.driverOfferBaseUrl
      bppMerchantId = dSearchRes.merchant.driverOfferMerchantId
      token = dSearchRes.merchant.driverOfferApiKey
  eRes <- withTryCatch "syncSearchDispatch" $ withTimeAPI "rideSearch" "bppSyncSearch" $ CallBPP.searchV2Sync bppUrl bppMerchantId token False mbDpPublishKey becknTaxiReqV2
  case eRes of
    Right onSearchReq -> do
      logInfo $ "sync_search succeeded for txn " <> txnId <> "; processing inline"
      eProc <- withTryCatch "processOnSearchInline" $ withTimeAPI "rideSearch" "processOnSearchInline" $ BeckOnSearch.processOnSearchInline onSearchReq
      case eProc of
        Right (Just onSearchResult) -> do
          let DOnSearch.OnSearchResult {searchRequest, estimates, quotes, riderConfig, fareBreakupsByEntityId} = onSearchResult
          eQuotes <- withTryCatch "getQuotesInline" $ withTimeAPI "rideSearch" "getQuotesFromInMemory" $ DQuote.getQuotesFromInMemory searchRequest estimates quotes riderConfig fareBreakupsByEntityId
          case eQuotes of
            Right quotesRes -> pure (Just quotesRes)
            Left e -> do
              logError $ "Inline getQuotesFromInMemory failed for txn " <> txnId <> ": " <> T.pack (show e)
              pure Nothing
        Right Nothing -> do
          logInfo $ "Inline OnSearch produced no in-memory result for txn " <> txnId <> "; falling back to poll"
          pure Nothing
        Left e -> do
          logError $ "Inline OnSearch processing failed for txn " <> txnId <> ": " <> T.pack (show e)
          pure Nothing
    Left e -> do
      logWarning $ "sync_search failed for txn " <> txnId <> ": " <> T.pack (show e) <> "; falling back to legacy poll flow"
      pure Nothing

handleBookingCancellation :: Id Merchant.Merchant -> Id Person.Person -> Seconds -> Id SearchRequest.SearchRequest -> DSearch.SearchReq -> Flow ()
handleBookingCancellation merchantId _personId stuckRideAutoCancellationBuffer sReqId req = do
  mbBooking <- QBooking.findByTransactionIdAndStatus sReqId.getId Booking.activeBookingStatus
  case mbBooking of
    Just booking -> do
      let reasonCode = SCR.CancellationReasonCode "multiple search request issue"
          reasonStage = SCR.OnSearch
      let cancelReq =
            DCancel.CancelReq
              { additionalInfo = Nothing,
                reallocate = Just False,
                blockOnCancellationRate = Nothing,
                abortPaytmEdc = Nothing,
                ..
              }
      mRide <- QR.findActiveByRBId booking.id
      whenJust mRide $ \ride -> do
        isCancellingAllowed <- checkIfCancellingAllowed ride
        when (ride.status `elem` [DRide.NEW, DRide.UPCOMING] && isCancellingAllowed) $ do
          dCancelRes <- DCancel.cancel booking mRide cancelReq SBCR.ByUser
          void $ withShortRetry $ CallBPP.cancelV2 merchantId dCancelRes.bppUrl =<< ACL.buildCancelReqV2 dCancelRes cancelReq.reallocate
    _ -> pure ()
  where
    checkIfCancellingAllowed ride =
      case req of
        DSearch.OneWaySearch DSearch.OneWaySearchReq {verifyBeforeCancellingOldBooking} -> do
          let verifyBeforeCancelling = fromMaybe False verifyBeforeCancellingOldBooking -- defaulting to old behaviour when flag is not sent from frontend
          if verifyBeforeCancelling
            then do
              now <- getCurrentTime
              if addUTCTime (fromIntegral stuckRideAutoCancellationBuffer) ride.createdAt < now
                then return True
                else throwError (InvalidRequest "ACTIVE_BOOKING_PRESENT") -- 2 mins buffer
            else do
              return True -- this is the old behaviour, to cancel automatically
        _ -> do
          return True

multimodalSearchHandler :: (Id Person.Person, Id Merchant.Merchant) -> DSearch.SearchReq -> Maybe Bool -> Maybe Version -> Maybe Version -> Maybe Version -> Maybe Text -> Maybe (Id DC.Client) -> Maybe Text -> Maybe Bool -> Maybe Text -> Maybe UTCTime -> Maybe Text -> Maybe Bool -> Maybe [Spec.ServiceTierType] -> Maybe Bool -> Maybe Bool -> FlowHandler MultimodalSearchResp
multimodalSearchHandler (personId, merchantId) req mbInitiateJourney mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbClientId mbDevice mbIsDashboardRequest mbImeiNumber mbDepartureTime mbClientFeatures mbFilterServiceAndJrnyType mbNewServiceTiers mbHasPasses mbEnforceFRFSPass = withFlowHandlerAPIPersonId personId $
  withPersonIdLogTag personId $
    withTimeAPI "multimodalSearch" "total" $ do
      handlerStart <- getCurrentTime
      JMU.measureLatency (checkSearchRateLimit personId) "checkSearchRateLimit"
      userPreferencesPrefetch <- awaitableFork "getMultimodalUserPreferences" $ DMC.getMultimodalUserPreferences (Just personId, merchantId)
      fork "updating person versions" $ updateVersions personId mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice
      imeiUpdate <- forM mbImeiNumber $ \imeiNumber ->
        awaitableFork "updateImeiNumber" $ withTryCatch "updateImeiNumber" (updatePersonImeiIfChanged personId imeiNumber)
      let awaitImeiUpdate = whenJust imeiUpdate $ \imeiUpdateAwaitable -> void (L.await Nothing imeiUpdateAwaitable)
          finishImeiUpdate =
            whenJust imeiUpdate $ \imeiUpdateAwaitable ->
              L.await Nothing imeiUpdateAwaitable >>= \case
                Right (Right ()) -> pure ()
                Right (Left err) -> throwM err
                Left err -> throwError $ InternalError ("updateImeiNumber fork failed: " <> show err)
      let journeysFirst = hasJourneysFirstClientFeature mbClientFeatures
      transitRoutesPrefetchVar <- L.runIO MVar.newEmptyMVar
      let mbOnCityResolved =
            if journeysFirst && not (isPTSearchReq req)
              then Just $ \merchantOperatingCity cityRiderConfig -> do
                prefetchAwaitable <- awaitableFork "prefetchTransitRoutes" $ JMU.measureLatency (prefetchTransitRoutes personId req mbDepartureTime merchantOperatingCity cityRiderConfig userPreferencesPrefetch) "prefetchTransitRoutes"
                L.runIO $ MVar.putMVar transitRoutesPrefetchVar prefetchAwaitable
              else Nothing
      dSearchRes <- withTimeAPI "multimodalSearch" "domainSearch" $ JMU.measureLatency (DSearch.search personId req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbClientId mbDevice (fromMaybe False mbIsDashboardRequest) True Nothing Nothing Nothing mbOnCityResolved) "DSearch.search multimodalSearchHandler"
      mbTransitRoutesPrefetch <- L.runIO $ MVar.tryReadMVar transitRoutesPrefetchVar
      logInfo $ "[MMLatency] preSearchCreated Latency: " <> show (diffUTCTime dSearchRes.searchRequest.createdAt handlerStart) <> " seconds"
      riderConfig <- withTimeAPI "multimodalSearch" "getRiderConfig" $ JMU.measureLatency (getConfig (RiderConfigDimensions {merchantOperatingCityId = dSearchRes.searchRequest.merchantOperatingCityId.getId}) Nothing) "multimodalSearch getRiderConfig" >>= fromMaybeM (RiderConfigNotFound dSearchRes.searchRequest.merchantOperatingCityId.getId)
      let initiateJourney = fromMaybe False mbInitiateJourney
      searchResp <- withTimeAPI "multimodalSearch" "multiModalSearch" $ JMU.measureLatency (multiModalSearch dSearchRes.searchRequest riderConfig initiateJourney False req personId mbDepartureTime mbFilterServiceAndJrnyType mbNewServiceTiers mbHasPasses mbEnforceFRFSPass journeysFirst mbTransitRoutesPrefetch (Just userPreferencesPrefetch) awaitImeiUpdate) "multiModalSearch"
      JMU.measureLatency finishImeiUpdate "finishImeiUpdate"
      pure searchResp

updatePersonImeiIfChanged :: Id Person.Person -> Text -> Flow ()
updatePersonImeiIfChanged personId imeiNumber = do
  imeiNumberHash <- getDbHash imeiNumber
  mbPerson <- JMU.measureLatency (Person.findById personId) "findPersonForImeiCheck"
  let storedImeiNumberHash = (.hash) <$> (mbPerson >>= (.imeiNumber))
  unless (storedImeiNumberHash == Just imeiNumberHash) $
    JMU.measureLatency
      ( do
          encryptedImeiNumber <- encrypt imeiNumber
          Person.updateImeiNumber (Just encryptedImeiNumber) personId
      )
      "updateImeiNumber"

-- | A stop code together with its equivalents (see 'OTPRest.getEquivalentStopCodes'), or the
-- code on its own when there is no integrated BPP config to resolve it against.
resolveStopCodes :: Maybe DIBC.IntegratedBPPConfig -> Maybe Text -> Flow (Maybe [Text])
resolveStopCodes _ Nothing = pure Nothing
resolveStopCodes Nothing (Just stopCode) = pure (Just [stopCode])
resolveStopCodes (Just integratedBPPConfig) (Just stopCode) = Just <$> OTPRest.getEquivalentStopCodes stopCode integratedBPPConfig

multiModalSearch :: SearchRequest.SearchRequest -> DRC.RiderConfig -> Bool -> Bool -> DSearch.SearchReq -> Id Person.Person -> Maybe UTCTime -> Maybe Bool -> Maybe [Spec.ServiceTierType] -> Maybe Bool -> Maybe Bool -> Bool -> Maybe (Awaitable (Either Text (Maybe (MultiModalTypes.MultiModalServiceConfig, MultiModalTypes.GetTransitRoutesReq, Maybe MultiModalTypes.MultiModalResponse)))) -> Maybe (Awaitable (Either Text ApiTypes.MultimodalUserPreferences)) -> Flow () -> Flow MultimodalSearchResp
multiModalSearch searchRequest riderConfig initiateJourney forkInitiateFirstJourney req' personId mbDepartureTime filterServiceAndJrnyType mbNewServiceTiers mbHasPasses mbEnforceFRFSPass journeysFirst mbTransitRoutesPrefetch mbUserPreferencesPrefetch awaitImeiUpdate = withLogTag ("multimodalSearch" <> searchRequest.id.getId) $ do
  now <- getCurrentTime
  userPreferences <- JMU.measureLatency (awaitUserPreferences searchRequest.riderId searchRequest.merchantId mbUserPreferencesPrefetch) "getMultimodalUserPreferences"
  let req = DSearch.extractSearchDetails now req'
      mbUserPreferredServiceTier =
        case req' of
          DSearch.PTSearch DSearch.PublicTransportSearchReq {..} -> userPreferredServiceTier
          _ -> Nothing
      mbOriginStopIntegratedBppConfigId =
        case req' of
          DSearch.PTSearch DSearch.PublicTransportSearchReq {originStopIntegratedBppConfigId} -> originStopIntegratedBppConfigId
          _ -> Nothing
  let merchantOperatingCityId = searchRequest.merchantOperatingCityId
  let vehicleCategory = fromMaybe BecknV2.OnDemand.Enums.BUS searchRequest.vehicleCategory
  let currentLocation = fmap latLongToLocationV2 req.currentLocation
  mbIntegratedBPPConfig <- JMU.measureLatency (SIBC.findMaybeIntegratedBPPConfig Nothing merchantOperatingCityId vehicleCategory (fromMaybe DIBC.MULTIMODAL req.platformType)) "findMaybeIntegratedBPPConfig"
  let mode = castVehicleCategoryToGeneralVehicleType vehicleCategory
  let (isSingleMode, isFirstMileRemoved) =
        case req' of
          DSearch.PTSearch ptSearchData -> (True, fromMaybe False ptSearchData.firstMileRemoved)
          _ -> (False, False)
  let isJourneysFirstSearch = journeysFirst && not isSingleMode
  unless (isJourneysFirstSearch && vehicleCategory /= BecknV2.OnDemand.Enums.SUBWAY) awaitImeiUpdate
  routeLiveInfo <-
    case req' of
      DSearch.PTSearch ptSearchDetails -> do
        case (mbIntegratedBPPConfig, ptSearchDetails.vehicleNumber, ptSearchDetails.routeCode) of
          (Just integratedBPPConfig, Just userPassedVehicleNumber, Just userPassedRouteCode) -> JMU.getLiveRouteInfo integratedBPPConfig userPassedVehicleNumber userPassedRouteCode
          _ -> return Nothing
      _ -> return Nothing
  let result
        | vehicleCategory == BecknV2.OnDemand.Enums.BUS && riderConfig.busScanRouteCalculationEnabledModes == Just True && isJust searchRequest.routeCode && isJust searchRequest.originStopCode && isJust searchRequest.destinationStopCode && isJust routeLiveInfo = do
          JMU.measureLatency (JMU.buildOneWayBusScanRouteDetails (fromJust searchRequest.routeCode) (fromJust searchRequest.originStopCode) (fromJust searchRequest.destinationStopCode) mbIntegratedBPPConfig >>= (\x -> return (x, []))) "buildOneWayBusScanRouteDetails" -- TODO: make this syntax better in coming future if you get time and 🔥 CAUTION 🔥 never let this fromJust be there without its prechecked condition in any case.
        | mode `elem` (fromMaybe [] riderConfig.domainRouteCalculationEnabledModes) = do
          case vehicleCategory of
            -- preliminaryLeg for bus is to be Nothing only when firstMileRemoved is True
            BecknV2.OnDemand.Enums.BUS -> JMU.measureLatency (JMU.buildSingleModeDirectRoutes (if isFirstMileRemoved then (\_ _ -> pure Nothing) else getPreliminaryLeg now currentLocation searchRequest.fromLocation.address.area) searchRequest.routeCode searchRequest.originStopCode searchRequest.destinationStopCode mbIntegratedBPPConfig searchRequest.merchantId searchRequest.merchantOperatingCityId vehicleCategory mode False >>= (\x -> return (x, []))) "buildSingleModeDirectRoutes"
            -- enableMetroFrfsSearch gates interchange planning through the metro hopper index.
            BecknV2.OnDemand.Enums.METRO -> JMU.measureLatency (JMU.buildSingleModeDirectRoutes (getPreliminaryLeg now currentLocation searchRequest.fromLocation.address.area) searchRequest.routeCode searchRequest.originStopCode searchRequest.destinationStopCode mbIntegratedBPPConfig searchRequest.merchantId searchRequest.merchantOperatingCityId vehicleCategory mode (riderConfig.enableMetroFrfsSearch == Just True) >>= (\x -> return (x, []))) "buildSingleModeDirectRoutes"
            BecknV2.OnDemand.Enums.SUBWAY -> JMU.measureLatency (JMU.buildTrainAllViaRoutes (getPreliminaryLeg now currentLocation searchRequest.fromLocation.address.area) searchRequest.originStopCode searchRequest.destinationStopCode mbIntegratedBPPConfig searchRequest.merchantId searchRequest.merchantOperatingCityId vehicleCategory mode False personId searchRequest.id.getId blacklistedServiceTiers blacklistedFareQuoteTypes) "buildTrainAllViaRoutes"
            _ -> return ([], [])
        | otherwise = return ([], [])
  (directSingleModeRoutes, viaRouteDetails) <- result
  (singleModeWarningType, otpResponse) <- do
    if not (null directSingleModeRoutes)
      then do
        return $
          ( Nothing,
            MInterface.MultiModalResponse
              { routes = directSingleModeRoutes
              }
          )
      else do
        let sortingType = fromMaybe DMP.FASTEST userPreferences.journeyOptionsSortingType
        destination <- extractDest searchRequest.toLocation
        mbOriginIBC <-
          case mbOriginStopIntegratedBppConfigId of
            Just _ -> SIBC.findMaybeIntegratedBPPConfig mbOriginStopIntegratedBppConfigId merchantOperatingCityId vehicleCategory (fromMaybe DIBC.MULTIMODAL req.platformType)
            Nothing -> pure mbIntegratedBPPConfig
        -- Get stop information if integrated BPP config is available
        fromStopInfo <- case (mbOriginIBC, searchRequest.originStopCode) of
          (Just integratedBPPConfig, Just originStopCode) ->
            OTPRest.getStationByGtfsIdAndStopCode originStopCode integratedBPPConfig
          _ ->
            return Nothing

        let searchReqLoc :: LatLngV2 =
              LatLngV2
                { latitude = searchRequest.fromLocation.lat,
                  longitude = searchRequest.fromLocation.lon
                }

        -- Determine the from location based on request type and stop info
        let fromLocation :: LatLngV2 = case (req', fromStopInfo) of
              (DSearch.PTSearch _, Just stopInfo) ->
                case (stopInfo.lat, stopInfo.lon) of
                  (Just lat, Just lon) ->
                    LatLngV2
                      { latitude = lat,
                        longitude = lon
                      }
                  _ -> searchReqLoc
              _ -> searchReqLoc

        let transitRoutesReq = mkMultimodalTransitRoutesReq riderConfig sortingType isSingleMode mbDepartureTime fromLocation (LatLngV2 {latitude = destination.lat, longitude = destination.lon})
        transitServiceReq <- JMU.measureLatency (TMultiModal.getTransitServiceReq searchRequest.merchantId merchantOperatingCityId) "getTransitServiceReq"
        mbPrefetchedTransitRoutes <- takePrefetchedTransitRoutes transitServiceReq transitRoutesReq
        otpResponse' <- case mbPrefetchedTransitRoutes of
          Just prefetchedTransitRoutes -> fromMaybeM (InternalError "routes dont exist") prefetchedTransitRoutes
          Nothing -> JMU.measureLatency (MultiModal.getTransitRoutes (Just searchRequest.id.getId) (Just merchantOperatingCityId.getId) transitServiceReq transitRoutesReq >>= fromMaybeM (InternalError "routes dont exist")) "getTransitRoutes"
        let otpResponse'' = MInterface.MultiModalResponse (map mkRouteDetailsForWalkLegs otpResponse'.routes)
        -- Add default auto leg if no routes are found
        if null otpResponse''.routes
          then do
            case searchRequest.toLocation of
              Just toLocation -> do
                let toLocationV2 = LocationV2 {latLng = LatLngV2 {latitude = toLocation.lat, longitude = toLocation.lon}}
                let distance = fromMaybe (Distance 0 Meter) searchRequest.distance
                let duration = fromMaybe (Seconds 0) searchRequest.estimatedRideDuration
                (autoLeg, startTime, endTime) <- mkAutoOrWalkLeg now Nothing toLocationV2 MultiModalTypes.Unspecified distance duration searchRequest.fromLocation.address.area (searchRequest.toLocation >>= ((.area) . (.address)))
                let autoMultiModalResponse = mkMultimodalResponse autoLeg startTime endTime
                return (Just NoPublicTransportRoutes, autoMultiModalResponse)
              Nothing -> return (Nothing, otpResponse'')
          else do
            (finalRoutes, warningType) <- case req' of
              DSearch.PTSearch ptSearchReq -> do
                -- OTP names the platform a vehicle calls at, so a requested station is matched
                -- through its platforms. Without a BPP config there is nothing to resolve
                -- against, so the codes are used as they arrive, exactly as before.
                mbOriginStopCodes <- resolveStopCodes mbIntegratedBPPConfig searchRequest.originStopCode
                mbDestinationStopCodes <- resolveStopCodes mbIntegratedBPPConfig searchRequest.destinationStopCode
                let mbBestOneWayRoute = JMU.getBestOneWayRoute (castVehicleCategoryToGeneralVehicleType vehicleCategory) otpResponse''.routes mbOriginStopCodes mbDestinationStopCodes
                case mbBestOneWayRoute of
                  Just bestOneWayRoute -> do
                    mbPreliminaryLeg <-
                      if ((listToMaybe bestOneWayRoute.legs) <&> (.mode)) == Just MultiModalTypes.Walk
                        then return Nothing
                        else -- preliminaryLeg for bus is to be Nothing only when firstMileRemoved is True
                        case ptSearchReq.vehicleCategory of
                          Just Enums.BUS | isFirstMileRemoved -> pure Nothing
                          _ -> join <$> mapM (getPreliminaryLeg now currentLocation searchRequest.fromLocation.address.area ((listToMaybe bestOneWayRoute.legs) >>= (.toStopDetails) >>= (.name))) ((listToMaybe bestOneWayRoute.legs) <&> (.startLocation))
                    let updatedBestOneWayRoute =
                          case mbPreliminaryLeg of
                            Just leg -> bestOneWayRoute {MultiModalTypes.legs = [leg] ++ bestOneWayRoute.legs}
                            Nothing -> bestOneWayRoute
                    return ([updatedBestOneWayRoute], Nothing)
                  Nothing -> return (otpResponse''.routes, Just NoSingleModeRoutes)
              _ -> return (otpResponse''.routes, Nothing)
            filteredRoutes <- JMU.measureLatency (JM.filterTransitRoutes riderConfig finalRoutes) "filterTransitRoutes"
            return (warningType, MInterface.MultiModalResponse {routes = filteredRoutes})
  when (length viaRouteDetails > 1 && isJust mbIntegratedBPPConfig) $ do
    fork "Process rest of single mode routes" $ processSingleModeRoutes isSingleMode mbUserPreferredServiceTier userPreferences mbIntegratedBPPConfig (getPreliminaryLeg now currentLocation searchRequest.fromLocation.address.area) routeLiveInfo viaRouteDetails

  let (indexedRoutesToProcess, showMultimodalWarningForFirstJourney) = getIndexedRoutesAndWarning userPreferences otpResponse

  if isJourneysFirstSearch
    then do
      let hasSubwayRoute = any (\(_, route') -> any (\leg -> leg.mode == MultiModalTypes.Subway) route'.legs) indexedRoutesToProcess
      crisSdkTokenAwaitable <-
        awaitableFork "getCrisSdkToken" $
          withTryCatch "getCrisSdkToken" $ do
            when hasSubwayRoute awaitImeiUpdate
            JMU.measureLatency (getCrisSdkToken merchantOperatingCityId indexedRoutesToProcess) "getCrisSdkToken"
      let awaitCrisSdkToken =
            L.await Nothing crisSdkTokenAwaitable >>= \case
              Right (Right mbCrisSdkToken) -> pure mbCrisSdkToken
              Right (Left err) -> throwM err
              Left err -> throwError $ InternalError ("getCrisSdkToken fork failed: " <> show err)
      JMU.measureLatency (journeysFirstSearch isSingleMode mbUserPreferredServiceTier singleModeWarningType userPreferences otpResponse.routes indexedRoutesToProcess showMultimodalWarningForFirstJourney awaitCrisSdkToken routeLiveInfo viaRouteDetails) "journeysFirstSearch"
    else do
      mbCrisSdkToken <- JMU.measureLatency (getCrisSdkToken merchantOperatingCityId indexedRoutesToProcess) "getCrisSdkToken"
      JMU.measureLatency (multimodalIntiateHelper isSingleMode mbUserPreferredServiceTier singleModeWarningType otpResponse userPreferences indexedRoutesToProcess showMultimodalWarningForFirstJourney mbCrisSdkToken True (length viaRouteDetails < 2) routeLiveInfo viaRouteDetails) "multimodalIntiateHelper"
  where
    processSingleModeRoutes isSingleMode mbPreferredTier userPreferences mbIntegratedBPPConfig preliminaryLeg routeLiveInfo viaRouteDetails = do
      -- Dropping the first element since it was already processed in the initial call to buildTrainAllViaRoutes.
      let restOfViaPoints = drop 1 viaRouteDetails
      (restOfRoutes, _) <- JMU.measureLatency (JMU.getSubwayValidRoutes restOfViaPoints preliminaryLeg (fromJust mbIntegratedBPPConfig) searchRequest.merchantId searchRequest.merchantOperatingCityId (fromMaybe BecknV2.OnDemand.Enums.BUS searchRequest.vehicleCategory) (castVehicleCategoryToGeneralVehicleType (fromMaybe BecknV2.OnDemand.Enums.BUS searchRequest.vehicleCategory)) True) "getSubwayValidRoutes"
      if null restOfRoutes
        then
          getAllRoutesLoadedKey searchRequest.id.getId >>= \case
            True -> QSearchRequest.updateAllJourneysLoaded (Just True) searchRequest.id
            False -> cacheAllRoutesLoadedKey searchRequest.id.getId True
        else do
          let multimodalResponse = MInterface.MultiModalResponse {routes = restOfRoutes}
              (indexedRoutesToProcess, showMultimodalWarningForFirstJourney) = getIndexedRoutesAndWarning userPreferences multimodalResponse
          void $ multimodalIntiateHelper isSingleMode mbPreferredTier Nothing multimodalResponse userPreferences indexedRoutesToProcess showMultimodalWarningForFirstJourney Nothing False True routeLiveInfo viaRouteDetails

    multimodalIntiateHelper isSingleMode mbPreferredTier singleModeWarningType otpResponse' userPreferences indexedRoutesToProcess showMultimodalWarningForFirstJourney mbCrisSdkToken isFirstJourneyReq allJourneysLoaded routeLiveInfo viaRouteDetails = do
      routeAwaitables <- forkRouteBuilds False maxConcurrentRouteBuilds isSingleMode mbPreferredTier indexedRoutesToProcess userPreferences routeLiveInfo
      mbFirstJourneyWithLegs <- JMU.measureLatency (awaitFirstJourney routeAwaitables) "Multimodal Init Time"
      JMU.measureLatency (QSearchRequest.updateHasMultimodalSearch (Just True) searchRequest.id) "updateHasMultimodalSearch"
      firstDone <- getCurrentTime
      logInfo $ "[MMLatency] firstJourney ready offsetFromSearchCreated=" <> show (diffUTCTime firstDone searchRequest.createdAt) <> " found=" <> show (isJust mbFirstJourneyWithLegs)
      mbInitiateAwaitable <-
        case mbFirstJourneyWithLegs of
          Just (firstJourney, firstJourneyLegs)
            | initiateJourney && isFirstJourneyReq ->
              if forkInitiateFirstJourney
                then do
                  fork "Initiate first the route" $
                    void $ JMU.measureLatency (DMC.postMultimodalInitiateSimpl firstJourneyLegs firstJourney blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass) "forkedInitiateFirstJourney"
                  return Nothing
                else Just <$> awaitableFork "DMC.postMultimodalInitiateSimpl" (withTryCatch "DMC.postMultimodalInitiateSimpl" (JMU.measureLatency (DMC.postMultimodalInitiateSimpl firstJourneyLegs firstJourney blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass) "DMC.postMultimodalInitiateSimpl"))
          _ -> return Nothing
      nonPreferredRouteAwaitables <-
        if initiateJourney && isFirstJourneyReq && isJust mbFirstJourneyWithLegs
          then forkRouteBuilds False maxConcurrentRouteBuilds isSingleMode mbPreferredTier [(index, otpRoute) | (index, otpRoute) <- zip [0 ..] otpResponse'.routes, index `notElem` map fst indexedRoutesToProcess] userPreferences routeLiveInfo
          else pure []
      routeResults <- awaitRoutes (if isFirstJourneyReq then Just (addUTCTime allJourneysWaitBudget searchRequest.createdAt) else Nothing) routeAwaitables
      let builtJourneys = catMaybes (catMaybes routeResults)
          pendingRoutes = [aw | (aw, Nothing) <- zip routeAwaitables routeResults] <> nonPreferredRouteAwaitables
      if null pendingRoutes
        then markAllRoutesProcessed allJourneysLoaded
        else fork "Process remaining routes" $ do
          mapM_ (L.await Nothing) pendingRoutes
          markAllRoutesProcessed allJourneysLoaded
      routesAwaited <- getCurrentTime
      logInfo $ "[MMLatency] routes awaited offsetFromSearchCreated=" <> show (diffUTCTime routesAwaited searchRequest.createdAt) <> " built=" <> show (length builtJourneys) <> " pending=" <> show (length pendingRoutes)
      let mbFirstJourney = if isFirstJourneyReq then uncurry (DQuote.mkJourneyData Nothing []) <$> mbFirstJourneyWithLegs else Nothing
      let journeys = if isFirstJourneyReq then Just (firstJourneyAtHead mbFirstJourney (sortOn (.relevanceScore) (map (uncurry (DQuote.mkJourneyData Nothing [])) builtJourneys))) else Nothing
      firstJourneyInfo <-
        forM mbInitiateAwaitable $ \initiateAwaitable ->
          L.await Nothing initiateAwaitable >>= \case
            Right (Right initiateRes) -> pure initiateRes
            Right (Left err) -> throwM err
            Left err -> throwError $ InternalError ("postMultimodalInitiateSimpl fork failed: " <> show err)
      return $
        MultimodalSearchResp
          { searchId = searchRequest.id,
            crisSdkToken = mbCrisSdkToken,
            searchExpiry = searchRequest.validTill,
            journeys = fromMaybe [] journeys,
            firstJourney = mbFirstJourney,
            firstJourneyInfo = firstJourneyInfo,
            showMultimodalWarning = isJust singleModeWarningType || showMultimodalWarningForFirstJourney,
            viaRoutes = viaRouteDetails,
            multimodalWarning =
              if isJust singleModeWarningType
                then singleModeWarningType
                else
                  if showMultimodalWarningForFirstJourney
                    then Just NoUserPreferredFirstJourney
                    else Nothing
          }
    takePrefetchedTransitRoutes :: MultiModalTypes.MultiModalServiceConfig -> MultiModalTypes.GetTransitRoutesReq -> Flow (Maybe (Maybe MultiModalTypes.MultiModalResponse))
    takePrefetchedTransitRoutes transitServiceReq transitRoutesReq =
      case mbTransitRoutesPrefetch of
        Nothing -> pure Nothing
        Just prefetchAwaitable ->
          JMU.measureLatency (L.await Nothing prefetchAwaitable) "awaitPrefetchedTransitRoutes" >>= \case
            Right (Just (prefetchedServiceReq, prefetchedRoutesReq, prefetchedRoutes))
              | encode prefetchedServiceReq == encode transitServiceReq && encode prefetchedRoutesReq == encode transitRoutesReq -> do
                logInfo "journeysFirst transit routes prefetch used"
                pure (Just prefetchedRoutes)
            Right _ -> do
              logInfo "journeysFirst transit routes prefetch not usable"
              pure Nothing
            Left err -> do
              logError $ "journeysFirst transit routes prefetch failed: " <> show err
              pure Nothing
    journeysFirstSearch isSingleMode mbPreferredTier singleModeWarningType userPreferences otpRoutes indexedRoutesToProcess showMultimodalWarningForFirstJourney awaitCrisSdkToken routeLiveInfo viaRouteDetails = do
      hasMultimodalSearchAwaitable <- awaitableFork "updateHasMultimodalSearch" $ JMU.measureLatency (QSearchRequest.updateHasMultimodalSearch (Just True) searchRequest.id) "updateHasMultimodalSearch"
      (mbFirstJourneyWithLegs, otherRouteAwaitables) <- JMU.measureLatency (buildFirstJourneyThenOthers isSingleMode mbPreferredTier userPreferences routeLiveInfo otpRoutes indexedRoutesToProcess) "journeysFirst buildFirstJourney"
      firstJourneyRouteInfo <-
        forM mbFirstJourneyWithLegs $ \(_, firstJourneyLegs) ->
          awaitableFork "journeysFirst legsRouteInfo" $ JMU.measureLatency (JM.getJourneyLegsRouteInfo firstJourneyLegs) "journeysFirst legsRouteInfo"
      L.await Nothing hasMultimodalSearchAwaitable >>= \case
        Right () -> pure ()
        Left err -> throwError $ InternalError ("updateHasMultimodalSearch failed: " <> show err)
      mbCrisSdkToken <- JMU.measureLatency awaitCrisSdkToken "journeysFirst awaitCrisSdkToken"
      mbFirstJourneyData <- case mbFirstJourneyWithLegs of
        Nothing -> do
          QSearchRequest.updateAllJourneysLoaded (Just True) searchRequest.id
          pure Nothing
        Just (firstJourney, firstJourneyLegs) -> do
          JM.setJourneysFirstFareState searchRequest.id firstJourney.id (JMTypes.JourneyFareState JMTypes.FARE_PENDING True [])
          fork "journeysFirst pricing" $ priceJourneysFirstJourneys firstJourney otherRouteAwaitables
          legsRouteInfo <- case firstJourneyRouteInfo of
            Just routeInfoAwaitable ->
              L.await Nothing routeInfoAwaitable >>= \case
                Right routeInfo -> pure routeInfo
                Left err -> throwError $ InternalError ("journeysFirst legsRouteInfo failed: " <> show err)
            Nothing -> JM.getJourneyLegsRouteInfo firstJourneyLegs
          pure $ Just (DQuote.mkJourneyData (Just legsRouteInfo) [] firstJourney firstJourneyLegs)
      firstJourneyReady <- getCurrentTime
      logInfo $ "[MMLatency] journeysFirst first journey ready offsetFromSearchCreated=" <> show (diffUTCTime firstJourneyReady searchRequest.createdAt) <> " found=" <> show (isJust mbFirstJourneyData) <> " otherRoutes=" <> show (length otherRouteAwaitables)
      return $
        MultimodalSearchResp
          { searchId = searchRequest.id,
            crisSdkToken = mbCrisSdkToken,
            searchExpiry = searchRequest.validTill,
            journeys = maybeToList mbFirstJourneyData,
            firstJourney = mbFirstJourneyData,
            firstJourneyInfo = Nothing,
            showMultimodalWarning = isJust singleModeWarningType || showMultimodalWarningForFirstJourney,
            viaRoutes = viaRouteDetails,
            multimodalWarning =
              if isJust singleModeWarningType
                then singleModeWarningType
                else
                  if showMultimodalWarningForFirstJourney
                    then Just NoUserPreferredFirstJourney
                    else Nothing
          }
    buildFirstJourneyThenOthers :: Bool -> Maybe Spec.ServiceTierType -> ApiTypes.MultimodalUserPreferences -> Maybe JMU.VehicleLiveRouteInfo -> [MultiModalTypes.MultiModalRoute] -> [(Int, MultiModalTypes.MultiModalRoute)] -> Flow (Maybe (Journey.Journey, [DJourneyLeg.JourneyLeg]), [Awaitable (Either Text (Maybe (Journey.Journey, [DJourneyLeg.JourneyLeg])))])
    buildFirstJourneyThenOthers isSingleMode mbPreferredTier userPreferences routeLiveInfo otpRoutes preferredRoutes = buildFrom preferredRoutes
      where
        buildFrom [] = pure (Nothing, [])
        buildFrom ((rank, route') : restRoutes) =
          withTryCatch "processRoute" (processRoute True rank isSingleMode mbPreferredTier route' userPreferences routeLiveInfo searchRequest.busLocationData) >>= \case
            Right (Just firstJourneyWithLegs) -> do
              JM.setJourneysFirstRoutesPending searchRequest.id
              let otherRoutes = [(index, otherRoute) | (index, otherRoute) <- if initiateJourney then zip [0 ..] otpRoutes else preferredRoutes, index /= rank]
              otherRouteAwaitables <- forkRouteBuilds True maxConcurrentJourneysFirstRouteBuilds isSingleMode mbPreferredTier otherRoutes userPreferences routeLiveInfo
              pure (Just firstJourneyWithLegs, otherRouteAwaitables)
            Right Nothing -> buildFrom restRoutes
            Left err -> do
              logError $ "multimodal processRoute failed: " <> show err
              buildFrom restRoutes
    priceJourneysFirstJourneys :: Journey.Journey -> [Awaitable (Either Text (Maybe (Journey.Journey, [DJourneyLeg.JourneyLeg])))] -> Flow ()
    priceJourneysFirstJourneys firstBuiltJourney otherRouteAwaitables = do
      firstJourneyHandled <- withTryCatch "journeysFirst firstJourney" $ do
        JMU.measureLatency awaitImeiUpdate "journeysFirst awaitImeiUpdate"
        firstPriced <- withTryCatch "journeysFirst priceFirstJourney" (JMU.measureLatency (JM.priceJourneysFirstJourney searchRequest.id firstBuiltJourney.id) "journeysFirst priceFirstJourney")
        case firstPriced of
          Left err -> logError $ "journeysFirst first journey pricing failed: " <> show err
          Right () -> pure ()
        when initiateJourney $ do
          firstJourneyInitiated <-
            awaitableFork "journeysFirst initiate first journey" $
              void $ JMU.measureLatency (DMC.initiateJourneyById (Just searchRequest.riderId) firstBuiltJourney.id mbEnforceFRFSPass filterServiceAndJrnyType mbHasPasses mbNewServiceTiers) "journeysFirst initiateFirstJourney"
          L.await (Just journeysFirstOtherPricingWait) firstJourneyInitiated >>= \case
            Right () -> pure ()
            Left err -> logWarning $ "journeysFirst first journey initiate not finished before pricing the other journeys: " <> show err
      case firstJourneyHandled of
        Left err -> logError $ "journeysFirst first journey handling failed: " <> show err
        Right () -> pure ()
      otherBuiltJourneys <-
        fmap catMaybes $
          forM otherRouteAwaitables $ \routeAwaitable ->
            L.await Nothing routeAwaitable >>= \case
              Right mbJourneyWithLegs -> pure (fst <$> mbJourneyWithLegs)
              Left err -> do
                logError $ "multimodal processRoute failed: " <> show err
                pure Nothing
      JM.completeJourneysFirstRoutes searchRequest.id
      pricingSlots <- L.runIO $ newQSem maxConcurrentJourneyPricing
      forM_ otherBuiltJourneys $ \builtJourney ->
        fork "journeysFirst priceJourney" $ do
          L.runIO $ waitQSem pricingSlots
          priced <- withTryCatch "journeysFirst priceJourney" (JMU.measureLatency (JM.priceJourneysFirstJourney searchRequest.id builtJourney.id) "journeysFirst priceJourney")
          L.runIO $ signalQSem pricingSlots
          either throwM pure priced
    forkRouteBuilds :: Bool -> Int -> Bool -> Maybe Spec.ServiceTierType -> [(Int, MultiModalTypes.MultiModalRoute)] -> ApiTypes.MultimodalUserPreferences -> Maybe JMU.VehicleLiveRouteInfo -> Flow [Awaitable (Either Text (Maybe (Journey.Journey, [DJourneyLeg.JourneyLeg])))]
    forkRouteBuilds deferFares maxConcurrentBuilds isSingleMode mbPreferredTier indexedRoutes userPreferences routeLiveInfo = do
      routeSlots <- L.runIO $ newQSem maxConcurrentBuilds
      forM indexedRoutes $ \(rank, route') ->
        awaitableFork "processRoute" $ do
          L.runIO $ waitQSem routeSlots
          result <- withTryCatch "processRoute" (processRoute deferFares rank isSingleMode mbPreferredTier route' userPreferences routeLiveInfo searchRequest.busLocationData)
          L.runIO $ signalQSem routeSlots
          either throwM pure result

    awaitFirstJourney :: [Awaitable (Either Text (Maybe (Journey.Journey, [DJourneyLeg.JourneyLeg])))] -> Flow (Maybe (Journey.Journey, [DJourneyLeg.JourneyLeg]))
    awaitFirstJourney [] = return Nothing
    awaitFirstJourney (routeAwaitable : rest) =
      L.await Nothing routeAwaitable >>= \case
        Right (Just journeyWithLegs) -> return (Just journeyWithLegs)
        Right Nothing -> awaitFirstJourney rest
        Left err -> do
          logError $ "multimodal processRoute failed: " <> show err
          awaitFirstJourney rest
    awaitRoutes :: Maybe UTCTime -> [Awaitable (Either Text (Maybe (Journey.Journey, [DJourneyLeg.JourneyLeg])))] -> Flow [Maybe (Maybe (Journey.Journey, [DJourneyLeg.JourneyLeg]))]
    awaitRoutes mbDeadline =
      mapM $ \routeAwaitable -> do
        mbTimeout <- forM mbDeadline $ \deadline -> do
          now' <- getCurrentTime
          let remainingMicros = max 0 (floor (realToFrac (diffUTCTime deadline now') * (1000000 :: Double)) :: Int)
          return $ ET.Microseconds (fromIntegral remainingMicros)
        L.await mbTimeout routeAwaitable >>= \case
          Right result -> return (Just result)
          Left AwaitingTimeout -> return Nothing
          Left (ForkedFlowError _) -> return (Just Nothing)
    markAllRoutesProcessed :: Bool -> Flow ()
    markAllRoutesProcessed allJourneysLoaded = do
      allRoutesLoaded <- getAllRoutesLoadedKey searchRequest.id.getId
      when (allJourneysLoaded || allRoutesLoaded) $ QSearchRequest.updateAllJourneysLoaded (Just True) searchRequest.id
      cacheAllRoutesLoadedKey searchRequest.id.getId True
    processRoute :: Bool -> Int -> Bool -> Maybe Spec.ServiceTierType -> MultiModalTypes.MultiModalRoute -> ApiTypes.MultimodalUserPreferences -> Maybe JMU.VehicleLiveRouteInfo -> [RL.BusLocation] -> Flow (Maybe (Journey.Journey, [DJourneyLeg.JourneyLeg]))
    processRoute deferFares rank isSingleMode mbPreferredTier r userPreferences routeLiveInfo busLocationData = do
      updatedRoute <- JMU.measureLatency (updateRouteWithLegDurations r) "updateRouteWithLegDurations"
      let initReq =
            JMTypes.JourneyInitData
              { parentSearchId = searchRequest.id,
                merchantId = searchRequest.merchantId,
                merchantOperatingCityId = searchRequest.merchantOperatingCityId,
                personId = searchRequest.riderId,
                legs = updatedRoute.legs,
                routeLiveInfo = routeLiveInfo,
                estimatedDistance = updatedRoute.distance,
                estimatedDuration = updatedRoute.duration,
                startTime = updatedRoute.startTime,
                endTime = updatedRoute.endTime,
                isSingleMode,
                maximumWalkDistance = riderConfig.maximumWalkDistance,
                relevanceScore = updatedRoute.relevanceScore,
                busLocationData,
                userPreferredServiceTier = mbPreferredTier
              }
      mbJourneyWithLegs <- JMU.measureLatency (JM.init searchRequest riderConfig initReq userPreferences blacklistedServiceTiers blacklistedFareQuoteTypes deferFares) ("processRoute rank=" <> show rank <> " modes=" <> show (map (.mode) updatedRoute.legs))
      logInfo $ "processRoute rank=" <> show rank <> " outcome=" <> (if isJust mbJourneyWithLegs then "built" else "dropped")
      return mbJourneyWithLegs

    updateRouteWithLegDurations :: MultiModalTypes.MultiModalRoute -> Flow MultiModalTypes.MultiModalRoute
    updateRouteWithLegDurations route_ = do
      updatedLegs <- mapConcurrentlyInChunks (length route_.legs) "updateRouteWithLegDurations" calculateLegProportionalDuration route_.legs
      let totalDuration = sum (map (.duration) updatedLegs)
          -- Update endTime based on the new duration
          updatedEndTime =
            route_.startTime >>= \startTime ->
              Just $ addUTCTime (secondsToNominalDiffTime totalDuration) startTime
          route' = route_ {duration = totalDuration, legs = updatedLegs, endTime = updatedEndTime} :: MultiModalTypes.MultiModalRoute
      return route'

    straightLineDistance leg = highPrecMetersToMeters $ distanceBetweenInMeters (LatLong leg.startLocation.latLng.latitude leg.startLocation.latLng.longitude) (LatLong leg.endLocation.latLng.latitude leg.endLocation.latLng.longitude)

    -- Calculate proportional duration only for Walk and Unspecified legs
    calculateLegProportionalDuration :: MultiModalTypes.MultiModalLeg -> Flow MultiModalTypes.MultiModalLeg
    calculateLegProportionalDuration leg = do
      let totalEstimatedDuration = fromMaybe (Seconds 0) searchRequest.estimatedRideDuration
          totalEstimatedDistance = fromMaybe (Distance 0 Meter) searchRequest.distance
      case leg.mode of
        MultiModalTypes.Walk ->
          if straightLineDistance leg > riderConfig.maximumWalkDistance
            then do
              -- Call OSRM for taxi/auto (car) distance/duration, fallback to proportional duration if it fails
              res <-
                JMU.measureLatency
                  ( withTryCatch "getMultimodalWalkDistance:calculateLegProportionalDuration" $
                      Maps.getMultimodalWalkDistance searchRequest.merchantId searchRequest.merchantOperatingCityId (Just searchRequest.id.getId) $
                        Maps.GetDistanceReq
                          { origin = Maps.LatLong {lat = leg.startLocation.latLng.latitude, lon = leg.startLocation.latLng.longitude},
                            destination = Maps.LatLong {lat = leg.endLocation.latLng.latitude, lon = leg.endLocation.latLng.longitude},
                            travelMode = Just Maps.CAR,
                            sourceDestinationMapping = Nothing,
                            distanceUnit = Meter
                          }
                  )
                  "getMultimodalWalkDistance calculateLegProportionalDuration"
              case res of
                Right distResp -> do
                  let newDistance = if distResp.distance > 0 then convertMetersToDistance Meter distResp.distance else leg.distance
                      updatedDurationLeg = updateDuration totalEstimatedDuration totalEstimatedDistance leg {MultiModalLeg.distance = newDistance}
                  return updatedDurationLeg {MultiModalLeg.duration = updatedDurationLeg.duration}
                Left err -> do
                  logError $ "OSRM/Maps.getMultimodalWalkDistance failed: " <> show err <> ", falling back to proportional duration and distance" <> "latlong: " <> show (leg.startLocation.latLng.latitude, leg.startLocation.latLng.longitude) <> " " <> show (leg.endLocation.latLng.latitude, leg.endLocation.latLng.longitude)
                  return $ updateDuration totalEstimatedDuration totalEstimatedDistance leg
            else return leg{MultiModalLeg.duration = JM.calculateWalkDuration leg.distance}
        MultiModalTypes.Unspecified -> return $ updateDuration totalEstimatedDuration totalEstimatedDistance leg
        _ -> return leg -- Skip other modes
      where
        updateDuration :: Seconds -> Distance -> MultiModalTypes.MultiModalLeg -> MultiModalTypes.MultiModalLeg
        updateDuration totalEstimatedDuration totalEstimatedDistance leg' =
          let legDistance = leg.distance
              proportionalDuration =
                if totalEstimatedDistance > Distance 0 Meter
                  then
                    let totalSecs = fromIntegral totalEstimatedDuration.getSeconds :: Double
                        legMeters = fromIntegral (distanceToMeters legDistance) :: Double
                        totalMeters = fromIntegral (distanceToMeters totalEstimatedDistance) :: Double
                        propSecs = if totalMeters > 0 then totalSecs * legMeters / totalMeters else 0
                     in Seconds $ round propSecs
                  else leg.duration

              updateTimingWithBuffer mbFromTime mbToArrival mbToDeparture =
                case (mbFromTime, mbToArrival, mbToDeparture) of
                  (Just fromTime, Just arrival, Just departure) ->
                    let newToArrival = Just $ addUTCTime (secondsToNominalDiffTime proportionalDuration) fromTime
                        originalBuffer = abs (diffUTCTime departure arrival)
                        newToDeparture = Just $ addUTCTime originalBuffer (fromJust newToArrival)
                     in (newToArrival, newToDeparture)
                  _ -> (mbToArrival, mbToDeparture)

              updatedRouteDetails = map updateRouteDetailTiming leg.routeDetails
              updateRouteDetailTiming :: MultiModalTypes.MultiModalRouteDetails -> MultiModalTypes.MultiModalRouteDetails
              updateRouteDetailTiming routeDetail =
                let (newToArrival, newToDeparture) =
                      updateTimingWithBuffer
                        routeDetail.fromDepartureTime
                        routeDetail.toArrivalTime
                        routeDetail.toDepartureTime
                 in routeDetail
                      { MultiModalRouteDetails.toArrivalTime = newToArrival,
                        MultiModalRouteDetails.toDepartureTime = newToDeparture
                      }

              -- Update leg timing
              (newLegToArrival, newLegToDeparture) = updateTimingWithBuffer leg.fromDepartureTime leg.toArrivalTime leg.toDepartureTime
           in leg'
                { MultiModalLeg.duration = proportionalDuration,
                  MultiModalLeg.toArrivalTime = newLegToArrival,
                  MultiModalLeg.toDepartureTime = newLegToDeparture,
                  MultiModalLeg.routeDetails = updatedRouteDetails
                }

    (blacklistedServiceTiers, blacklistedFareQuoteTypes) = JMU.getBlacklistedFilters filterServiceAndJrnyType mbNewServiceTiers

    extractDest Nothing = throwError $ InvalidRequest "Destination is required for multimodal search"
    extractDest (Just d) = return d

    userPreferencesToGeneralVehicleTypes :: [DTrip.MultimodalTravelMode] -> [GeneralVehicleType]
    userPreferencesToGeneralVehicleTypes = map allowedTransitModeToGeneralVehicleType

    allowedTransitModeToGeneralVehicleType :: DTrip.MultimodalTravelMode -> GeneralVehicleType
    allowedTransitModeToGeneralVehicleType mode = case mode of
      DTrip.Bus -> MultiModalTypes.Bus
      DTrip.SharedCab -> MultiModalTypes.Bus -- the shared-cab agency is an OTP bus route
      DTrip.Metro -> MultiModalTypes.MetroRail
      DTrip.Subway -> MultiModalTypes.Subway
      DTrip.Walk -> MultiModalTypes.Walk
      _ -> MultiModalTypes.Unspecified

    castVehicleCategoryToGeneralVehicleType :: BecknV2.OnDemand.Enums.VehicleCategory -> GeneralVehicleType
    castVehicleCategoryToGeneralVehicleType vehicleCategory = case vehicleCategory of
      BecknV2.OnDemand.Enums.BUS -> MultiModalTypes.Bus
      BecknV2.OnDemand.Enums.METRO -> MultiModalTypes.MetroRail
      BecknV2.OnDemand.Enums.SUBWAY -> MultiModalTypes.Subway
      _ -> MultiModalTypes.Unspecified

    mkRouteDetailsForWalkLegs :: MultiModalTypes.MultiModalRoute -> MultiModalTypes.MultiModalRoute
    mkRouteDetailsForWalkLegs MultiModalTypes.MultiModalRoute {..} =
      let mkRouteDetail leg =
            [ MultiModalTypes.MultiModalRouteDetails
                { gtfsId = Nothing,
                  longName = Nothing,
                  shortName = Nothing,
                  alternateShortNames = [],
                  color = Nothing,
                  fromStopDetails = leg.fromStopDetails,
                  toStopDetails = leg.toStopDetails,
                  startLocation = leg.startLocation,
                  endLocation = leg.endLocation,
                  subLegOrder = 1,
                  fromArrivalTime = leg.fromArrivalTime,
                  fromDepartureTime = leg.fromDepartureTime,
                  toArrivalTime = leg.toArrivalTime,
                  toDepartureTime = leg.toDepartureTime
                }
            ]
       in MultiModalTypes.MultiModalRoute
            { legs =
                map
                  ( \leg ->
                      leg{routeDetails =
                            if null leg.routeDetails
                              then mkRouteDetail leg
                              else leg.routeDetails
                         }
                  )
                  legs,
              ..
            }

    mkAutoOrWalkLeg :: UTCTime -> Maybe LocationV2 -> LocationV2 -> MultiModalTypes.GeneralVehicleType -> Distance -> Seconds -> Maybe Text -> Maybe Text -> Flow (MultiModalTypes.MultiModalLeg, UTCTime, UTCTime)
    mkAutoOrWalkLeg now fromLocation toLocation mode distance duration fromStopName toStopName = do
      let fromStopLocation = LocationV2 {latLng = LatLngV2 {latitude = searchRequest.fromLocation.lat, longitude = searchRequest.fromLocation.lon}}
      let toStopLocation = toLocation
      let startLocation = fromMaybe fromStopLocation fromLocation
      let startTime = now
      let endTime = addUTCTime (secondsToNominalDiffTime duration) startTime
      return
        ( MultiModalTypes.MultiModalLeg
            { distance = distance,
              duration = duration,
              polyline = Polyline {encodedPolyline = ""},
              mode,
              startLocation,
              endLocation = toStopLocation,
              fromStopDetails =
                Just
                  MultiModalTypes.MultiModalStopDetails
                    { stopCode = Nothing,
                      platformCode = Nothing,
                      name = fromStopName,
                      gtfsId = Nothing
                    },
              toStopDetails =
                Just
                  MultiModalTypes.MultiModalStopDetails
                    { stopCode = Nothing,
                      platformCode = Nothing,
                      name = toStopName,
                      gtfsId = Nothing
                    },
              routeDetails =
                [ MultiModalTypes.MultiModalRouteDetails
                    { gtfsId = Nothing,
                      longName = Nothing,
                      shortName = Nothing,
                      color = Nothing,
                      alternateShortNames = [],
                      fromStopDetails = Nothing,
                      toStopDetails = Nothing,
                      startLocation,
                      endLocation = toStopLocation,
                      subLegOrder = 1,
                      fromArrivalTime = Just startTime,
                      fromDepartureTime = Just startTime,
                      toArrivalTime = Just endTime,
                      toDepartureTime = Just endTime
                    }
                ],
              serviceTypes = [],
              agency = Nothing,
              fromArrivalTime = Just startTime,
              fromDepartureTime = Just startTime,
              toArrivalTime = Just endTime,
              toDepartureTime = Just endTime,
              entrance = Nothing,
              exit = Nothing,
              providerRouteId = Nothing
            },
          startTime,
          endTime
        )

    isLegModeIn :: [GeneralVehicleType] -> MultiModalTypes.MultiModalLeg -> Bool
    isLegModeIn modes leg = leg.mode `elem` modes

    getCrisSdkToken :: Id MerchantOperatingCity -> [(Int, MultiModalTypes.MultiModalRoute)] -> Flow (Maybe Text)
    getCrisSdkToken merchantOperatingCityId indexedRoutes = do
      let subwayRoutes = filter (\(_, multiModalRoute) -> any (\leg -> leg.mode == MultiModalTypes.Subway) multiModalRoute.legs) indexedRoutes
      if null subwayRoutes
        then return Nothing
        else do
          SIBC.findMaybeIntegratedBPPConfig Nothing merchantOperatingCityId BecknV2.OnDemand.Enums.SUBWAY DIBC.MULTIMODAL >>= \case
            Just integratedBPPConfig -> do
              case integratedBPPConfig.providerConfig of
                DIBC.CRIS config -> do
                  if (config.useRouteFareV4 == Just True)
                    then do
                      mbGetSdkDataReq <- mkGetSDKDataReq personId
                      case mbGetSdkDataReq of
                        Just getSDKDataReq -> do
                          getSdkDataResp <- JMU.measureLatency (getSDKData config getSDKDataReq) "crisSdk getSDKData"
                          return $ Just getSdkDataResp.sdkData
                        Nothing -> return Nothing
                    else findValidSdkToken integratedBPPConfig merchantOperatingCityId subwayRoutes
                _ -> return Nothing
            Nothing -> return Nothing

    findValidSdkToken :: DIBC.IntegratedBPPConfig -> Id MerchantOperatingCity -> [(Int, MultiModalTypes.MultiModalRoute)] -> Flow (Maybe Text)
    findValidSdkToken _ _ [] = return Nothing
    findValidSdkToken integratedBPPConfig mocId ((_, multiModalRoute) : restRoutes) = do
      let subwayLegs = filter (\leg -> leg.mode == MultiModalTypes.Subway) multiModalRoute.legs
      mbSdkToken <- findValidSdkTokenFromLegs integratedBPPConfig mocId subwayLegs
      case mbSdkToken of
        Just token -> return $ Just token
        Nothing -> findValidSdkToken integratedBPPConfig mocId restRoutes

    findValidSdkTokenFromLegs :: DIBC.IntegratedBPPConfig -> Id MerchantOperatingCity -> [MultiModalTypes.MultiModalLeg] -> Flow (Maybe Text)
    findValidSdkTokenFromLegs _ _ [] = return Nothing
    findValidSdkTokenFromLegs integratedBPPConfig mocId (leg : restLegs) = do
      mbSdkToken <- tryGetSdkTokenFromLeg integratedBPPConfig mocId leg
      case mbSdkToken of
        Just token -> return $ Just token
        Nothing -> findValidSdkTokenFromLegs integratedBPPConfig mocId restLegs

    tryGetSdkTokenFromLeg :: DIBC.IntegratedBPPConfig -> Id MerchantOperatingCity -> MultiModalTypes.MultiModalLeg -> Flow (Maybe Text)
    tryGetSdkTokenFromLeg integratedBPPConfig mocId leg = do
      let mbRouteCode = listToMaybe leg.routeDetails >>= (.gtfsId) <&> gtfsIdtoDomainCode
          mbFromStopCode = (leg.fromStopDetails >>= (.stopCode)) <|> ((leg.fromStopDetails >>= (.gtfsId)) <&> gtfsIdtoDomainCode)
          mbToStopCode = (leg.toStopDetails >>= (.stopCode)) <|> ((leg.toStopDetails >>= (.gtfsId)) <&> gtfsIdtoDomainCode)
      case (mbFromStopCode, mbToStopCode, mbRouteCode) of
        (Just fromCode, Just toCode, Just routeCode) -> do
          case integratedBPPConfig.providerConfig of
            DIBC.CRIS config' -> do
              (viaPoints, changeOver, rawChangeOver) <- JMU.measureLatency (CallAPI.getChangeOverAndViaPoints [CallAPI.BasicRouteDetail {routeCode = routeCode, startStopCode = fromCode, endStopCode = toCode, color = Nothing}] integratedBPPConfig) "crisSdk getChangeOverAndViaPoints"
              routeFareReq <- JMU.measureLatency (CallAPI.getRouteFareRequest fromCode toCode changeOver rawChangeOver viaPoints personId False) "crisSdk getRouteFareRequest"
              (_, sdkToken) <- JMU.measureLatency (RouteFareV3.getRouteFare config' mocId routeFareReq True) "crisSdk getRouteFare"
              return $ sdkToken
            _ -> return Nothing
        _ -> return Nothing

    mkMultimodalResponse :: MultiModalTypes.MultiModalLeg -> UTCTime -> UTCTime -> MultiModalTypes.MultiModalResponse
    mkMultimodalResponse leg startTime endTime =
      MInterface.MultiModalResponse
        { routes =
            [ MultiModalTypes.MultiModalRoute
                { distance = leg.distance,
                  duration = leg.duration,
                  startTime = Just startTime,
                  endTime = Just endTime,
                  legs = [leg],
                  relevanceScore = Nothing
                }
            ]
        }

    getPreliminaryLeg :: UTCTime -> Maybe LocationV2 -> Maybe Text -> Maybe Text -> LocationV2 -> Flow (Maybe MultiModalTypes.MultiModalLeg)
    getPreliminaryLeg now mbCurrentLocation fromStopName toStopName fromStopLocation = do
      case mbCurrentLocation of
        Nothing -> return Nothing
        Just currentLocation -> do
          let fromLocation = locationV2ToLatLong currentLocation
              toLocation = locationV2ToLatLong fromStopLocation

          mbGetDistanceResp <- getDistanceAndDuration fromLocation toLocation Maps.FOOT
          case mbGetDistanceResp of
            Just getDistanceResp -> do
              let distance = getDistanceResp.distance
                  duration = getDistanceResp.duration
              if distance < riderConfig.minimumWalkDistance
                then return Nothing
                else do
                  (leg, _, _) <- mkAutoOrWalkLeg now (Just currentLocation) fromStopLocation MultiModalTypes.Walk (convertMetersToDistance Meter distance) duration fromStopName toStopName
                  return $ Just leg
            Nothing -> return Nothing

    getDistanceAndDuration :: Maps.LatLong -> Maps.LatLong -> Maps.TravelMode -> Flow (Maybe (Maps.GetDistanceResp Maps.LatLong Maps.LatLong))
    getDistanceAndDuration fromLocation toLocation travelMode = do
      resp <-
        withTryCatch "getMultimodalWalkDistance:getDistanceAndDuration" $
          Maps.getMultimodalWalkDistance searchRequest.merchantId searchRequest.merchantOperatingCityId (Just searchRequest.id.getId) $
            Maps.GetDistanceReq
              { origin = fromLocation,
                destination = toLocation,
                travelMode = Just travelMode,
                sourceDestinationMapping = Nothing,
                distanceUnit = Meter
              }
      case resp of
        Right distResp -> return $ Just distResp
        Left err -> do
          logError $ "getMultimodalWalkDistance failed: " <> show err <> "latlong: " <> show (fromLocation, toLocation) <> "travelMode: " <> show travelMode
          return Nothing

    latLongToLocationV2 :: MapsTypes.LatLong -> LocationV2
    latLongToLocationV2 latLong = LocationV2 {latLng = LatLngV2 {latitude = latLong.lat, longitude = latLong.lon}}

    locationV2ToLatLong :: LocationV2 -> Maps.LatLong
    locationV2ToLatLong locationV2 = Maps.LatLong {lat = locationV2.latLng.latitude, lon = locationV2.latLng.longitude}

    getIndexedRoutesAndWarning :: ApiTypes.MultimodalUserPreferences -> MultiModalTypes.MultiModalResponse -> ([(Int, MultiModalTypes.MultiModalRoute)], Bool)
    getIndexedRoutesAndWarning userPreferences otpResponse = do
      let userPreferredTransitModes = userPreferencesToGeneralVehicleTypes userPreferences.allowedTransitModes
          hasOnlyUserPreferredTransitModes otpRoute = all (isLegModeIn userPreferredTransitModes) otpRoute.legs
          hasOnlyWalkOrUnspecifiedTransitModes otpRoute = all (isLegModeIn [MultiModalTypes.Walk, MultiModalTypes.Unspecified]) otpRoute.legs
          indexedRoutes = zip [0 ..] otpResponse.routes
          removeOnlyWalkAndUnspecifiedTransitModes = filter (not . hasOnlyWalkOrUnspecifiedTransitModes . snd)
          filteredUserPreferredIndexedRoutes = filter (hasOnlyUserPreferredTransitModes . snd) indexedRoutes
          baseRoutes = if null filteredUserPreferredIndexedRoutes then indexedRoutes else filteredUserPreferredIndexedRoutes
          indexedRoutesToProcess =
            if riderConfig.filterWalkAndUnspecifiedTransitModes
              then removeOnlyWalkAndUnspecifiedTransitModes baseRoutes
              else baseRoutes
          showMultimodalWarningForFirstJourney = null filteredUserPreferredIndexedRoutes
      (indexedRoutesToProcess, showMultimodalWarningForFirstJourney)

checkSearchRateLimit ::
  ( Redis.HedisFlow m r,
    HasFlowEnv m r '["slackCfg" ::: SlackConfig],
    HasFlowEnv m r '["searchRateLimitOptions" ::: APIRateLimitOptions],
    HasFlowEnv m r '["searchLimitExceedNotificationTemplate" ::: Text],
    HasRequestId r
  ) =>
  Id Person.Person ->
  m ()
checkSearchRateLimit personId = do
  let key = searchHitsCountKey personId
  hitsLimit <- asks (.searchRateLimitOptions.limit)
  limitResetTimeInSec <- asks (.searchRateLimitOptions.limitResetTimeInSec)
  unlessM (slidingWindowLimiter key hitsLimit limitResetTimeInSec) $ do
    msgTemplate <- asks (.searchLimitExceedNotificationTemplate)
    let message = T.replace "{#cust-id#}" (getId personId) msgTemplate
    fork "checkSearchRateLimit:postSlack" . void $
      withTryCatch "checkSearchRateLimit:postSlack" (SF.postMessage message)
    throwError $ HitsLimitError limitResetTimeInSec

searchHitsCountKey :: Id Person.Person -> Text
searchHitsCountKey personId = "BAP:Ride:search:" <> getId personId <> ":hitsCount"

updateVersions :: (CacheFlow m r, EsqDBFlow m r, HasFlowEnv m r '["version" ::: DeploymentVersion, "cloudType" ::: Maybe CloudType]) => Id Person.Person -> Maybe Version -> Maybe Version -> Maybe Version -> Maybe Text -> Maybe Text -> m ()
updateVersions personId mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound $ getId personId)
  deploymentVersion <- asks (.version)
  cloudType <- asks (.cloudType)
  void $ Person.updatePersonVersions person mbBundleVersion mbClientVersion mbClientConfigVersion (getDeviceFromText mbDevice) deploymentVersion.getDeploymentVersion mbRnVersion cloudType

searchTrigger' ::
  ( DSearch.SearchRequestFlow m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    Redis.HedisFlow m r,
    HasFlowEnv m r '["slackCfg" ::: SlackConfig],
    HasFlowEnv m r '["searchRateLimitOptions" ::: APIRateLimitOptions],
    HasFlowEnv m r '["searchLimitExceedNotificationTemplate" ::: Text],
    MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    CacheFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    EsqDBFlow m r,
    HasField "shortDurationRetryCfg" r RetryCfg,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl]
  ) =>
  (Id Person.Person, Id Merchant.Merchant) ->
  DSearch.SearchReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe (Id DC.Client) ->
  Maybe Text ->
  Maybe Bool ->
  m SearchResp
searchTrigger' (personId, merchantId) req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbClientId mbDevice mbIsDashboardRequest = withPersonIdLogTag personId $ do
  checkSearchRateLimit personId
  fork "updating person versions" $ updateVersions personId mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice
  merchant <- CQM.findById (cast merchantId) >>= fromMaybeM (MerchantNotFound merchantId.getId)
  -- TODO : remove this code after multiple search req issue get fixed from frontend
  --BEGIN
  whenJust merchant.stuckRideAutoCancellationBuffer $ \stuckRideAutoCancellationBuffer -> do
    mbSReq <- QSearchRequestLite.findLastSearchRequestInKVLite personId
    shouldCancelPrevSearch <- maybe (return False) (checkValidSearchReq merchant.scheduleRideBufferTime) mbSReq
    when shouldCancelPrevSearch $ do
      fork "handle multiple search request issue" $ do
        case mbSReq of
          Just sReq -> do
            mbEstimate <- QEstimate.findBySRIdAndStatusesInKV sReq.id [Estimate.DRIVER_QUOTE_REQUESTED, Estimate.GOT_DRIVER_QUOTE]
            case mbEstimate of
              Just estimate -> do
                resp <- withTryCatch "cancelSearch:searchTrigger" $ JLT.cancelSearch' (personId, merchantId) estimate.id
                case resp of
                  Left _ -> void $ handleBookingCancellation' merchantId personId stuckRideAutoCancellationBuffer sReq.id req
                  Right _ -> pure ()
              Nothing -> void $ handleBookingCancellation' merchantId personId stuckRideAutoCancellationBuffer sReq.id req
          _ -> pure ()
  -- TODO : remove this code after multiple search req issue get fixed from frontend
  --END
  dSearchRes <- DSearch.search personId req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbClientId mbDevice (fromMaybe False mbIsDashboardRequest) False Nothing Nothing Nothing Nothing
  fork "search cabs" . withShortRetry $ do
    becknTaxiReqV2 <- TaxiACL.buildSearchReqV2 dSearchRes
    let generatedJson = encode becknTaxiReqV2
    logDebug $ "Beckn Taxi Request V2: " <> T.pack (show generatedJson)
    void $ CallBPP.searchV2 dSearchRes.gatewayUrl becknTaxiReqV2 merchantId
  fork "Multimodal Search" $ do
    riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = dSearchRes.searchRequest.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound dSearchRes.searchRequest.merchantOperatingCityId.getId)
    when riderConfig.makeMultiModalSearch $ throwError $ InvalidRequest "Multimodal not supported currently for Ny Regular" -------- will support multimodal in future
  return $
    SearchResp
      { searchId = dSearchRes.searchRequest.id,
        searchExpiry = dSearchRes.searchRequestExpiry,
        routeInfo = dSearchRes.shortestRouteInfo,
        results = Nothing,
        -- A reserved ride never gets a walk-and-save shape: its pickup is one the customer
        -- already committed to, and this path does not dispatch suggestions at all.
        hasAlternates = Just False
      }
  where
    -- TODO : remove this code after multiple search req issue get fixed from frontend
    --BEGIN
    checkValidSearchReq scheduleRideBufferTime sReq = do
      now <- getCurrentTime
      let isNonScheduled = diffUTCTime sReq.startTime sReq.createdAt < scheduleRideBufferTime
          isValid = sReq.validTill > now
      return $ isNonScheduled && isValid

handleBookingCancellation' ::
  ( DSearch.SearchRequestFlow m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    Redis.HedisFlow m r,
    HasFlowEnv m r '["slackCfg" ::: SlackConfig],
    HasFlowEnv m r '["searchRateLimitOptions" ::: APIRateLimitOptions],
    HasFlowEnv m r '["searchLimitExceedNotificationTemplate" ::: Text],
    MonadFlow m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    CacheFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    EsqDBFlow m r,
    HasField "shortDurationRetryCfg" r RetryCfg,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl]
  ) =>
  Id Merchant.Merchant ->
  Id Person.Person ->
  Seconds ->
  Id SearchRequest.SearchRequest ->
  DSearch.SearchReq ->
  m ()
handleBookingCancellation' merchantId _personId stuckRideAutoCancellationBuffer sReqId req = do
  mbBooking <- QBooking.findByTransactionIdAndStatus sReqId.getId Booking.activeBookingStatus
  case mbBooking of
    Just booking -> do
      let reasonCode = SCR.CancellationReasonCode "multiple search request issue"
          reasonStage = SCR.OnSearch
      let cancelReq =
            DCancel.CancelReq
              { additionalInfo = Nothing,
                reallocate = Just False,
                blockOnCancellationRate = Nothing,
                abortPaytmEdc = Nothing,
                ..
              }
      mRide <- QR.findActiveByRBId booking.id
      whenJust mRide $ \ride -> do
        isCancellingAllowed <- checkIfCancellingAllowed ride
        when (ride.status `elem` [DRide.NEW, DRide.UPCOMING] && isCancellingAllowed) $ do
          dCancelRes <- DCancel.cancel booking mRide cancelReq SBCR.ByUser
          void $ withShortRetry $ CallBPP.cancelV2 merchantId dCancelRes.bppUrl =<< ACL.buildCancelReqV2 dCancelRes cancelReq.reallocate
    _ -> pure ()
  where
    checkIfCancellingAllowed ride =
      case req of
        DSearch.OneWaySearch DSearch.OneWaySearchReq {verifyBeforeCancellingOldBooking} -> do
          let verifyBeforeCancelling = fromMaybe False verifyBeforeCancellingOldBooking -- defaulting to old behaviour when flag is not sent from frontend
          if verifyBeforeCancelling
            then do
              now <- getCurrentTime
              if addUTCTime (fromIntegral stuckRideAutoCancellationBuffer) ride.createdAt < now
                then return True
                else throwError (InvalidRequest "ACTIVE_BOOKING_PRESENT") -- 2 mins buffer
            else do
              return True -- this is the old behaviour, to cancel automatically
        _ -> do
          return True
