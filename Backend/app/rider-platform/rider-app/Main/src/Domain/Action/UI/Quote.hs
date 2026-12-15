{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Quote
  ( GetQuotesRes (..),
    OfferRes (..),
    SuggestedEstimates (..),
    SuggestedOption (..),
    AlternateSuggestion (..),
    AlternateSuggestionsRes (..),
    mkSuggestedEstimates,
    mkSuggestedOption,
    getQuotes,
    getQuotesFromInMemory,
    estimateBuildLockKey,
    processActiveBooking,
    mkQAPIEntityList,
    mkQuoteBreakupAPIEntity,
    QuoteAPIEntity (..),
    QuoteBreakupAPIEntity (..),
    JourneyData (..),
    JourneyLeg (..),
    getJourneys,
    mkJourneyData,
  )
where

import qualified Beckn.ACL.Cancel as CancelACL
import qualified BecknV2.FRFS.Enums as FRFSEnums
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import Data.Char (toLower)
import qualified Data.HashMap.Strict as HM
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.OpenApi (ToSchema (..), genericDeclareNamedSchema)
import qualified Domain.Action.UI.Cancel as DCancel
import qualified Domain.Action.UI.Estimate as UEstimate
import qualified Domain.Action.UI.Location as DL
import qualified Domain.Action.UI.MerchantPaymentMethod as DMPM
import Domain.Types.Booking
import Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingCancellationReason as SBCR
import Domain.Types.BppDetails (BppDetails)
import Domain.Types.CancellationReason
import qualified Domain.Types.DriverOffer as Fields
import qualified Domain.Types.Estimate as DEstimate
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPMExtra
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.Journey as DJ
import qualified Domain.Types.JourneyLeg as DJL
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Quote as SQuote
import qualified Domain.Types.RideStatus as DRide
import Domain.Types.RiderConfig (VehicleServiceTierOrderConfig)
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.RiderPreferredOption as DRPO
import qualified Domain.Types.RouteDetails as Fields
import Domain.Types.RouteDetailsAPI (RouteDetail, mkRouteDetail)
import qualified Domain.Types.SearchRequest as SSR
import Domain.Types.ServiceTierType as DVST
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import qualified Domain.Types.Trip as DTrip
import Domain.Utils (mapConcurrentlyInChunks)
import Environment
import EulerHS.Prelude hiding (find, group, id, length, map, maximumBy, null, sum)
import Kernel.Beam.Functions
import qualified Kernel.External.Maps.Google.MapsClient.Types as Fields
import Kernel.External.Maps.Types
import qualified Kernel.External.MultiModal.Interface.Types as Fields
import qualified Kernel.External.Types as Lang
import Kernel.Prelude hiding (whenJust)
import Kernel.Storage.Esqueleto (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Streaming.Kafka.Topic.PublicTransportQuoteList
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTimeAPI)
import Kernel.Utils.JSON (objectWithSingleFieldParsing)
import qualified Kernel.Utils.Schema as S
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.JourneyModule.Base as JM
import qualified Lib.JourneyModule.Types as Fields
import qualified Lib.JourneyModule.Utils as JMU
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified SharedLogic.BetterRoutePoint as BRP
import qualified SharedLogic.BetterRoutePointCache as BRPC
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import SharedLogic.MetroOffer (MetroOffer)
import qualified SharedLogic.MetroOffer as Metro
import qualified SharedLogic.Offer as SOffer
import qualified SharedLogic.OfferTypes as CumulativeOfferResp (CumulativeOfferResp (..))
import SharedLogic.Quote
import qualified SharedLogic.Reschedule as SReschedule
import qualified SharedLogic.Search as SLS
import qualified SharedLogic.Settlement as Settlement
import qualified Storage.CachedQueries.BppDetails as CQBPP
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Estimate as QEstimate
import qualified Storage.Queries.Journey as QJourney
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequest as QSR
import qualified Tools.Fields as Fields
import TransactionLogs.Types

data GetQuotesRes = GetQuotesRes
  { fromLocation :: DL.LocationAPIEntity,
    toLocation :: Maybe DL.LocationAPIEntity,
    stops :: [DL.LocationAPIEntity],
    quotes :: [OfferRes],
    estimates :: [UEstimate.EstimateAPIEntity],
    paymentMethods :: [DMPM.PaymentMethodAPIEntity],
    allJourneysLoaded :: Bool,
    journey :: Maybe [JourneyData],
    suggestedEstimates :: Maybe SuggestedEstimates,
    alternateSuggestions :: Maybe AlternateSuggestionsRes
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- | Estimates for a nearby pickup/drop that cuts a detour out of the ride, offered
-- alongside the estimates for what the customer actually asked for. Their own pickup and
-- drop are never overridden -- picking one of these is an explicit choice, and the
-- estimate ids here belong to a separate search request that select/init resolve on their
-- own.
data SuggestedEstimates = SuggestedEstimates
  { -- | The search request these estimates belong to. Selecting any of them books this one.
    searchId :: Id SSR.SearchRequest,
    -- | Which end (or ends) of the ride this moves, stated rather than left to be inferred
    -- from which of the two points below is set.
    kind :: Maybe BRP.BetterPointKind,
    estimates :: [UEstimate.EstimateAPIEntity],
    -- | Where to walk from, and to. Absent when that end of the ride is unchanged.
    suggestedPickup :: Maybe DL.LocationAPIEntity,
    suggestedDrop :: Maybe DL.LocationAPIEntity,
    walkDistanceToPickup :: Maybe Meters,
    walkDistanceFromDrop :: Maybe Meters,
    -- | How much shorter the ride becomes.
    rideDistanceSaved :: Meters,
    -- | The other ways this ride could be reshaped, without their fares. Not unpriced: a
    -- search was dispatched for each during /rideSearch, and its fare arrives through
    -- 'alternateSuggestions' on a results poll, or through /rideSearch/suggestedFare, which
    -- answers from that same search rather than running another.
    alternatives :: [SuggestedOption]
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- | A walk-and-save shape other than the default, described well enough to draw on a map
-- the moment the search answers. Its fare is not here: pricing was dispatched in the
-- background, and lands in 'alternateSuggestions' on a later results poll -- match it up
-- by 'searchId'. Points are bare coordinates because the app names them with its own
-- geocoder, and sends the name back when the customer selects one.
data SuggestedOption = SuggestedOption
  { -- | The shadow search being priced for this shape.
    searchId :: Id SSR.SearchRequest,
    kind :: BRP.BetterPointKind,
    -- | True for the shape we would have picked, which only happens when the operating city
    -- loads suggestions asynchronously -- otherwise that one is priced inline and appears as
    -- the suggestion itself rather than among these.
    isDefault :: Bool,
    suggestedPickup :: Maybe LatLong,
    suggestedDrop :: Maybe LatLong,
    walkDistanceToPickup :: Maybe Meters,
    walkDistanceFromDrop :: Maybe Meters,
    rideDistanceSaved :: Meters,
    estimatedRideDistance :: Meters,
    estimatedRideDuration :: Maybe Seconds
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

mkSuggestedOption :: BRPC.AlternateShadow -> SuggestedOption
mkSuggestedOption alternate =
  let betterRoute = alternate.route
   in SuggestedOption
        { searchId = alternate.searchId,
          kind = betterRoute.kind,
          isDefault = alternate.isDefault,
          suggestedPickup = (.point) <$> betterRoute.betterPickup,
          suggestedDrop = (.point) <$> betterRoute.betterDrop,
          walkDistanceToPickup = (.walkDistance) <$> betterRoute.betterPickup,
          walkDistanceFromDrop = (.walkDistance) <$> betterRoute.betterDrop,
          rideDistanceSaved = betterRoute.totalRideDistanceSaved,
          estimatedRideDistance = betterRoute.newRouteDistance,
          estimatedRideDuration = betterRoute.newRouteDuration
        }

-- | One alternate's fares, once the background dispatch has been answered.
data AlternateSuggestion = AlternateSuggestion
  { searchId :: Id SSR.SearchRequest,
    kind :: BRP.BetterPointKind,
    -- | True for the shape that would have been the suggestion, when the city loads them
    -- asynchronously. Render this one as the recommendation.
    isDefault :: Bool,
    estimates :: [UEstimate.EstimateAPIEntity],
    suggestedPickup :: Maybe DL.LocationAPIEntity,
    suggestedDrop :: Maybe DL.LocationAPIEntity,
    walkDistanceToPickup :: Maybe Meters,
    walkDistanceFromDrop :: Maybe Meters,
    rideDistanceSaved :: Meters
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- | Alternates are priced in the background, so this is a poll: 'allLoaded' is False while
-- any of them is still outstanding, and the list grows across results polls.
--
-- 'allLoaded' means nothing further is coming, not that everything succeeded -- a shape the
-- provider declined to price settles the same as one it answered, it is simply missing from
-- the list. Callers should render what is there and stop polling.
data AlternateSuggestionsRes = AlternateSuggestionsRes
  { alternates :: [AlternateSuggestion],
    allLoaded :: Bool
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data JourneyData = JourneyData
  { totalMinFare :: HighPrecMoney,
    totalMaxFare :: HighPrecMoney,
    duration :: Maybe Seconds,
    distance :: Distance,
    modes :: [DTrip.MultimodalTravelMode],
    startTime :: Maybe UTCTime,
    endTime :: Maybe UTCTime,
    journeyId :: Id DJ.Journey,
    journeyLegs :: [JourneyLeg],
    relevanceScore :: Double,
    hasPreferredServiceTier :: Maybe Bool,
    hasPreferredTransitModes :: Maybe Bool,
    fareStatus :: Maybe Fields.JourneyFareStatus
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data JourneyLeg = JourneyLeg
  { journeyLegOrder :: Int,
    journeyMode :: DTrip.MultimodalTravelMode,
    journeyLegId :: Id DJL.JourneyLeg,
    fromLatLong :: LatLong,
    toLatLong :: LatLong,
    fromStationCode :: Maybe Text,
    toStationCode :: Maybe Text,
    routeDetails :: [RouteDetail],
    color :: Maybe Text, -- TODO :: Deprecated, Moved to RouteDetail
    colorCode :: Maybe Text, -- TODO :: Deprecated, Moved to RouteDetail
    duration :: Maybe Seconds,
    distance :: Maybe Distance,
    liveVehicleAvailableServiceTypes :: Maybe [FRFSEnums.ServiceTierType],
    estimatedMinFare :: Maybe HighPrecMoney,
    estimatedMaxFare :: Maybe HighPrecMoney,
    validTill :: Maybe UTCTime,
    fromStopName :: Maybe Text,
    toStopName :: Maybe Text,
    departureTime :: Maybe UTCTime,
    routeInfo :: Maybe [Fields.LegRouteInfo]
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- TODO: Needs to be fixed as quotes could be of both rentals and one way
data OfferRes
  = OnDemandCab QuoteAPIEntity
  | OnRentalCab QuoteAPIEntity
  | Metro MetroOffer
  | PublicTransport PublicTransportQuote
  | OnMeterRide QuoteAPIEntity
  deriving (Show, Generic)

instance ToJSON OfferRes where
  toJSON = genericToJSON $ objectWithSingleFieldParsing safeToLower

instance FromJSON OfferRes where
  parseJSON = genericParseJSON $ objectWithSingleFieldParsing safeToLower

instance ToSchema OfferRes where
  declareNamedSchema = genericDeclareNamedSchema $ S.objectWithSingleFieldParsing safeToLower

safeToLower :: String -> String
safeToLower (f : rest) = toLower f : rest
safeToLower [] = []

estimateBuildLockKey :: Text -> Text
estimateBuildLockKey searchReqid = "Customer:Estimate:Build:" <> searchReqid

getQuotes :: Id SSR.SearchRequest -> Maybe Bool -> Maybe DMPMExtra.PaymentInstrument -> Flow GetQuotesRes
getQuotes searchRequestId mbAllowMultiple mbPaymentInstrument = do
  searchRequest <- JMU.measureLatency (runInReplica $ QSR.findById searchRequestId >>= fromMaybeM (SearchRequestDoesNotExist searchRequestId.getId)) "getQuotes findSearchRequest"
  unless (mbAllowMultiple == Just True) $ do
    activeBooking <- runInReplica $ QBooking.findLatestSelfAndPartyBookingByRiderId searchRequest.riderId
    -- A reschedule search prices a replacement for that very booking; it is retired at the new booking's on_confirm.
    whenJust (mfilter (not . SReschedule.isRescheduleOf searchRequest) activeBooking) $ \booking -> processActiveBooking booking searchRequest.isDashboardRequest OnSearch
  logDebug $ "search Request is : " <> show searchRequest
  let lockKey = estimateBuildLockKey searchRequestId.getId
  JMU.measureLatency
    ( Redis.withWaitAndLockRedis lockKey 5 50000 $ do
        riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = searchRequest.merchantOperatingCityId.getId}) Nothing
        quoteList <- QQuote.findAllBySRId searchRequest.id
        estimateList <- QEstimate.findAllBySRId searchRequest.id
        res <- buildGetQuotesRes "rideSearchResults" searchRequest estimateList quoteList HM.empty riderConfig mbPaymentInstrument
        -- The sync path already has the suggestion in hand and overrides this field; on the
        -- polling path the shadow search has been persisting its estimates in the background
        -- since /rideSearch, so read them here.
        mbSuggested <- loadSuggestedEstimates riderConfig searchRequest mbPaymentInstrument
        mbAlternates <- loadAlternateSuggestions searchRequest mbPaymentInstrument
        pure res {suggestedEstimates = mbSuggested, alternateSuggestions = mbAlternates}
    )
    "getQuotes lockBlock"

-- | Sync-path entry: builds GetQuotesRes from in-memory estimates/quotes
-- produced by 'Domain.Action.Beckn.OnSearch.onSearch'. Skips the Redis
-- estimate-build lock and the duplicate reads of searchRequest, estimates,
-- quotes, and riderConfig that the polling 'getQuotes' performs, and the read-back of the fare
-- breakups on_search just wrote (passed in, keyed by estimate/quote id).
getQuotesFromInMemory ::
  SSR.SearchRequest ->
  [DEstimate.Estimate] ->
  [SQuote.Quote] ->
  Maybe DRC.RiderConfig ->
  HM.HashMap Text [DFareBreakup.FareBreakup] ->
  Flow GetQuotesRes
getQuotesFromInMemory searchRequest estimateList quoteList mbRiderConfig knownFareBreakups = do
  withTimeAPI "rideSearch" "quotesActiveBooking" $ do
    activeBooking <- runInReplica $ QBooking.findLatestSelfAndPartyBookingByRiderId searchRequest.riderId
    whenJust (mfilter (not . SReschedule.isRescheduleOf searchRequest) activeBooking) $ \booking -> processActiveBooking booking searchRequest.isDashboardRequest OnSearch
  buildGetQuotesRes "rideSearch" searchRequest estimateList quoteList knownFareBreakups mbRiderConfig Nothing

-- | The first argument is the metric's datastore label, which keeps the sync path and polling apart.
-- The fare-breakup map holds breakups the caller already has, by estimate/quote id; any id not in it
-- is read from fare_breakup_info.
buildGetQuotesRes ::
  Text ->
  SSR.SearchRequest ->
  [DEstimate.Estimate] ->
  [SQuote.Quote] ->
  HM.HashMap Text [DFareBreakup.FareBreakup] ->
  Maybe DRC.RiderConfig ->
  Maybe DMPMExtra.PaymentInstrument ->
  Flow GetQuotesRes
buildGetQuotesRes timerLabel searchRequest estimateList quoteList knownFareBreakups mbRiderConfig mbPaymentInstrument = do
  (journeyData, person, providerLookup) <- withTimeAPI timerLabel "quotesLoadContext" $ do
    journeyData <- JMU.measureLatency (getJourneys searchRequest searchRequest.hasMultimodalSearch) "getQuotes getJourneys"
    person <- QP.findById searchRequest.riderId >>= fromMaybeM (PersonDoesNotExist searchRequest.riderId.getId)
    providerLookup <- buildProviderLookup estimateList quoteList
    pure (journeyData, person, providerLookup)
  let mostFrequentVehicleCategory = SLS.mostFrequent person.lastUsedVehicleServiceTiers
      isReferredRide = isJust searchRequest.driverIdentifier
      enableRideHailingOffers = maybe False (.enableRideHailingOffers) mbRiderConfig
      language = fromMaybe Lang.ENGLISH person.language
  mbPaymentCharge <- JMU.measureLatency (Settlement.resolvePaymentChargeDetails searchRequest.merchantOperatingCityId (Just (fromMaybe DMPMExtra.Cash mbPaymentInstrument))) "getQuotes paymentCharge"
  (offers, estimates') <- withTimeAPI timerLabel "quotesAndEstimates" $ do
    offers <- getOffers searchRequest enableRideHailingOffers providerLookup quoteList knownFareBreakups language mbPaymentCharge
    estimates' <- getEstimates searchRequest enableRideHailingOffers isReferredRide providerLookup estimateList knownFareBreakups language mbPaymentCharge
    pure (offers, estimates')
  let vehicleServiceTierOrderConfig = maybe [] (.userServiceTierOrderConfig) mbRiderConfig
      defaultServiceTierOrderConfig = maybe [] (.defaultServiceTierOrderConfig) mbRiderConfig
      specialLocationTierOrderConfig = getSpecialLocationTierOrder searchRequest.discoveredSpecialLocationId mbRiderConfig
      mbUserConfig = if null specialLocationTierOrderConfig then mostFrequentVehicleCategoryConfig mostFrequentVehicleCategory vehicleServiceTierOrderConfig else specialLocationTierOrderConfig
      estimates = estimatesSorting estimates' mbUserConfig defaultServiceTierOrderConfig
      sortedQuotes = quotesSorting offers mbUserConfig defaultServiceTierOrderConfig
  return $
    GetQuotesRes
      { fromLocation = DL.makeLocationAPIEntity searchRequest.fromLocation,
        toLocation = DL.makeLocationAPIEntity <$> searchRequest.toLocation,
        stops = DL.makeLocationAPIEntity <$> searchRequest.stops,
        quotes = sortedQuotes,
        estimates,
        paymentMethods = [],
        allJourneysLoaded = fromMaybe False searchRequest.allJourneysLoaded,
        journey = journeyData,
        -- Filled in by the caller: the sync path passes it inline, the polling path reads
        -- it from the shadow search. See loadSuggestedEstimates.
        suggestedEstimates = Nothing,
        alternateSuggestions = Nothing
      }

-- | The better-route-point suggestion for a search, if a shadow search was created for it
-- and the BPP has answered. Absent is the normal case.
-- | Absent when the operating city loads suggestions asynchronously: there is then no shape
-- priced inline, and every one of them -- the default included -- is answered by
-- 'loadAlternateSuggestions' instead.
loadSuggestedEstimates :: Maybe DRC.RiderConfig -> SSR.SearchRequest -> Maybe DMPMExtra.PaymentInstrument -> Flow (Maybe SuggestedEstimates)
loadSuggestedEstimates mbRiderConfig searchRequest mbPaymentInstrument
  | maybe False (fromMaybe False . (.betterPointLoadSuggestionsAsync)) mbRiderConfig = pure Nothing
  -- The overwhelmingly common case: no suggestion was ever found for this search, and the
  -- flag on the row we already hold says so. A shadow never has a shadow of its own, so it
  -- is out too -- either way, no lookup.
  | searchRequest.hasBetterPointSuggestion /= Just True = pure Nothing
  | isJust searchRequest.parentSearchRequestId = pure Nothing
  | otherwise =
    BRPC.getSuggestedSearchCtx searchRequest.id >>= \case
      Nothing -> pure Nothing
      Just ctx -> runMaybeT $ do
        -- The shadow is named by the context, never searched for: all of a search's shadows
        -- share the parent's 'createdAt', so any ordering over them picks an arbitrary one,
        -- and the customer is shown a shape that was not the one we chose for them.
        inlineSearchId <- MaybeT $ pure ctx.inlineSearchId
        shadow <- MaybeT $ QSR.findById inlineSearchId
        shadowEstimates <- lift $ QEstimate.findAllBySRId shadow.id
        -- Geometry only: the alternates' fares are still being fetched in the background,
        -- and are collected separately through 'loadAlternateSuggestions'.
        MaybeT $ mkSuggestedEstimates shadow shadowEstimates (mkSuggestedOption <$> ctx.alternates) mbPaymentInstrument

-- | Renders a shadow search's estimates for the customer. Takes the shadow search request
-- itself, since that is what carries the moved pickup/drop and the saving.
mkSuggestedEstimates :: SSR.SearchRequest -> [DEstimate.Estimate] -> [SuggestedOption] -> Maybe DMPMExtra.PaymentInstrument -> Flow (Maybe SuggestedEstimates)
mkSuggestedEstimates shadow estimateList alternatives mbPaymentInstrument = do
  -- Nothing to suggest without both a priced estimate and a saving to justify the walk.
  case (nonEmpty estimateList, shadow.betterPointRideDistanceSaved) of
    (Just _, Just rideDistanceSaved) -> do
      person <- QP.findById shadow.riderId >>= fromMaybeM (PersonDoesNotExist shadow.riderId.getId)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = shadow.merchantOperatingCityId.getId}) Nothing
      let enableRideHailingOffers = maybe False (.enableRideHailingOffers) riderConfig
          isReferredRide = isJust shadow.driverIdentifier
          language = fromMaybe Lang.ENGLISH person.language
      providerLookup <- buildProviderLookup estimateList []
      mbPaymentCharge <- Settlement.resolvePaymentChargeDetails shadow.merchantOperatingCityId (Just (fromMaybe DMPMExtra.Cash mbPaymentInstrument))
      apiEstimates <- getEstimates shadow enableRideHailingOffers isReferredRide providerLookup estimateList HM.empty language mbPaymentCharge
      pure . Just $
        SuggestedEstimates
          { searchId = shadow.id,
            kind = betterPointKind shadow.betterPointWalkToPickup shadow.betterPointWalkFromDrop,
            estimates = apiEstimates,
            -- Only the end that actually moved gets a location; the other is unchanged from
            -- what the customer entered, so repeating it would imply a walk that isn't there.
            suggestedPickup = DL.makeLocationAPIEntity shadow.fromLocation <$ shadow.betterPointWalkToPickup,
            suggestedDrop = shadow.betterPointWalkFromDrop >> (DL.makeLocationAPIEntity <$> shadow.toLocation),
            walkDistanceToPickup = shadow.betterPointWalkToPickup,
            walkDistanceFromDrop = shadow.betterPointWalkFromDrop,
            rideDistanceSaved,
            alternatives
          }
    _ -> pure Nothing

-- | The shape a shadow describes, read back off the walk distances. 'buildShadowSearchRes'
-- sets each of those from the matching end of the 'BRP.BetterRoute', so this recovers the
-- kind exactly rather than guessing at it.
betterPointKind :: Maybe Meters -> Maybe Meters -> Maybe BRP.BetterPointKind
betterPointKind mbWalkToPickup mbWalkFromDrop = case (mbWalkToPickup, mbWalkFromDrop) of
  (Just _, Just _) -> Just BRP.BOTH
  (Just _, Nothing) -> Just BRP.PICKUP
  (Nothing, Just _) -> Just BRP.DROP
  (Nothing, Nothing) -> Nothing

-- | The fares for the alternate shapes, as far as they have arrived.
--
-- Their shadow searches were created and dispatched during /rideSearch and never waited
-- on, so this rides along on the results poll: an alternate the provider has not answered
-- for yet is simply absent, and 'allLoaded' stays False until every one of them is in.
--
-- 'Nothing' means no shape was ever offered for this search, so nothing is coming and
-- there is nothing to poll for -- the same thing an absent 'suggestedEstimates' says.
loadAlternateSuggestions :: SSR.SearchRequest -> Maybe DMPMExtra.PaymentInstrument -> Flow (Maybe AlternateSuggestionsRes)
loadAlternateSuggestions parent _
  | parent.hasBetterPointSuggestion /= Just True = pure Nothing
  -- A shadow built by /rideSearch/suggestedFare copies the parent row after the flag was
  -- set, so it inherits it; it has no shapes of its own.
  | isJust parent.parentSearchRequestId = pure Nothing
loadAlternateSuggestions parent mbPaymentInstrument = do
  BRPC.getSuggestedSearchCtx parent.id >>= \case
    Nothing -> do
      dispatched <- BRPC.alternatesDispatched parent.id
      now <- getCurrentTime
      pure . Just $ AlternateSuggestionsRes {alternates = [], allLoaded = dispatched || parent.validTill < now}
    Just ctx -> do
      resolved <- forM ctx.alternates $ \alternate -> runMaybeT $ do
        shadow <- MaybeT $ QSR.findById alternate.searchId
        estimateList <- lift $ QEstimate.findAllBySRId shadow.id
        MaybeT $ mkAlternateSuggestion shadow alternate.route alternate.isDefault estimateList mbPaymentInstrument
      -- Settled either because every shape came back with a fare, or because the background
      -- pass has finished and whatever is missing is not coming.
      dispatched <- BRPC.alternatesDispatched parent.id
      let loaded = catMaybes resolved
      pure . Just $
        AlternateSuggestionsRes
          { alternates = loaded,
            allLoaded = dispatched || length loaded == length ctx.alternates
          }

mkAlternateSuggestion :: SSR.SearchRequest -> BRP.BetterRoute -> Bool -> [DEstimate.Estimate] -> Maybe DMPMExtra.PaymentInstrument -> Flow (Maybe AlternateSuggestion)
mkAlternateSuggestion shadow route isDefault estimateList mbPaymentInstrument =
  case (nonEmpty estimateList, shadow.betterPointRideDistanceSaved) of
    (Just _, Just rideDistanceSaved) -> do
      person <- QP.findById shadow.riderId >>= fromMaybeM (PersonDoesNotExist shadow.riderId.getId)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = shadow.merchantOperatingCityId.getId}) Nothing
      let enableRideHailingOffers = maybe False (.enableRideHailingOffers) riderConfig
          isReferredRide = isJust shadow.driverIdentifier
          language = fromMaybe Lang.ENGLISH person.language
      providerLookup <- buildProviderLookup estimateList []
      mbPaymentCharge <- Settlement.resolvePaymentChargeDetails shadow.merchantOperatingCityId (Just (fromMaybe DMPMExtra.Cash mbPaymentInstrument))
      apiEstimates <- getEstimates shadow enableRideHailingOffers isReferredRide providerLookup estimateList HM.empty language mbPaymentCharge
      pure . Just $
        AlternateSuggestion
          { searchId = shadow.id,
            kind = route.kind,
            isDefault,
            estimates = apiEstimates,
            suggestedPickup = DL.makeLocationAPIEntity shadow.fromLocation <$ shadow.betterPointWalkToPickup,
            suggestedDrop = shadow.betterPointWalkFromDrop >> (DL.makeLocationAPIEntity <$> shadow.toLocation),
            walkDistanceToPickup = shadow.betterPointWalkToPickup,
            walkDistanceFromDrop = shadow.betterPointWalkFromDrop,
            rideDistanceSaved
          }
    _ -> pure Nothing

processActiveBooking :: (CacheFlow m r, HasField "shortDurationRetryCfg" r RetryCfg, HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl], HasFlowEnv m r '["nwAddress" ::: BaseUrl], EsqDBReplicaFlow m r, EncFlow m r, EsqDBFlow m r, HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools], HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig], HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl]) => Booking -> Maybe Bool -> CancellationStage -> m ()
processActiveBooking booking mbIsDashBoardRequest cancellationStage = do
  -- Allow multiple bookings only if request is coming from dashboard
  unless (mbIsDashBoardRequest == Just True || booking.isDashboardRequest == Just True) $ do
    mbRide <- QRide.findActiveByRBId booking.id
    case mbRide of
      Just ride -> do
        unless (ride.status == DRide.UPCOMING) $ throwError (InvalidRequest "ACTIVE_BOOKING_ALREADY_PRESENT")
      Nothing -> do
        now <- getCurrentTime
        if addUTCTime 900 booking.startTime < now || not (isRentalOrInterCity booking.bookingDetails || booking.isScheduled) || (addUTCTime 120 booking.startTime < now && isHighPriorityBooking booking.bookingDetails)
          then do
            let cancelReq =
                  DCancel.CancelReq
                    { reasonCode = CancellationReasonCode "Active booking",
                      reasonStage = cancellationStage,
                      additionalInfo = Nothing,
                      reallocate = Nothing,
                      blockOnCancellationRate = Nothing,
                      abortPaytmEdc = Nothing
                    }
            fork "active booking processing" $ do
              dCancelRes <- DCancel.cancel booking Nothing cancelReq SBCR.ByApplication
              void . withShortRetry $ CallBPP.cancelV2 booking.merchantId dCancelRes.bppUrl =<< CancelACL.buildCancelReqV2 dCancelRes Nothing
          else throwError (InvalidRequest "ACTIVE_BOOKING_ALREADY_PRESENT")

isRentalOrInterCity :: DBooking.BookingDetails -> Bool
isRentalOrInterCity bookingDetails = case bookingDetails of
  DBooking.RentalDetails _ -> True
  DBooking.InterCityDetails _ -> True
  _ -> False

isHighPriorityBooking :: DBooking.BookingDetails -> Bool
isHighPriorityBooking bookingDetails = case bookingDetails of
  DBooking.AmbulanceDetails _ -> True
  _ -> False

-- | Resolve BppDetails + isValueAddNP per unique providerId across the
-- estimates and quotes lists. One Redis hit per (providerId × source) instead
-- of one per quote/estimate.
buildProviderLookup ::
  [DEstimate.Estimate] ->
  [SQuote.Quote] ->
  Flow (HM.HashMap Text (BppDetails, Bool))
buildProviderLookup estimateList quoteList = do
  let uniqProviderIds = nub $ ((.providerId) <$> estimateList) <> ((.providerId) <$> quoteList)
  entries <- forM uniqProviderIds $ \bppId -> do
    bpp <- CQBPP.findBySubscriberIdAndDomain bppId Context.MOBILITY >>= fromMaybeM (InternalError $ "BPP details not found for providerId:-" <> bppId <> "and domain:-" <> show Context.MOBILITY)
    v <- CQVAN.isValueAddNP bppId
    pure (bppId, (bpp, v))
  pure $ HM.fromList entries

lookupProvider :: HM.HashMap Text (BppDetails, Bool) -> Text -> Flow (BppDetails, Bool)
lookupProvider providerLookup bppId =
  case HM.lookup bppId providerLookup of
    Just v -> pure v
    Nothing -> throwError $ InternalError $ "BPP details not found for providerId:-" <> bppId

getOffers :: SSR.SearchRequest -> Bool -> HM.HashMap Text (BppDetails, Bool) -> [SQuote.Quote] -> HM.HashMap Text [DFareBreakup.FareBreakup] -> Lang.Language -> Maybe PaymentCharge.PaymentChargeDetails -> Flow [OfferRes]
getOffers searchRequest enableRideHailingOffers providerLookup quoteList0 knownFareBreakups language mbPaymentCharge = do
  logDebug $ "search Request is : " <> show searchRequest
  let quoteList = case searchRequest.toLocation of
        Just _ -> sortByNearestDriverDistance quoteList0
        Nothing -> sortByEstimatedFare quoteList0
  logDebug $ "quotes are :-" <> show quoteList
  (bppDetailList, isValueAddNPList) <- unzip <$> forM quoteList (\q -> lookupProvider providerLookup q.providerId)
  quoteEntities <- mkQuoteAPIEntitiesWithOffers searchRequest enableRideHailingOffers quoteList knownFareBreakups bppDetailList isValueAddNPList language mbPaymentCharge
  let quotes = case searchRequest.toLocation of
        Just _ ->
          case searchRequest.riderPreferredOption of
            DRPO.Rental -> OnRentalCab <$> quoteEntities
            _ -> OnDemandCab <$> quoteEntities
        Nothing ->
          case searchRequest.isMeterRideSearch of
            Just True -> OnMeterRide <$> quoteEntities
            _ -> OnRentalCab <$> quoteEntities
  return . sortBy (compare `on` offerCreationTime) $ quotes

mkQuoteAPIEntitiesWithOffers ::
  SSR.SearchRequest ->
  Bool ->
  [SQuote.Quote] ->
  HM.HashMap Text [DFareBreakup.FareBreakup] ->
  [BppDetails] ->
  [Bool] ->
  Lang.Language ->
  Maybe PaymentCharge.PaymentChargeDetails ->
  Flow [QuoteAPIEntity]
mkQuoteAPIEntitiesWithOffers searchReq enableRideHailingOffers quoteList knownFareBreakups bppDetailList isValueAddNPList language mbPaymentCharge = do
  quotesWithBreakups <- forM quoteList $ \q -> (\fareBreakups -> (q, fareBreakups)) <$> knownOrStoredFareBreakups knownFareBreakups q.id.getId DFareBreakup.QUOTE
  let quoteEntitiesWithCtx =
        zip
          (zipWith3 (makeQuoteAPIEntity mbPaymentCharge) quoteList bppDetailList isValueAddNPList)
          ( quotesWithBreakups <&> \(q, fareBreakups) ->
              let (mbBreakup, offerBaseAmount) = SOffer.offerFareCtx q.fareSettlementType q.estimatedFare.amount fareBreakups
                  offerBasePrice = mkPrice (Just q.estimatedFare.currency) offerBaseAmount
               in (show q.vehicleServiceTierType, mbBreakup, offerBasePrice)
          )
      products = map (\(_, (productId, mbBreakup, price)) -> (productId, price, SOffer.chargesOutsideOffer mbBreakup)) quoteEntitiesWithCtx
  productOffers <-
    -- No products means no basket to price, and the response is only ever read back by
    -- productId, so the provider can have nothing to say. Skipping saves a full round trip
    -- on every search that returns estimates but no quotes (the common on-demand case).
    if enableRideHailingOffers && not (null products)
      then
        withTryCatch
          "getOffers:offerListWithBasket"
          (SOffer.offerListWithBasket searchReq.merchantId searchReq.riderId searchReq.merchantOperatingCityId DOrder.RideHailing products [] quoteList Nothing Nothing (Just searchReq) Nothing)
          >>= \case
            Left _ -> pure []
            Right r -> pure r
      else pure []
  let offerMap = Map.fromList productOffers
  -- The rules depend only on the city, so fetch them once for the whole search, and only when some product has offers.
  cumulativeLogics <- if Map.null offerMap then pure [] else SOffer.getCumulativeOfferLogics searchReq.merchantOperatingCityId
  forM quoteEntitiesWithCtx $ \(quoteEntity, (productId, mbBreakup, _)) -> do
    mbOffer <- case Map.lookup productId offerMap of
      Nothing -> pure Nothing
      Just resp -> SOffer.mkCumulativeOfferRespWithLogics cumulativeLogics searchReq.merchantOperatingCityId resp [] mbBreakup Nothing Nothing
    serviceTierName <- traverse (\text -> fromMaybe text . storedText <$> findServiceTierText searchReq.merchantOperatingCityId language (ServiceTier_Name quoteEntity.vehicleVariant) text) quoteEntity.serviceTierName
    serviceTierShortDesc <- traverse (\text -> fromMaybe text . storedText <$> findServiceTierText searchReq.merchantOperatingCityId language (ServiceTier_ShortDescription quoteEntity.vehicleVariant) text) quoteEntity.serviceTierShortDesc
    let grossOffer offer = let gross = Settlement.grossTotalTaxInclusive mbPaymentCharge offer.postOfferAmount in offer {SOffer.postOfferAmount = gross, SOffer.estimatedPostOfferAmount = gross}
        displayedOffers = case DTrip.tripCategoryToPricingPolicy <$> quoteEntity.tripCategory of
          Just DTrip.EstimateBased {} -> mbOffer
          _ -> (\offers -> offers {CumulativeOfferResp.offerListResp = map grossOffer offers.offerListResp}) <$> mbOffer
    pure quoteEntity {customerOffers = displayedOffers, SharedLogic.Quote.serviceTierName = serviceTierName, SharedLogic.Quote.serviceTierShortDesc = serviceTierShortDesc}

sortByNearestDriverDistance :: [SQuote.Quote] -> [SQuote.Quote]
sortByNearestDriverDistance = sortBy (compare `on` getMbDistanceToNearestDriver)
  where
    getMbDistanceToNearestDriver quote =
      case quote.quoteDetails of
        SQuote.MeterRideDetails _ -> Nothing
        SQuote.OneWayDetails details -> Just details.distanceToNearestDriver
        SQuote.AmbulanceDetails details -> details.distanceToPickup
        SQuote.DeliveryDetails details -> details.distanceToPickup
        SQuote.RentalDetails _ -> Nothing
        -- No nearest-driver-distance concept tracked for EasyBooking quotes, same as Rental.
        SQuote.EasyBookingDetails _ -> Nothing
        SQuote.DriverOfferDetails details -> details.distanceToPickup
        SQuote.OneWaySpecialZoneDetails _ -> Just $ Distance 0 Meter
        SQuote.InterCityDetails _ -> Just $ Distance 0 Meter

offerCreationTime :: OfferRes -> UTCTime
offerCreationTime (OnDemandCab QuoteAPIEntity {createdAt}) = createdAt
offerCreationTime (Metro Metro.MetroOffer {createdAt}) = createdAt
offerCreationTime (OnRentalCab QuoteAPIEntity {createdAt}) = createdAt
offerCreationTime (PublicTransport PublicTransportQuote {createdAt}) = createdAt
offerCreationTime (OnMeterRide QuoteAPIEntity {createdAt}) = createdAt

-- | Fare breakups the caller already holds (sync search), else the stored fare_breakup_info row.
knownOrStoredFareBreakups :: HM.HashMap Text [DFareBreakup.FareBreakup] -> Text -> DFareBreakup.FareBreakupEntityType -> Flow [DFareBreakup.FareBreakup]
knownOrStoredFareBreakups known entityId entityType =
  maybe (SFareBreakupInfo.getFareBreakupsWithFallback entityId entityType (pure [])) pure (HM.lookup entityId known)

getEstimates :: SSR.SearchRequest -> Bool -> Bool -> HM.HashMap Text (BppDetails, Bool) -> [DEstimate.Estimate] -> HM.HashMap Text [DFareBreakup.FareBreakup] -> Lang.Language -> Maybe PaymentCharge.PaymentChargeDetails -> Flow [UEstimate.EstimateAPIEntity]
getEstimates searchRequest _enableRideHailingOffers isReferredRide providerLookup estimateList knownFareBreakups language mbPaymentCharge = do
  let sortedEstimates = sortByEstimatedFare estimateList
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = searchRequest.merchantOperatingCityId.getId}) Nothing
  estimatesWithCtx <- forM sortedEstimates $ \e -> do
    fareBreakups <- knownOrStoredFareBreakups knownFareBreakups e.id.getId DFareBreakup.ESTIMATE
    let (mbBreakup, offerBaseAmount) = SOffer.offerFareCtx e.fareSettlementType e.estimatedFare.amount fareBreakups
        offerBasePrice = mkPrice (Just e.estimatedFare.currency) offerBaseAmount
    pure (e, mbBreakup, offerBasePrice)
  let enableRideHailingOffers = maybe False (.enableRideHailingOffers) riderConfig
      products = map (\(e, mbBreakup, price) -> (show e.vehicleServiceTierType, price, SOffer.chargesOutsideOffer mbBreakup)) estimatesWithCtx
  productOffers <-
    -- Same as the quotes path: an empty basket can only come back empty.
    if enableRideHailingOffers && not (null products)
      then
        withTryCatch
          "getEstimates:offerListWithBasket"
          (SOffer.offerListWithBasket searchRequest.merchantId searchRequest.riderId searchRequest.merchantOperatingCityId DOrder.RideHailing products sortedEstimates [] Nothing Nothing (Just searchRequest) Nothing)
          >>= \case
            Left _ -> pure []
            Right r -> pure r
      else pure []
  let offerMap = Map.fromList productOffers
  -- The rules depend only on the city, so fetch them once for the whole search, and only when some product has offers.
  cumulativeLogics <- if Map.null offerMap then pure [] else SOffer.getCumulativeOfferLogics searchRequest.merchantOperatingCityId
  estimates <- forM estimatesWithCtx $ \(estimate, mbBreakup, _) -> do
    let mbOfferResp = Map.lookup (show estimate.vehicleServiceTierType) offerMap
    mbOffer <- case mbOfferResp of
      Nothing -> pure Nothing
      Just resp -> SOffer.mkCumulativeOfferRespWithLogics cumulativeLogics searchRequest.merchantOperatingCityId resp [] mbBreakup Nothing Nothing
    (bppDetails, valueAddNP) <- lookupProvider providerLookup estimate.providerId
    apiEntity <- UEstimate.mkEstimateAPIEntity isReferredRide mbOffer mbPaymentCharge bppDetails valueAddNP estimate
    serviceTierName <- traverse (\text -> fromMaybe text . storedText <$> findServiceTierText searchRequest.merchantOperatingCityId language (ServiceTier_Name estimate.vehicleServiceTierType) text) apiEntity.serviceTierName
    serviceTierShortDesc <- traverse (\text -> fromMaybe text . storedText <$> findServiceTierText searchRequest.merchantOperatingCityId language (ServiceTier_ShortDescription estimate.vehicleServiceTierType) text) apiEntity.serviceTierShortDesc
    pure apiEntity {UEstimate.serviceTierName = serviceTierName, UEstimate.serviceTierShortDesc = serviceTierShortDesc}
  return . sortBy (compare `on` (.createdAt)) $ estimates

sortByEstimatedFare :: (HasField "estimatedFare" r Price) => [r] -> [r]
sortByEstimatedFare resultList = do
  let sortFunc = compare `on` (.estimatedFare.amount)
  sortBy sortFunc resultList

getJourneys :: SSR.SearchRequest -> Maybe Bool -> Flow (Maybe [JourneyData])
getJourneys searchRequest hasMultimodalSearch = do
  case hasMultimodalSearch of
    Just True -> do
      allJourneys :: [DJ.Journey] <- QJourney.findBySearchId searchRequest.id.getId
      fareStates <- JM.getJourneysFirstFareStates searchRequest.id
      pollTime <- getCurrentTime
      void $
        forM (JM.journeysFirstStuckJourneyIds pollTime fareStates allJourneys) $ \stuckJourneyId ->
          fork "journeysFirst stuck pricing" $ JM.priceJourneysFirstJourney searchRequest.id stuckJourneyId
      let visibleJourneys = filter (isJourneyVisible fareStates) allJourneys
      journeyData <- mapConcurrentlyInChunks maxConcurrentJourneyDataBuilds "getJourneys:buildJourneyData" (\journey -> buildJourneyData (lookup journey.id.getId fareStates) journey) visibleJourneys
      return . Just $ sortOn (.relevanceScore) journeyData
    _ -> return Nothing
  where
    isJourneyVisible :: [(Text, Fields.JourneyFareState)] -> DJ.Journey -> Bool
    isJourneyVisible fareStates journey =
      case lookup journey.id.getId fareStates of
        Just fareState -> fareState.fareStatus /= Fields.FARE_UNAVAILABLE || fareState.keepVisible
        Nothing -> True
    buildJourneyData :: Maybe Fields.JourneyFareState -> DJ.Journey -> Flow JourneyData
    buildJourneyData mbFareState journey = do
      legsInfo <- JMU.measureLatency (JM.getAllLegsInfoWithoutSearch searchRequest.riderId journey.id) "getJourneys legsInfo"
      legs <- JMU.measureLatency (QJourneyLeg.getJourneyLegs journey.id) "getJourneys getJourneyLegs"
      mbLegsRouteInfo <- forM mbFareState $ \_ -> JMU.measureLatency (JM.getJourneyLegsRouteInfo legs) "getJourneys legsRouteInfo"
      return $ mkJourneyData ((.fareStatus) <$> mbFareState) mbLegsRouteInfo legsInfo journey legs

maxConcurrentJourneyDataBuilds :: Int
maxConcurrentJourneyDataBuilds = 4

mkJourneyData :: Maybe Fields.JourneyFareStatus -> Maybe (Map.Map (Id DJL.JourneyLeg) [Fields.LegRouteInfo]) -> [Fields.LegInfo] -> DJ.Journey -> [DJL.JourneyLeg] -> JourneyData
mkJourneyData mbFareStatus mbLegsRouteInfo legsInfo journey legs =
  let displayField :: Maybe a -> Maybe a
      displayField value = if isJust mbLegsRouteInfo then value else Nothing
      journeyLegs =
        map
          ( \journeyLeg ->
              let legInfo = find (\leg -> Just leg.searchId == journeyLeg.legSearchId) legsInfo
               in JourneyLeg
                    { journeyLegOrder = journeyLeg.sequenceNumber,
                      journeyMode = journeyLeg.mode,
                      journeyLegId = journeyLeg.id,
                      fromLatLong = LatLong {lat = journeyLeg.startLocation.latitude, lon = journeyLeg.startLocation.longitude},
                      toLatLong = LatLong {lat = journeyLeg.endLocation.latitude, lon = journeyLeg.endLocation.longitude},
                      fromStationCode = journeyLeg.fromStopDetails >>= (.stopCode),
                      toStationCode = journeyLeg.toStopDetails >>= (.stopCode),
                      color = listToMaybe $ catMaybes $ map (.routeShortName) journeyLeg.routeDetails,
                      colorCode = listToMaybe $ catMaybes $ map (.routeColorCode) journeyLeg.routeDetails,
                      routeDetails = map mkRouteDetail journeyLeg.routeDetails,
                      duration = journeyLeg.duration,
                      liveVehicleAvailableServiceTypes = journeyLeg.liveVehicleAvailableServiceTypes,
                      distance = journeyLeg.distance,
                      estimatedMinFare = (legInfo >>= (.estimatedMinFare) <&> (.amount)) <|> journeyLeg.estimatedMinFare,
                      estimatedMaxFare = (legInfo >>= (.estimatedMaxFare) <&> (.amount)) <|> journeyLeg.estimatedMaxFare,
                      validTill = legInfo >>= (.validTill),
                      fromStopName = displayField (journeyLeg.fromStopDetails >>= (.name)),
                      toStopName = displayField (journeyLeg.toStopDetails >>= (.name)),
                      departureTime = displayField journeyLeg.fromDepartureTime,
                      routeInfo = mbLegsRouteInfo >>= Map.lookup journeyLeg.id
                    }
          )
          legs
      estimatedMinFare = sum $ mapMaybe (.estimatedMinFare) journeyLegs
      estimatedMaxFare = sum $ mapMaybe (.estimatedMaxFare) journeyLegs
   in JourneyData
        { totalMinFare = estimatedMinFare,
          totalMaxFare = estimatedMaxFare,
          modes = journey.modes,
          journeyLegs = sortOn (.journeyLegOrder) journeyLegs,
          startTime = journey.startTime,
          endTime = journey.endTime,
          journeyId = journey.id,
          duration = journey.estimatedDuration,
          distance = journey.estimatedDistance,
          relevanceScore = fromMaybe 1 journey.relevanceScore, -- 1 is the max possible score.
          hasPreferredServiceTier = journey.hasPreferredServiceTier,
          hasPreferredTransitModes = journey.hasPreferredTransitModes,
          fareStatus = mbFareStatus
        }

getSpecialLocationTierOrder :: Maybe Text -> Maybe DRC.RiderConfig -> [DVST.ServiceTierType]
getSpecialLocationTierOrder Nothing _ = []
getSpecialLocationTierOrder (Just specialLocId) mbRiderConfig = fromMaybe [] $ do
  riderConfig <- mbRiderConfig
  configs <- riderConfig.specialLocationTierOrderConfig
  config <- find (\c -> c.specialLocationId == specialLocId) configs
  return config.orderArray

mostFrequentVehicleCategoryConfig :: Maybe DVST.ServiceTierType -> [VehicleServiceTierOrderConfig] -> [DVST.ServiceTierType]
mostFrequentVehicleCategoryConfig Nothing _ = []
mostFrequentVehicleCategoryConfig (Just vehicleServiceTier) configs =
  maybe [] (.orderArray) $ find (\v -> v.vehicle == vehicleServiceTier) configs

-- Sorting function
estimatesSorting :: [UEstimate.EstimateAPIEntity] -> [DVST.ServiceTierType] -> [DVST.ServiceTierType] -> [UEstimate.EstimateAPIEntity]
estimatesSorting list userOrder defaultOrder =
  let order = if null userOrder then defaultOrder else userOrder
   in sortBy (comparing (\estimate -> vehicleOrderIndex order estimate.serviceTierType)) list

quotesSorting :: [OfferRes] -> [DVST.ServiceTierType] -> [DVST.ServiceTierType] -> [OfferRes]
quotesSorting list userOrder defaultOrder =
  let order = if null userOrder then defaultOrder else userOrder
   in sortBy (comparing (offerVehicleOrderIndex order)) list
  where
    offerVehicleOrderIndex o = \case
      OnDemandCab q -> vehicleOrderIndex o q.vehicleVariant
      OnRentalCab q -> vehicleOrderIndex o q.vehicleVariant
      OnMeterRide q -> vehicleOrderIndex o q.vehicleVariant
      Metro _ -> maxBound
      PublicTransport _ -> maxBound

vehicleOrderIndex :: [DVST.ServiceTierType] -> DVST.ServiceTierType -> Int
vehicleOrderIndex order v =
  case lookup v (zip order [0 ..]) of
    Just idx -> idx
    Nothing -> maxBound
