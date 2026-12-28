{-# OPTIONS_GHC -Wno-orphans #-}

module SharedLogic.Offer
  ( module SharedLogic.Offer,
    module Reexport,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Geohash as Geohash
import qualified Data.Text as T
import Data.Time (utctDay)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Estimate as DEstimate
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.OfferEntity as DOfferEntity
import qualified Domain.Types.PayoutConfig as Fields
import qualified Domain.Types.Person as Person
import qualified Domain.Types.PersonStats as DPS
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SearchRequest as SSR
import qualified Domain.Types.ServiceTierType as DVST
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import qualified Domain.Types.VehicleVariant as DV
import qualified Domain.Types.Yudhishthira as Y
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Encryption as Fields
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.Payment.Interface.Types as Payment
import Kernel.External.Types (Language (ENGLISH), SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config
import Kernel.Storage.Esqueleto.Config
import qualified Kernel.Storage.InMem as IM
import Kernel.Types.CacheFlow
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTime)
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import Lib.IncentiveJourney.JsonLogic (collectVarNames)
import qualified Lib.JourneyModule.Types as JL
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Payment.Domain.Types.OfferStats as DOfferStats
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.PersonDailyOfferStats as DPDOS
import qualified Lib.Payment.Offer.Counters as Counters
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified Lib.Payment.Storage.Queries.Offer as QOffer
import qualified Lib.Payment.Storage.Queries.OfferStats as QOfferStats
import qualified Lib.Payment.Storage.Queries.PersonDailyOfferStats as QPersonDailyOfferStats
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Lib.Types.SpecialLocation as SL
import Lib.Yudhishthira.Storage.Beam.BeamFlow
import qualified Lib.Yudhishthira.Tools.DebugLog as LYDL
import qualified Lib.Yudhishthira.Tools.Utils as LYTUtils
import qualified Lib.Yudhishthira.Types as LYT
import qualified Lib.Yudhishthira.TypesTH as YTH
import SharedLogic.JobScheduler (ExecuteCashRideCashbackPayoutJobData (..), RiderJobType (..))
import SharedLogic.OfferTypes as Reexport
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.Payment ()
import Storage.Beam.SpecialZone ()
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.BookingExtra as QBooking
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.OfferEntity as QOfferEntity
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PersonStats as QPersonStats
import qualified Storage.Queries.RideExtra as QRide
import qualified Storage.Queries.SearchRequestExtra as QSearchRequest
import qualified Storage.Queries.Transformers.Booking as TBooking
import qualified Tools.DynamicLogic as TDL
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Payment as TPayment

data CumulativeOfferRespI = CumulativeOfferRespI
  { offerTitle :: Text,
    offerDescription :: Text,
    offerSponsoredBy :: [Text],
    offerIds :: [Text],
    offerListResp :: Payment.OfferListResp,
    metadata :: Maybe A.Value,
    promoCard :: Maybe PromoCard,
    greetingLottieUrl :: Maybe Text,
    selectedOffers :: Maybe [PolicySelectedOffer]
  }
  deriving (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PolicySelectedOffer = PolicySelectedOffer
  { offerId :: Text
  }
  deriving (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CumulativeOfferReq = CumulativeOfferReq
  { offerListResp :: Payment.OfferListResp,
    extraParams :: [JL.LegInfo],
    offerSegment :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data OffersFraudChecksReq = OffersFraudChecksReq
  { offerListResp :: Payment.OfferListResp,
    ride :: Maybe Y.RideData,
    booking :: Maybe Y.BookingData,
    searchReq :: Maybe Y.SearchRequestData,
    isMultipleOrNoDeviceIdExist :: Maybe Bool,
    isDriverNumberSameAsCustomer :: Bool,
    personOfferStats :: [DOfferStats.OfferStats],
    personStats :: Maybe DPS.PersonStats,
    hasTakenValidRide :: Bool,
    totalRidesCount :: Maybe Int
  }
  deriving (Generic, Show)
  deriving anyclass (ToJSON, FromJSON)

data OffersFraudChecksResp = OffersFraudChecksResp
  { offerListResp :: Payment.OfferListResp,
    failureReason :: Maybe Text
  }
  deriving (Generic, Show)
  deriving anyclass (FromJSON, ToJSON)

data OffersRespAPIEntity = OffersRespAPIEntity
  { offers :: [OfferRespAPIEntity],
    totalAmountSaved :: HighPrecMoney,
    totalPostOfferAmount :: HighPrecMoney,
    totalAmountSavedV2 :: PriceAPIEntity,
    totalPostOfferAmountV2 :: PriceAPIEntity,
    estimatedTotalAmountSaved :: PriceAPIEntity,
    estimatedPostOfferAmount :: PriceAPIEntity
  }
  deriving (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OfferEligibilityInput = OfferEligibilityInput
  { personOfferStats :: [DOfferStats.OfferStats],
    staticPersonOfferStats :: [DOfferStats.OfferStats],
    deviceOfferStats :: [DOfferStats.OfferStats],
    personDailyOfferStats :: Maybe DPDOS.PersonDailyOfferStats,
    personStats :: Maybe DPS.PersonStats,
    serviceTierType :: Maybe Text,
    searchReq :: Maybe Y.SearchRequestData,
    hasTakenValidRide :: Bool,
    totalRidesCount :: Maybe Int,
    totalValidRidesCount :: Maybe Int,
    personTags :: [Text],
    -- set only on the estimate list / quote list, null at booking and ride end
    estimate :: Maybe Y.EstimateData,
    quote :: Maybe Y.QuoteData
  }
  deriving (Generic, Show, ToJSON, FromJSON)

$(YTH.generateGenericDefault ''OfferEligibilityInput)

-------------------------------------------------------------------------------------------------------
----------------------------------- Fetch Offers List With Caching ------------------------------------
-------------------------------------------------------------------------------------------------------
invalidateOfferListCache :: (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, EsqDBFlow m r) => Person.Person -> Id DMOC.MerchantOperatingCity -> Price -> m ()
invalidateOfferListCache person merchantOperatingCityId price = do
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOperatingCityId.getId)
  req <- mkOfferListReq person price
  let customerId = fromMaybe person.id.getId (req.customer <&> (.customerId))
      version = fromMaybe "N/A" riderConfig.offerListCacheVersion
  DPayment.invalidateOfferListCacheServiceForAllServiceTypes customerId version

offerListCache :: (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r) => Id Merchant.Merchant -> Id Person.Person -> Id DMOC.MerchantOperatingCity -> DOrder.PaymentServiceType -> Price -> Maybe Text -> m Payment.OfferListResp
offerListCache merchantId personId merchantOperatingCityId paymentServiceType price mbServiceTierType = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOperatingCityId.getId)
  req <- mkOfferListReq person price
  let customerId = fromMaybe person.id.getId (req.customer <&> (.customerId))
      version = fromMaybe "N/A" riderConfig.offerListCacheVersion
      rider = Counters.OfferRiderContext {personId = personId.getId, deviceId = person.deviceId, timeDiffFromUtc = riderConfig.timeDiffFromUtc, offerAlreadyChosen = False}
  useDomainOffers <- TPayment.useDomainOffers merchantId merchantOperatingCityId Nothing paymentServiceType
  autoApplyOfferCodes <- getAutoApplyOfferCodes person.customerNammaTags
  offerListResp <-
    if useDomainOffers
      then do
        let domainOfferCall = \_ -> do
              personOfferStats <- QOfferStats.findAllByEntityIdAndEntityType personId.getId DOfferStats.Person
              staticPersonOfferStats <- do
                personPhone <- mapM decrypt person.mobileNumber
                case personPhone of
                  Just phone -> do
                    staticId <- SLUtils.getStaticCustomerId person phone
                    if staticId /= personId.getId
                      then QOfferStats.findAllByEntityIdAndEntityType staticId DOfferStats.StaticPerson
                      else pure []
                  Nothing -> pure []
              deviceOfferStats <- case person.deviceId of
                Just did | not (T.null did) -> QOfferStats.findAllByEntityIdAndEntityType did DOfferStats.Device
                _ -> pure []
              -- offerStats <- QOfferStats.findAllByEntityIdAndEntityType offerId.getId DOfferStats.Offer
              today <- utctDay <$> getCurrentTime
              mbPersonDailyOfferStats <- QPersonDailyOfferStats.findByPersonIdAndDate personId.getId today
              mbPersonStats <- QPersonStats.findByPersonId personId
              eligibilityTags <- offerEligibilityTags person.customerNammaTags
              let domainContext =
                    Just $
                      A.toJSON
                        OfferEligibilityInput
                          { personOfferStats = personOfferStats,
                            staticPersonOfferStats = staticPersonOfferStats,
                            deviceOfferStats = deviceOfferStats,
                            personDailyOfferStats = mbPersonDailyOfferStats,
                            personStats = mbPersonStats,
                            serviceTierType = mbServiceTierType,
                            searchReq = Nothing,
                            hasTakenValidRide = person.hasTakenValidRide,
                            totalRidesCount = person.totalRidesCount,
                            totalValidRidesCount = person.totalValidRidesCount,
                            personTags = eligibilityTags,
                            estimate = Nothing,
                            quote = Nothing
                          }
              DPayment.listDomainOffers merchantId.getId merchantOperatingCityId.getId price.amount price.currency domainContext (Just rider)
        DPayment.offerListService customerId version paymentServiceType (6 * 3600) False domainOfferCall req
      else do
        let offerListCall = TPayment.offerList merchantId merchantOperatingCityId Nothing paymentServiceType (Just customerId) person.clientSdkVersion
        DPayment.offerListService customerId version paymentServiceType offerListCacheTtlSeconds True offerListCall req
  pure $ overrideOfferListRespAutoApply autoApplyOfferCodes offerListResp

-- | Cumulative offer for a display screen (journey info, FRFS search, passes),
--   with 'selectedOffer' filled when the policy picks an offer to show as a
--   struck-through fare.
--
--   The offer list is cached per (rider, payment type, segment), not per fare,
--   and fetched with the segment in udf2 as createOrder sends it. Only
--   order-level offers are shown, so the list does not depend on the product. An offer the
--   gateway left out at the fare the cache was filled at is not shown at other
--   fares either; the normal fare is shown and payment still applies it.
cumulativeOfferForDisplay ::
  (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, EsqDBFlow m r, BeamFlow m r, ClickhouseFlow m r) =>
  [A.Value] ->
  Id Merchant.Merchant ->
  Id Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  DOrder.PaymentServiceType ->
  -- | Single-ticket fare the offer list is fetched at.
  Price ->
  -- | Amount of the order on the screen (all selected tickets) to price the
  --   offer for; Nothing = no offered price ('selectedOffer' stays empty).
  Maybe HighPrecMoney ->
  -- | Offer segment, the same value createOrder sends as udf2.
  Maybe Text ->
  -- | Service tier for in-house (domain) offer rules; unused for gateway offers.
  Maybe Text ->
  [JL.LegInfo] ->
  OfferFareCtx ->
  m (Maybe CumulativeOfferResp)
cumulativeOfferForDisplay logics merchantId personId merchantOperatingCityId paymentServiceType price mbOrderAmount mbSegment mbDomainServiceTier legInfos mbFareCtx =
  fmap fst <$> cumulativeOfferForDisplayWithPricer logics merchantId personId merchantOperatingCityId paymentServiceType price mbOrderAmount mbSegment mbDomainServiceTier legInfos mbFareCtx

-- | Picks the policy's first offer that discounts an order of the given amount,
--   priced for it: lets one offer-list call price several quotes of a search.
type OfferPricer = HighPrecMoney -> Maybe SelectedOfferAPIEntity

-- | Same as 'cumulativeOfferForDisplay', plus the pricer for other order amounts.
cumulativeOfferForDisplayWithPricer ::
  (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, EsqDBFlow m r, BeamFlow m r, ClickhouseFlow m r) =>
  [A.Value] ->
  Id Merchant.Merchant ->
  Id Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  DOrder.PaymentServiceType ->
  -- | Single-ticket fare the offer list is fetched at.
  Price ->
  -- | Amount of the order on the screen (all selected tickets) to price the
  --   offer for; Nothing = no offered price ('selectedOffer' stays empty).
  Maybe HighPrecMoney ->
  -- | Offer segment, the same value createOrder sends as udf2.
  Maybe Text ->
  -- | Service tier for in-house (domain) offer rules; unused for gateway offers.
  Maybe Text ->
  [JL.LegInfo] ->
  OfferFareCtx ->
  m (Maybe (CumulativeOfferResp, OfferPricer))
cumulativeOfferForDisplayWithPricer logics merchantId personId merchantOperatingCityId paymentServiceType price mbOrderAmount mbSegment mbDomainServiceTier legInfos mbFareCtx = do
  let runPolicy offers = runCumulativeOfferPolicyWithPricer logics merchantOperatingCityId offers legInfos mbFareCtx mbSegment mbOrderAmount
  useDomainOffers <- TPayment.useDomainOffers merchantId merchantOperatingCityId Nothing paymentServiceType
  if useDomainOffers
    then do
      offers <- offerListCache merchantId personId merchantOperatingCityId paymentServiceType price mbDomainServiceTier
      runPolicy offers
    else do
      person <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOperatingCityId.getId)
      req <- mkSegmentOfferListReq person price mbSegment
      autoApplyOfferCodes <- getAutoApplyOfferCodes person.customerNammaTags
      let customerId = fromMaybe person.id.getId (req.customer <&> (.customerId))
          version = fromMaybe "N/A" riderConfig.offerListCacheVersion
          apiCall = TPayment.offerList merchantId merchantOperatingCityId Nothing paymentServiceType (Just customerId) person.clientSdkVersion
          withAutoApply = overrideOfferListRespAutoApply autoApplyOfferCodes
      offers <- withAutoApply <$> DPayment.segmentOfferListService customerId version paymentServiceType mbSegment offerListCacheTtlSeconds apiCall req
      runPolicy offers

offerListCacheTtlSeconds :: Int
offerListCacheTtlSeconds = 31 * 86400

type OfferFareCtx = Maybe (HighPrecMoney, [FB.BreakupLine])

offerFareCtx :: Maybe SL.FareSettlementType -> HighPrecMoney -> [DFareBreakup.FareBreakup] -> (OfferFareCtx, HighPrecMoney)
offerFareCtx mbFareSettlementType fare allFareBreakups
  | null fareBreakups = (Nothing, fare)
  | otherwise =
    let breakupLines = [FB.BreakupLine fb.description fb.amount.amount | fb <- fareBreakups]
     in (Just (fare, breakupLines), FB.discountableAmount fare breakupLines)
  where
    fareBreakups = FB.withoutBoothLines (SL.edcCollectsParking mbFareSettlementType) (.description) allFareBreakups

-- | What the rider pays on top of the discountable amount, as (charge code, amount): tolls, parking and other lines no offer discounts.
chargesOutsideOffer :: OfferFareCtx -> [(Text, HighPrecMoney)]
chargesOutsideOffer = maybe [] (\(_, breakupLines) -> mapMaybe (\line -> (\chargeCode -> (chargeCode, line.amount)) <$> FB.offerChargeCode line.title) breakupLines)

recomputePostOfferAmount ::
  (MonadFlow m) =>
  Maybe [Text] ->
  OfferFareCtx ->
  Payment.OfferResp ->
  m HighPrecMoney
recomputePostOfferAmount includedCharges mbCtx offer = case mbCtx of
  Just b
    | offer.discountAmount > 0 ->
      -- The payment charge is levied on what the rider actually pays, so it is
      -- re-priced on the post-discount fare rather than carried through or
      -- rescaled. This is why the saving exceeds the offer's face value, and it
      -- must match what the BPP captures.
      pure (fst b - uncurry (FB.clampOfferDiscount includedCharges) b offer.discountAmount)
    | otherwise ->
      pure (fst b)
  Nothing | offer.discountAmount > 0 -> do
    logWarning $
      "recomputePostOfferAmount: offer " <> offer.offerId
        <> " has discountAmount > 0 but no fare context was provided; "
        <> "falling back to finalOrderAmount (no VAT recompute)"
    pure offer.finalOrderAmount
  _ -> pure offer.finalOrderAmount

getSelectedOfferDetailsWithBasket ::
  (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, PaymentBeamFlow.BeamFlow m r) =>
  Id Merchant.Merchant ->
  Id Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  DOrder.PaymentServiceType ->
  Text ->
  Price ->
  Text ->
  Maybe [Text] ->
  OfferFareCtx ->
  Maybe DRide.Ride ->
  Maybe DRB.Booking ->
  Maybe OfferSearch ->
  m (Maybe (OfferRespAPIEntity, DPayment.ComputedOfferAmount))
getSelectedOfferDetailsWithBasket merchantId personId merchantOperatingCityId paymentServiceType productId price offerId includedCharges mbFareCtx mbRide mbBooking mbSearchReq = do
  productOffers <- offerListWithBasket merchantId personId merchantOperatingCityId paymentServiceType [(productId, price, chargesOutsideOffer mbFareCtx)] [] [] mbRide mbBooking mbSearchReq ((offerId,) <$> includedCharges)
  let listedOffer = lookup productId productOffers >>= find (\o -> o.offerId == offerId) . (.offerResp)
  -- A ride keeps the fixed price it was booked on even when the offer was switched off, ended or stopped passing its rule.
  mbOffer <- case (listedOffer, includedCharges, mbRide) of
    (Nothing, Just bookedCharges, Just _) -> bookedFixedPriceOffer offerId bookedCharges price mbFareCtx
    _ -> pure listedOffer
  forM mbOffer $ \offer -> do
    entity <- mkOfferRespAPIEntity includedCharges mbFareCtx offer
    computed <- deriveComputedOfferAmount includedCharges mbFareCtx offer
    pure (entity, computed)

-- | A booked fixed-price offer priced on the fare with the charges the booking pinned, whatever the offer's state now.
bookedFixedPriceOffer :: (PaymentBeamFlow.BeamFlow m r) => Text -> [Text] -> Price -> OfferFareCtx -> m (Maybe Payment.OfferResp)
bookedFixedPriceOffer offerId bookedCharges price mbFareCtx = do
  mbOffer <- mfilter ((== DOffer.FIXED_PRICE) . (.discountType)) <$> QOffer.findById (Id offerId)
  pure $ wholeDiscount price.currency <$> (mbOffer >>= \offer -> listToMaybe (DPayment.buildDomainOfferList price.amount (chargesOutsideOffer mbFareCtx) [(offer {DOffer.fixedPriceIncludedCharges = Just bookedCharges}, Nothing)]).offerResp)

-- | The fixed price a booking was shown at select, whatever the offer's state now, so the rider keeps the price they
--   confirmed on.
shownFixedPriceOfferDetails :: (MonadFlow m, PaymentBeamFlow.BeamFlow m r) => Text -> [Text] -> Price -> OfferFareCtx -> m (Maybe (OfferRespAPIEntity, DPayment.ComputedOfferAmount))
shownFixedPriceOfferDetails offerId pinnedCharges price mbFareCtx = do
  mbOffer <- bookedFixedPriceOffer offerId pinnedCharges price mbFareCtx
  forM mbOffer $ \offer -> do
    entity <- mkOfferRespAPIEntity (Just pinnedCharges) mbFareCtx offer
    computed <- deriveComputedOfferAmount (Just pinnedCharges) mbFareCtx offer
    pure (entity, computed)

deriveComputedOfferAmount ::
  (MonadFlow m) =>
  Maybe [Text] ->
  OfferFareCtx ->
  Payment.OfferResp ->
  m DPayment.ComputedOfferAmount
deriveComputedOfferAmount includedCharges mbFareCtx offer = do
  postOfferAmount <- recomputePostOfferAmount includedCharges mbFareCtx offer
  pure
    DPayment.ComputedOfferAmount
      { discountAmount = offer.discountAmount,
        payoutAmount = offer.cashbackAmount,
        postOfferAmount = postOfferAmount,
        amountSaved = offerAmountSaved includedCharges mbFareCtx offer
      }

data FixedPriceTerms = FixedPriceTerms
  { includedCharges :: [Text],
    driverRedemptionMethod :: Maybe DOffer.DriverRedemptionMethod,
    driverMessages :: Maybe A.Value,
    -- | The rule reads the drop special location, so the ride must end inside the one it was booked to.
    ruleChecksDropZone :: Bool,
    -- | The rule reads the pickup or drop special location and no other search field.
    ruleReadsOnlyZones :: Bool
  }
  deriving (Generic, ToJSON)

-- | Cached for a minute: a select, booking and ride keep the charge list they started with, so an edit only needs
--   to reach new searches.
fixedPriceTerms :: (CacheFlow m r, PaymentBeamFlow.BeamFlow m r) => Text -> m (Maybe FixedPriceTerms)
fixedPriceTerms offerId =
  IM.withInMemCache ["FixedPriceTerms", offerId] 60 $
    fmap mkFixedPriceTerms . mfilter ((== DOffer.FIXED_PRICE) . (.discountType)) <$> QOffer.findById (Id offerId)
  where
    mkFixedPriceTerms offer =
      FixedPriceTerms
        { includedCharges = fromMaybe [] offer.fixedPriceIncludedCharges,
          driverRedemptionMethod = offer.driverRedemptionMethod,
          driverMessages = offer.driverMessages,
          ruleChecksDropZone = maybe False ruleReadsDropZone offer.offerEligibilityJsonLogic,
          ruleReadsOnlyZones = maybe False ruleReadsOnlySearchZones offer.offerEligibilityJsonLogic
        }

-- | The charges a fixed-price offer also pays for, by charge code, or Nothing for any other offer.
offerIncludedCharges :: (CacheFlow m r, PaymentBeamFlow.BeamFlow m r) => Text -> m (Maybe [Text])
offerIncludedCharges offerId = fmap (.includedCharges) <$> fixedPriceTerms offerId

-- | The charges a listed offer includes. Only a fixed price may go past the discountable amount, so they are
--   looked up only when the discountable amount would cut the offer's discount.
listedOfferIncludedCharges :: (CacheFlow m r, PaymentBeamFlow.BeamFlow m r) => OfferFareCtx -> Payment.OfferResp -> m (Maybe [Text])
listedOfferIncludedCharges mbFareCtx offer = case mbFareCtx of
  -- The list only shapes what the offer shows, so a failed lookup shows the offer capped at the discountable fare.
  Just (fare, breakupLines)
    | FB.clampDiscount fare breakupLines offer.discountAmount /= offer.discountAmount ->
      withTryCatch "listedOfferIncludedCharges" (offerIncludedCharges offer.offerId) >>= \case
        Left err -> Nothing <$ logError ("Failed to look up the included charges of offer " <> offer.offerId <> ": " <> show err)
        Right includedCharges -> pure includedCharges
  _ -> pure Nothing

-- | The charges a fixed-price offer included when the booking was made, so the ride settles on the list the
--   driver side holds. The booking's offer record is read only for a fixed price.
bookingIncludedChargesOf :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => DRB.Booking -> Maybe FixedPriceTerms -> m (Maybe [Text])
bookingIncludedChargesOf booking = \case
  Nothing -> pure Nothing
  Just terms -> Just . fromMaybe terms.includedCharges . (>>= (.fixedPriceIncludedCharges)) <$> QOfferEntity.findByEntityIdAndEntityType booking.id.getId DOfferEntity.BOOKING

-- | Whether an offer rule reads search request fields and all of them are the pickup or drop special location; a bare
--   @searchReq@ only tells whether there is one.
ruleReadsOnlySearchZones :: A.Value -> Bool
ruleReadsOnlySearchZones logic = not (null searchFields) && all (`elem` ["searchReq.discoveredSpecialLocationId", "searchReq.discoveredDropSpecialLocationId"]) searchFields
  where
    searchFields = filter ("searchReq." `T.isPrefixOf`) (collectVarNames logic)

-- | Whether an offer rule reads the search's drop special location.
ruleReadsDropZone :: A.Value -> Bool
ruleReadsDropZone = any (`elem` ["searchReq.discoveredDropSpecialLocationId", "searchReq.toSpecialLocationId"]) . collectVarNames

-- | What a booked fixed price's rule reads of its search, taken from the booking as the search request is not kept once
--   booked: the special locations of the pickup and drop it was booked to. None for any other offer, and for a rule that
--   reads any other search field, or none, so a rule that tells the search apart from the ride end by whether a search
--   request is present keeps working.
bookingSearchRequestData :: (EsqDBFlow m r, EsqDBReplicaFlow m r, MonadFlow m, CacheFlow m r, PaymentBeamFlow.BeamFlow m r) => DRB.Booking -> Text -> m (Maybe Y.SearchRequestData)
bookingSearchRequestData booking offerId = do
  readsOnlyZones <- maybe False (.ruleReadsOnlyZones) <$> fixedPriceTerms offerId
  if not readsOnlyZones
    then pure Nothing
    else do
      mbPickupZoneId <- bookedPickupZoneId booking
      mbDropZoneId <- bookedDropZoneId booking
      pure $
        Just
          Y.SearchRequestData
            { id = booking.transactionId,
              startTime = booking.startTime,
              returnTime = Nothing,
              roundTrip = Nothing,
              validTill = booking.startTime,
              hasStops = Nothing,
              riderId = booking.riderId.getId,
              clientId = Nothing,
              fromLocationId = booking.fromLocation.id.getId,
              toLocationId = Nothing,
              stopsCount = 0,
              distance = Nothing,
              maxDistance = Nothing,
              distanceUnit = booking.distanceUnit,
              estimatedRideDuration = Nothing,
              estimatedRideStaticDuration = Nothing,
              device = Nothing,
              merchantId = booking.merchantId.getId,
              merchantOperatingCityId = booking.merchantOperatingCityId.getId,
              disabilityTag = Nothing,
              customerExtraFee = Nothing,
              isPetRide = Nothing,
              autoAssignEnabled = Nothing,
              autoAssignEnabledV2 = Nothing,
              selectedPaymentMethodId = Nothing,
              selectedPaymentInstrument = Nothing,
              riderPreferredOption = "",
              createdAt = booking.createdAt,
              clientBundleVersion = Nothing,
              clientSdkVersion = Nothing,
              clientConfigVersion = Nothing,
              cloudType = Nothing,
              clientReactNativeVersion = Nothing,
              backendConfigVersion = Nothing,
              backendAppVersion = Nothing,
              totalRidesCount = Nothing,
              isAdvanceBookingEnabled = Nothing,
              isMeterRideSearch = Nothing,
              isDashboardRequest = Nothing,
              placeNameSource = Nothing,
              initiatedBy = Nothing,
              onSearchFailed = Nothing,
              hasMultimodalSearch = Nothing,
              routeCode = Nothing,
              originStopCode = Nothing,
              destinationStopCode = Nothing,
              vehicleCategory = Nothing,
              allJourneysLoaded = Nothing,
              searchMode = Nothing,
              isMultimodalSearch = Nothing,
              multimodalSearchRequestId = Nothing,
              fromSpecialLocationId = Nothing,
              toSpecialLocationId = Nothing,
              discoveredSpecialLocationId = mbPickupZoneId,
              discoveredDropSpecialLocationId = mbDropZoneId,
              fromLocation = Nothing,
              toLocation = Nothing
            }

-- | The special location a booking's pickup was booked at, found as the search finds it.
bookedPickupZoneId :: (EsqDBFlow m r, EsqDBReplicaFlow m r, MonadFlow m, CacheFlow m r) => DRB.Booking -> m (Maybe Text)
bookedPickupZoneId booking = do
  mbPickupMapping <- QLM.getLatestStartByEntityId booking.id.getId
  bookedZoneId booking mbPickupMapping (Just LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon})

-- | The special location a booking's drop was booked to.
bookedDropZoneId :: (EsqDBFlow m r, EsqDBReplicaFlow m r, MonadFlow m, CacheFlow m r) => DRB.Booking -> m (Maybe Text)
bookedDropZoneId booking = do
  mbDropMapping <- QLM.getLatestEndByEntityId booking.id.getId
  bookedZoneId booking mbDropMapping (bookingDropLatLong booking)

-- | The special location of a booking's point at booking. An edit keeps that point as the first earlier version of its
--   location mapping.
bookedZoneId :: (EsqDBFlow m r, EsqDBReplicaFlow m r, MonadFlow m, CacheFlow m r) => DRB.Booking -> Maybe DLM.LocationMapping -> Maybe LatLong -> m (Maybe Text)
bookedZoneId booking mbLatestMapping mbCurrentPoint = do
  mbBookedMapping <- forM mbLatestMapping $ \latestMapping -> fromMaybe latestMapping . find ((== ("v-1" :: Text)) . (.version)) <$> QLM.findAllByEntityIdAndOrder booking.id.getId latestMapping.order
  mbBookedLocation <- maybe (pure Nothing) (QL.findById . (.locationId)) mbBookedMapping
  let mbBookedPoint = ((\location -> LatLong {lat = location.lat, lon = location.lon}) <$> mbBookedLocation) <|> mbCurrentPoint
  maybe (pure Nothing) (fmap (fmap (.id.getId)) . QSpecialLocation.findSpecialLocationByLatLong') mbBookedPoint

-- | A fixed price whose rule reads the drop special location holds only for a ride that ended inside the special
--   location it was booked to, so a ride ended elsewhere, after a changed destination or an early end, is priced
--   without it. A ride with no end point yet, or not booked to a special location, keeps it.
isInBookedDropZone :: (EsqDBFlow m r, EsqDBReplicaFlow m r, MonadFlow m, CacheFlow m r) => DRB.Booking -> Maybe FixedPriceTerms -> Maybe LatLong -> m Bool
isInBookedDropZone booking mbTerms mbTripEndLocation
  | not (maybe False (.ruleChecksDropZone) mbTerms) = pure True
  | otherwise = do
    mbBookedDropId <- bookedDropZoneId booking
    case (mbBookedDropId, mbTripEndLocation) of
      (Just bookedDropId, Just tripEndLocation) -> (== Just bookedDropId) . fmap (.id.getId) <$> QSpecialLocation.findSpecialLocationByLatLong' tripEndLocation
      _ -> pure True

-- | Whether a fixed-price booking's drop, after any destination edit, is still inside the special location it was booked to.
bookingDropInBookedZone :: (EsqDBFlow m r, EsqDBReplicaFlow m r, MonadFlow m, CacheFlow m r, PaymentBeamFlow.BeamFlow m r) => DRB.Booking -> [Text] -> m Bool
bookingDropInBookedZone booking _ = do
  mbTerms <- maybe (pure Nothing) fixedPriceTerms booking.selectedOfferId
  isInBookedDropZone booking mbTerms (bookingDropLatLong booking)

-- | Whether a booking's offer is listed for another service tier at the given fare, as its rule and the booking's
--   search see it.
offerTakenByTier :: (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, EsqDBFlow m r, BeamFlow m r) => DRB.Booking -> Text -> DVST.ServiceTierType -> Price -> m Bool
offerTakenByTier booking offerId serviceTier price = do
  mbFixedPriceTerms <- fixedPriceTerms offerId
  includedCharges <- bookingIncludedChargesOf booking mbFixedPriceTerms
  mbSearchRequestData <- bookingSearchRequestData booking offerId
  let productId = show serviceTier
  productOffers <- offerListWithBasket booking.merchantId booking.riderId booking.merchantOperatingCityId DOrder.RideHailing [(productId, price, [])] [] [] Nothing (Just booking {DRB.vehicleServiceTierType = serviceTier}) (BookedSearchOf <$> mbSearchRequestData) ((offerId,) <$> includedCharges)
  pure $ any (\(pid, resp) -> pid == productId && any ((== offerId) . (.offerId)) resp.offerResp) productOffers

-- | The booking's drop, after any destination edit.
bookingDropLatLong :: DRB.Booking -> Maybe LatLong
bookingDropLatLong booking = (\dropLocation -> LatLong {lat = dropLocation.lat, lon = dropLocation.lon}) <$> TBooking.getToLocation booking.bookingDetails

offerEntityIncludedCharges :: Maybe DOfferEntity.OfferEntity -> Maybe [Text]
offerEntityIncludedCharges = (>>= (.fixedPriceIncludedCharges))

-- | What the rider actually saves. Discounting the fare also removes the payment
--   charge that sat on it, so the saving exceeds the offer's face value; and the
--   raw offer.discountAmount is unclamped, so it can exceed what was applied.
--   Both are why this is derived from the two totals rather than added up.
offerAmountSaved :: Maybe [Text] -> OfferFareCtx -> Payment.OfferResp -> HighPrecMoney
offerAmountSaved includedCharges mbCtx offer =
  case mbCtx of
    Just b
      | offer.discountAmount > 0 ->
        uncurry (FB.clampOfferDiscount includedCharges) b offer.discountAmount + offer.cashbackAmount
    _ -> offer.discountAmount + offer.cashbackAmount

-------------------------------------------------------------------------------------------------------
----------------------------------- Ride Payout Offer (entity + payout job) ---------------------------
-------------------------------------------------------------------------------------------------------

-- | Resolve the selected offer for a completed ride, persist the corresponding
--   'OfferEntity' row, apply the offer without payment for cash rides, and
--   schedule the cashback-payout job when the offer carries a payout. Shared
--   between the ride-completed handler and the dashboard "ride payout offer
--   sync" so both produce identical effects. Returns the persisted entity
--   (when an offer applies) so callers can reuse its discount/payout amounts.
--
--   @mbOfferStatsInput@ controls the offer-apply-without-payment step: pass
--   @Just@ the offer-stats input (built by the caller via
--   'SharedLogic.Payment.buildOfferStatsInput') for cash rides; pass @Nothing@
--   for online rides (the offer is applied via the payment-intent flow there).
processRideOffer ::
  ( MonadFlow m,
    CacheFlow m r,
    EncFlow m r,
    ServiceFlow m r,
    EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    BeamFlow m r,
    PaymentBeamFlow.BeamFlow m r
  ) =>
  Maybe DPayment.OfferStatsInput ->
  DRB.Booking ->
  Person.Person ->
  DRide.Ride ->
  Price ->
  OfferFareCtx ->
  -- | Where the ride ended, when known.
  Maybe LatLong ->
  m (Maybe DOfferEntity.OfferEntity)
processRideOffer mbOfferStatsInput booking person ride offerBasePrice mbFareCtx mbTripEndLocation = do
  mbRideOfferEntity <-
    case booking.selectedOfferId of
      Just offerId -> do
        mbFixedPriceTerms <- fixedPriceTerms offerId
        includedCharges <- bookingIncludedChargesOf booking mbFixedPriceTerms
        mbSearchRequestData <- bookingSearchRequestData booking offerId
        rideEndedAtBookedDrop <- isInBookedDropZone booking mbFixedPriceTerms mbTripEndLocation
        mbOfferDetails <-
          if rideEndedAtBookedDrop
            then getSelectedOfferDetailsWithBasket booking.merchantId person.id booking.merchantOperatingCityId DOrder.RideHailing (show booking.vehicleServiceTierType) offerBasePrice offerId includedCharges mbFareCtx (Just ride) (Just booking) (BookedSearchOf <$> mbSearchRequestData)
            else do
              logInfo $ "Fixed-price offer " <> offerId <> " not applied to ride " <> ride.id.getId <> ": the ride ended outside its booked drop special location"
              pure Nothing
        case mbOfferDetails of
          Just (offerDetails, computed) -> do
            rideOfferId <- generateGUID
            now <- getCurrentTime
            let rideOfferEntity =
                  DOfferEntity.OfferEntity
                    { id = rideOfferId,
                      entityId = ride.id.getId,
                      entityType = DOfferEntity.RIDE,
                      offerId = offerDetails.offerId,
                      offerCode = offerDetails.offerCode,
                      offerTitle = offerDetails.offerTitle,
                      offerDescription = offerDetails.offerDescription,
                      offerTnc = offerDetails.offerTnc,
                      offerSponsoredBy = offerDetails.offerSponsoredBy,
                      autoApply = offerDetails.autoApply,
                      isHidden = offerDetails.isHidden,
                      discountAmount = computed.discountAmount,
                      payoutAmount = computed.payoutAmount,
                      amountSaved = computed.amountSaved,
                      postOfferAmount = computed.postOfferAmount,
                      frequencyType = offerDetails.frequencyType,
                      appliedCount = if computed.amountSaved > 0 then (+ 1) <$> offerDetails.appliedCount else offerDetails.appliedCount,
                      maxApplyCount = offerDetails.maxApplyCount,
                      showMilestoneCard = offerDetails.showMilestoneCard,
                      fixedPriceIncludedCharges = includedCharges,
                      merchantId = booking.merchantId,
                      merchantOperatingCityId = booking.merchantOperatingCityId,
                      createdAt = now,
                      updatedAt = now
                    }
            QOfferEntity.create rideOfferEntity
            pure $ Just rideOfferEntity
          Nothing -> pure Nothing
      Nothing -> pure Nothing
  let rideDiscountAmount = maybe 0 (.discountAmount) mbRideOfferEntity
      ridePayoutAmount = maybe 0 (.payoutAmount) mbRideOfferEntity
  whenJust mbOfferStatsInput $ \offerStatsInput ->
    whenJust booking.selectedOfferId $ \offerId ->
      whenJust mbRideOfferEntity $ \rideOfferEntity ->
        when (rideDiscountAmount + ridePayoutAmount > 0) $ do
          riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
          when riderConfig.enableRideHailingOffers $ do
            useDomainOffers <- TPayment.useDomainOffers booking.merchantId booking.merchantOperatingCityId Nothing DOrder.RideHailing
            let applyOfferCall = TPayment.offerApply booking.merchantId booking.merchantOperatingCityId Nothing DOrder.RideHailing Nothing person.clientSdkVersion
                mbProduct = Just (show booking.vehicleServiceTierType, offerBasePrice.amount)
            void $
              withTryCatch "applyOfferWithoutPayment:cashRide" $
                DPayment.applyOfferWithoutPaymentService ride.id.getId offerId rideOfferEntity.offerCode offerStatsInput (Just rideDiscountAmount) (Just ridePayoutAmount) offerBasePrice.amount offerBasePrice.currency person.merchantId.getId person.merchantOperatingCityId.getId useDomainOffers applyOfferCall ride.createdAt mbProduct
  pure mbRideOfferEntity

-- | Schedule the delayed cashback-payout job for a completed ride that earned a
--   payout offer. Call this AFTER the cashback ledger leg has been created
--   (ride completion writes it via the core ride-payment ledger; the dashboard
--   sync writes it via 'SharedLogic.Finance.RidePayment.createSettledCashbackPayoutLeg')
--   so the job has an entry to drain. No-op when the payout amount is non-positive.
scheduleCashbackPayoutJob ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  ) =>
  DRB.Booking ->
  DRide.Ride ->
  Id Person.Person ->
  HighPrecMoney ->
  m ()
scheduleCashbackPayoutJob booking ride personId ridePayoutAmount =
  when (ridePayoutAmount > 0) $ do
    let vehicleCategory = DV.castVehicleVariantToVehicleCategory ride.vehicleVariant
    payoutCfg <- getOneConfig (PayoutConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, vehicleCategory = Just vehicleCategory, isPayoutEnabled = Nothing, payoutEntity = Nothing}) Nothing
    case payoutCfg of
      Just payoutConfig -> do
        let cashbackPayoutJobData = ExecuteCashRideCashbackPayoutJobData {personId = personId}
            scheduleAfter = secondsToNominalDiffTime (fromIntegral payoutConfig.scheduleCashbackPayoutAfter)
        createJobIn @_ @'ExecuteCashRideCashbackPayout (Just booking.merchantId) (Just booking.merchantOperatingCityId) scheduleAfter cashbackPayoutJobData
      Nothing ->
        logError $ "No payout config found for vehicle category - for offers: " <> show vehicleCategory <> " merchant operating city: " <> booking.merchantOperatingCityId.getId

mkCumulativeOfferResp ::
  (MonadFlow m, EncFlow m r, BeamFlow m r, ClickhouseFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Payment.OfferListResp ->
  [JL.LegInfo] ->
  OfferFareCtx ->
  -- | Rider offer segment, resolved by the caller (same value sent as udf2).
  Maybe Text ->
  Maybe HighPrecMoney ->
  m (Maybe CumulativeOfferResp)
mkCumulativeOfferResp merchantOperatingCityId offerListRes legInfos mbFareCtx mbOfferSegment mbOrderAmount = do
  logics <- getCumulativeOfferLogics merchantOperatingCityId
  mkCumulativeOfferRespWithLogics logics merchantOperatingCityId offerListRes legInfos mbFareCtx mbOfferSegment mbOrderAmount

-- | The cumulative offer rules depend only on the city, so a caller that builds several
--   responses in one request fetches them once here and uses 'mkCumulativeOfferRespWithLogics'.
getCumulativeOfferLogics :: (MonadFlow m, BeamFlow m r) => Id DMOC.MerchantOperatingCity -> m [A.Value]
getCumulativeOfferLogics merchantOperatingCityId = do
  now <- getCurrentTime
  (logics, _version) <- TDL.getAppDynamicLogic (cast merchantOperatingCityId) LYT.CUMULATIVE_OFFER_POLICY now Nothing Nothing
  pure logics

mkCumulativeOfferRespWithLogics ::
  (MonadFlow m, EncFlow m r, BeamFlow m r, ClickhouseFlow m r) =>
  [A.Value] ->
  Id DMOC.MerchantOperatingCity ->
  Payment.OfferListResp ->
  [JL.LegInfo] ->
  OfferFareCtx ->
  Maybe Text ->
  Maybe HighPrecMoney ->
  m (Maybe CumulativeOfferResp)
mkCumulativeOfferRespWithLogics logics merchantOperatingCityId offerListRes legInfos mbFareCtx mbOfferSegment mbOrderAmount =
  runCumulativeOfferPolicy logics merchantOperatingCityId offerListRes legInfos mbFareCtx mbOfferSegment mbOrderAmount

-- | Runs CUMULATIVE_OFFER_POLICY and builds the response, with the policy's
--   'selectedOffer' priced for the given order amount.
runCumulativeOfferPolicy ::
  (MonadFlow m, EncFlow m r, BeamFlow m r, ClickhouseFlow m r) =>
  [A.Value] ->
  Id DMOC.MerchantOperatingCity ->
  Payment.OfferListResp ->
  [JL.LegInfo] ->
  OfferFareCtx ->
  Maybe Text ->
  Maybe HighPrecMoney ->
  m (Maybe CumulativeOfferResp)
runCumulativeOfferPolicy logics merchantOperatingCityId offerListRes legInfos mbFareCtx mbOfferSegment mbOrderAmount =
  fmap fst <$> runCumulativeOfferPolicyWithPricer logics merchantOperatingCityId offerListRes legInfos mbFareCtx mbOfferSegment mbOrderAmount

runCumulativeOfferPolicyWithPricer ::
  (MonadFlow m, EncFlow m r, BeamFlow m r, ClickhouseFlow m r) =>
  [A.Value] ->
  Id DMOC.MerchantOperatingCity ->
  Payment.OfferListResp ->
  [JL.LegInfo] ->
  OfferFareCtx ->
  Maybe Text ->
  Maybe HighPrecMoney ->
  m (Maybe (CumulativeOfferResp, OfferPricer))
runCumulativeOfferPolicyWithPricer logics merchantOperatingCityId offerListRes legInfos mbFareCtx mbOfferSegment mbOrderAmount =
  if null logics
    then do
      logInfo "No cumulative offer logic found."
      pure Nothing
    else do
      logInfo $ "Running cumulative offer logic with " <> show (length logics) <> " rules"
      let policyReq =
            CumulativeOfferReq
              { offerListResp = offerListRes,
                extraParams = legInfos,
                offerSegment = mbOfferSegment
              }
      result <- LYDL.runLogicsWithDebugLog LYDL.Rider (cast merchantOperatingCityId) LYT.CUMULATIVE_OFFER_POLICY Nothing logics policyReq
      case A.fromJSON result.result :: A.Result CumulativeOfferRespI of
        A.Success logicResult -> do
          logInfo $ "Cumulative offer logic result: " <> show logicResult
          now <- getCurrentTime
          let priceFor orderAmount = mkSelectedOfferEntity now (Just orderAmount) logicResult.offerListResp (fromMaybe [] logicResult.selectedOffers)
          resp <- mkCumulativeOfferRespFromI (mbOrderAmount >>= priceFor) logicResult
          pure (Just (resp, priceFor))
        A.Error err -> do
          logError $ "Failed to parse cumulative offer logic result: " <> show err
          pure Nothing
  where
    mkCumulativeOfferRespFromI mbSelected CumulativeOfferRespI {..} = do
      offerListResp' <- traverse (\offer -> listedOfferIncludedCharges mbFareCtx offer >>= \includedCharges -> mkOfferRespAPIEntity includedCharges mbFareCtx offer) offerListResp.offerResp
      pure
        CumulativeOfferResp
          { offerListResp = offerListResp',
            selectedOffer = mbSelected,
            ..
          }

mkSelectedOfferEntity :: UTCTime -> Maybe HighPrecMoney -> Payment.OfferListResp -> [PolicySelectedOffer] -> Maybe SelectedOfferAPIEntity
mkSelectedOfferEntity now mbOrderAmount offerListRes picks = do
  orderAmount <- mbOrderAmount
  listToMaybe $ mapMaybe (mkSelectedOfferCandidate now orderAmount offerListRes) picks

mkSelectedOfferCandidate :: UTCTime -> HighPrecMoney -> Payment.OfferListResp -> PolicySelectedOffer -> Maybe SelectedOfferAPIEntity
mkSelectedOfferCandidate now orderAmount offerListRes policySelected = do
  offer <- find (\o -> o.offerId == policySelected.offerId) offerListRes.offerResp
  guard (offer.benefitType == "DISCOUNT")
  rule <- offer.offerRule
  guard (maybe True (> now) rule.endTime)
  offeredAmount <- offeredAmountFor rule orderAmount 1
  guard (offeredAmount < orderAmount)
  pure
    SelectedOfferAPIEntity
      { offerId = offer.offerId,
        offerCode = offer.offerCode,
        orderAmount,
        offeredAmount,
        calculationRule = rule.calculationRule,
        offerValue = rule.offerValue,
        maxBenefitAmount = rule.maxBenefitAmount,
        minOrderAmount = rule.minOrderAmount,
        maxOrderAmount = rule.maxOrderAmount,
        roundOffFunction = rule.roundOffFunction,
        roundOffDecimalPlaces = rule.roundOffDecimalPlaces
      }

-- | Price of an order of qty tickets at ticketPrice after the offer, or Nothing
--   when the order is outside the offer's amount range or its rule is not understood.
offeredAmountFor :: Payment.OfferRule -> HighPrecMoney -> Int -> Maybe HighPrecMoney
offeredAmountFor rule ticketPrice qty = do
  let order = ticketPrice * fromIntegral qty
  guard (qty > 0)
  guard (maybe True (<= order) rule.minOrderAmount)
  guard (maybe True (order <=) rule.maxOrderAmount)
  value <- rule.offerValue
  rawDiscount <- case rule.calculationRule of
    Just "PERCENTAGE" -> Just (order * value / 100)
    Just "ABSOLUTE" -> Just value
    Just "FIXED_EFFECTIVE_AMOUNT" -> Just (order - value)
    _ -> Nothing
  let capped = maybe rawDiscount (min rawDiscount) rule.maxBenefitAmount
      rounded = roundOfferAmount rule.roundOffFunction rule.roundOffDecimalPlaces capped
      -- Kept within 0..order after rounding: rounding up must not make the price negative.
      discount = max 0 (min order rounded)
  pure (order - discount)

roundOfferAmount :: Maybe Text -> Maybe Text -> HighPrecMoney -> HighPrecMoney
roundOfferAmount mbFunction mbDecimalPlaces amount =
  let decimals :: Int
      decimals = case mbDecimalPlaces of
        Just "ZERO" -> 0
        Just "ONE" -> 1
        _ -> 2
      factor = 10 ^ decimals :: Integer
      scaled = amount * fromIntegral factor
      roundedScaled = case mbFunction of
        Just "ROUND_DOWN" -> floor scaled
        Just "ROUND_UP" -> ceiling scaled
        _ -> floor (scaled + 0.5)
   in fromIntegral (roundedScaled :: Integer) / fromIntegral factor

autoApplyOfferTagName :: Text
autoApplyOfferTagName = "AutoApplyOffer"

-- | Tags an offer rule sees as personTags, without their expiry. Expired tags are
-- dropped, so that a tag with a validity (for example dynamicLink) stops matching.
offerEligibilityTags :: (MonadTime m) => Maybe [LYT.TagNameValueExpiry] -> m [Text]
offerEligibilityTags mbTags = do
  validTags <- LYTUtils.filterExpiredTags (fromMaybe [] mbTags)
  pure $ map ((.getTagNameValue) . LYTUtils.removeTagExpiry) validTags

getAutoApplyOfferCodes :: (MonadTime m) => Maybe [LYT.TagNameValueExpiry] -> m [Text]
getAutoApplyOfferCodes mbTags = do
  validTags <- LYTUtils.filterExpiredTags (fromMaybe [] mbTags)
  now <- getCurrentTime
  pure $
    mapMaybe
      ( \tag -> case LYTUtils.parseTag tag now of
          Just (LYT.TagName tagName, tagValue, _)
            | tagName == autoApplyOfferTagName ->
              case tagValue of
                LYT.TextValue v -> Just v
                LYT.ArrayValue (v : _) -> Just v
                _ -> Nothing
          _ -> Nothing
      )
      validTags

-- | Override each offer's @uiConfigs.autoApply@ to True when its offerCode is
--   one the customer has an active AutoApplyOffer#<code> tag for. Applied inside
--   offerListWithBasket / offerListCache so every downstream consumer sees it.
overrideOfferListRespAutoApply :: [Text] -> Payment.OfferListResp -> Payment.OfferListResp
overrideOfferListRespAutoApply [] resp = resp
overrideOfferListRespAutoApply autoApplyOfferCodes resp =
  resp {Payment.offerResp = map (applyAutoApplyOverride autoApplyOfferCodes) resp.offerResp}

applyAutoApplyOverride :: [Text] -> Payment.OfferResp -> Payment.OfferResp
applyAutoApplyOverride autoApplyOfferCodes offer
  | offer.offerCode `elem` autoApplyOfferCodes = offer {Payment.uiConfigs = Just updatedUiConfigs}
  | otherwise = offer
  where
    updatedUiConfigs = case offer.uiConfigs of
      Just cfg -> cfg {Payment.autoApply = Just True}
      Nothing ->
        Payment.OfferUIConfigs
          { Payment.offerDisplayPriority = Nothing,
            Payment.autoApply = Just True,
            Payment.shouldValidate = Nothing,
            Payment.isHidden = Nothing,
            Payment.showMilestoneCard = Nothing
          }

listOffersForPerson ::
  (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, EsqDBFlow m r, BeamFlow m r) =>
  Id Merchant.Merchant ->
  Person.Person ->
  Maybe HighPrecMoney ->
  m [OfferRespAPIEntity]
listOffersForPerson = listOffersForPerson' Nothing

-- | 'listOffersForPerson' with the offer texts in the given language rather than the person's:
-- the dashboard passes its own user's.
listOffersForPerson' ::
  (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, EsqDBFlow m r, BeamFlow m r) =>
  Maybe Language ->
  Id Merchant.Merchant ->
  Person.Person ->
  Maybe HighPrecMoney ->
  m [OfferRespAPIEntity]
listOffersForPerson' mbLanguage merchantId person mbAmount = do
  let price = mkPrice (Just INR) (fromMaybe 1 mbAmount)
  productOffers <- offerListWithBasket' mbLanguage merchantId person.id person.merchantOperatingCityId DOrder.RideHailing [("offers-list", price, [])] [] [] Nothing Nothing Nothing Nothing
  let offerResps = concatMap (\(_, resp) -> resp.offerResp) productOffers
  mapM (mkOfferRespAPIEntity Nothing Nothing) offerResps

cumulativeOffersForPerson ::
  (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, EsqDBFlow m r, BeamFlow m r, ClickhouseFlow m r) =>
  Id Merchant.Merchant ->
  Person.Person ->
  Maybe HighPrecMoney ->
  m CumulativeOfferResp
cumulativeOffersForPerson merchantId person mbAmount = do
  let price = mkPrice (Just INR) (fromMaybe 1 mbAmount)
  productOffers <- offerListWithBasket merchantId person.id person.merchantOperatingCityId DOrder.RideHailing [("offers-list", price, [])] [] [] Nothing Nothing Nothing Nothing
  let offerListResp = Payment.OfferListResp {Payment.bestOfferCombination = Nothing, Payment.offerResp = concatMap (\(_, resp) -> resp.offerResp) productOffers}
  mbResp <- mkCumulativeOfferResp person.merchantOperatingCityId offerListResp [] Nothing Nothing Nothing
  case mbResp of
    Just resp -> pure resp
    Nothing -> do
      offers <- mapM (mkOfferRespAPIEntity Nothing Nothing) offerListResp.offerResp
      pure
        CumulativeOfferResp
          { offerTitle = "",
            offerDescription = "",
            offerSponsoredBy = [],
            offerIds = map (.offerId) offers,
            offerListResp = offers,
            metadata = Nothing,
            promoCard = Nothing,
            greetingLottieUrl = Nothing,
            selectedOffer = Nothing
          }

listUsedOffersForPerson ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, BeamFlow m r, PaymentBeamFlow.BeamFlow m r) =>
  Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  m [UsedOfferAPIEntity]
listUsedOffersForPerson person merchantOperatingCityId = do
  statsRows <- QOfferStats.findAllByEntityIdAndEntityType person.id.getId DOfferStats.Person
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
  when (isNothing mbRiderConfig) $ logWarning $ "No rider config for city " <> merchantOperatingCityId.getId <> ": applied offers fall back to lifetime counts"
  let mbRider = mbRiderConfig <&> \riderConfig -> Counters.OfferRiderContext {personId = person.id.getId, deviceId = person.deviceId, timeDiffFromUtc = riderConfig.timeDiffFromUtc, offerAlreadyChosen = False}
      language = fromMaybe ENGLISH person.language
  now <- getCurrentTime
  fmap catMaybes $
    forM (mergeStatsByOffer statsRows) $ \stats -> do
      mbOffer <- QOffer.findById stats.offerId
      forM mbOffer $ \offer -> do
        uses <- case mbRider of
          Just rider -> Counters.countUses rider now offer.id offer.frequencyType
          Nothing -> pure stats.offerAppliedCount
        mkUsedOfferAPIEntity merchantOperatingCityId language stats offer uses

-- Rows can be fragmented across several ids for one offer (see ddl-migration
-- 1567); collapse them so an offer is listed once with its total.
mergeStatsByOffer :: [DOfferStats.OfferStats] -> [DOfferStats.OfferStats]
mergeStatsByOffer = foldr insertMerged []
  where
    insertMerged row [] = [row]
    insertMerged row (acc : rest)
      | acc.offerId == row.offerId = combine acc row : rest
      | otherwise = acc : insertMerged row rest
    combine a b =
      a
        { DOfferStats.offerAppliedCount = a.offerAppliedCount + b.offerAppliedCount,
          DOfferStats.totalDiscountAmount = addMoney a.totalDiscountAmount b.totalDiscountAmount,
          DOfferStats.totalCashbackAmount = addMoney a.totalCashbackAmount b.totalCashbackAmount,
          DOfferStats.updatedAt = max a.updatedAt b.updatedAt
        }
    addMoney Nothing Nothing = Nothing
    addMoney a b = Just (fromMaybe 0 a + fromMaybe 0 b)

mkUsedOfferAPIEntity :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Language -> DOfferStats.OfferStats -> DOffer.Offer -> Int -> m UsedOfferAPIEntity
mkUsedOfferAPIEntity merchantOperatingCityId language stats offer uses = do
  mbTitle <- storedText <$> CQTranslations.findTextByKey merchantOperatingCityId (Just language) (Offer_Title offer.id.getId)
  mbDescription <- storedText <$> CQTranslations.findTextByKey merchantOperatingCityId (Just language) (Offer_Description offer.id.getId)
  pure
    UsedOfferAPIEntity
      { offerId = offer.id.getId,
        offerCode = offer.offerCode,
        offerTitle = mbTitle <|> offer.title,
        offerDescription = mbDescription <|> offer.description,
        offerType = Just offer.offerType,
        appliedCount = uses,
        totalAppliedCount = stats.offerAppliedCount,
        maxApplyCount = offer.maxApplyCount,
        frequencyType = offer.frequencyType,
        isUsedUp = Counters.isUsedUp offer.maxApplyCount uses,
        totalDiscountAmount = stats.totalDiscountAmount,
        totalCashbackAmount = stats.totalCashbackAmount,
        lastAppliedAt = stats.updatedAt
      }

mkOfferRespAPIEntity ::
  (MonadFlow m) =>
  Maybe [Text] ->
  OfferFareCtx ->
  Payment.OfferResp ->
  m OfferRespAPIEntity
mkOfferRespAPIEntity includedCharges mbFareCtx offer@Payment.OfferResp {..} = do
  postOfferAmount <- recomputePostOfferAmount includedCharges mbFareCtx offer
  pure
    OfferRespAPIEntity
      { offerId = offerId,
        offerTitle = offerDescription.title,
        offerDescription = offerDescription.description,
        offerTnc = offerDescription.tnc,
        offerSponsoredBy = offerDescription.sponsoredBy,
        offerCode = offerCode,
        autoApply = fromMaybe False (uiConfigs >>= (.autoApply)),
        isHidden = fromMaybe True (uiConfigs >>= (.isHidden)),
        amountSaved = offerAmountSaved includedCharges mbFareCtx offer,
        postOfferAmount = postOfferAmount,
        estimatedAmountSaved = offerAmountSaved includedCharges mbFareCtx offer,
        estimatedPostOfferAmount = postOfferAmount,
        offerType = readMaybe (T.unpack benefitType),
        minimumAmount = minimumAmount,
        frequencyType = counters >>= (.frequencyType) >>= readMaybe . T.unpack,
        appliedCount = counters >>= (.appliedCount),
        maxApplyCount = counters >>= (.maxApplyCount),
        showMilestoneCard = uiConfigs >>= (.showMilestoneCard)
      }

-- | Replace each offer's title, description and tnc with the Offer domain row for the rider's
-- city and language ('Offer_Title', 'Offer_Description', 'Offer_Tnc'), else keep the offer's own text.
translateOfferListResp ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Language ->
  Payment.OfferListResp ->
  m Payment.OfferListResp
translateOfferListResp merchantOperatingCityId language Payment.OfferListResp {..} = do
  translatedOffers <- mapM (translateOffer merchantOperatingCityId language) offerResp
  pure Payment.OfferListResp {offerResp = translatedOffers, ..}

translateOffer ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Language ->
  Payment.OfferResp ->
  m Payment.OfferResp
translateOffer merchantOperatingCityId language Payment.OfferResp {..} = do
  mbTitle <- storedText <$> CQTranslations.findTextByKey merchantOperatingCityId (Just language) (Offer_Title offerId)
  mbDescription <- storedText <$> CQTranslations.findTextByKey merchantOperatingCityId (Just language) (Offer_Description offerId)
  mbTnc <- storedText <$> CQTranslations.findTextByKey merchantOperatingCityId (Just language) (Offer_Tnc offerId)
  let translatedDescription =
        Payment.OfferDescription
          { sponsoredBy = offerDescription.sponsoredBy,
            title = mbTitle <|> offerDescription.title,
            description = mbDescription <|> offerDescription.description,
            tnc = mbTnc <|> offerDescription.tnc
          }
  pure Payment.OfferResp {offerDescription = translatedDescription, ..}

mkOfferListReq :: (MonadFlow m, EncFlow m r, EsqDBReplicaFlow m r, CacheFlow m r, EsqDBFlow m r) => Person.Person -> Price -> m Payment.OfferListReq
mkOfferListReq person price = do
  now <- getCurrentTime
  email <- mapM decrypt person.email
  personPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
  deviceIdentifier <- getDeviceIdentifier person
  staticCustomerId <- SLUtils.getStaticCustomerId person personPhone
  offerBasket <- TPayment.mkOfferBasket person.merchantId person.merchantOperatingCityId Nothing DOrder.RideHailing price.amount 1
  mkOfferListReqWith person price offerBasket Nothing email personPhone deviceIdentifier staticCustomerId now

-- | Offer list request for a display screen: the segment in udf2, exactly as
--   createOrder sends it, so the gateway judges eligibility the same way on
--   both calls. No product SKU: only order-level offers are shown.
mkSegmentOfferListReq ::
  (MonadFlow m, EncFlow m r, EsqDBReplicaFlow m r, CacheFlow m r, EsqDBFlow m r) =>
  Person.Person ->
  Price ->
  Maybe Text ->
  m Payment.OfferListReq
mkSegmentOfferListReq person price mbSegment = do
  now <- getCurrentTime
  email <- mapM decrypt person.email
  personPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
  deviceIdentifier <- getDeviceIdentifier person
  staticCustomerId <- SLUtils.getStaticCustomerId person personPhone
  let offerBasket = [Payment.Basket {Payment.id = "no_basket", Payment.unitPrice = price.amount, Payment.quantity = 1}]
  -- createOrder sends NO_UDF2 when there is no segment; do the same here.
  mkOfferListReqWith person price offerBasket (Just (fromMaybe "NO_UDF2" mbSegment)) email personPhone deviceIdentifier staticCustomerId now

mkOfferListReqWith ::
  (MonadFlow m, EncFlow m r) =>
  Person.Person ->
  Price ->
  [Payment.Basket] ->
  Maybe Text ->
  Maybe Text ->
  Text ->
  Maybe Text ->
  Text ->
  UTCTime ->
  m Payment.OfferListReq
mkOfferListReqWith person price offerBasket mbUdf2Override email personPhone deviceIdentifier staticCustomerId now = do
  let offerOrder = Payment.OfferOrder {orderId = Nothing, amount = price.amount, currency = price.currency, basket = offerBasket}
      customerReq = Payment.OfferCustomer {customerId = person.id.getId, email = email, mobile = Just personPhone}
  decryptedImeiNumber <- mapM decrypt person.imeiNumber
  return
    Payment.OfferListReq
      { order = offerOrder,
        customer = Just customerReq,
        -- These are used as filters for Driver, not required as of now, can be made generic in future.
        planId = fromMaybe staticCustomerId deviceIdentifier,
        paymentMode = staticCustomerId,
        registrationDate = addUTCTime 19800 now,
        dutyDate = addUTCTime 19800 now,
        numOfRides = 0,
        offerListingMetric = Nothing,
        staticCustomerId = Just staticCustomerId,
        deviceImei = decryptedImeiNumber,
        membershipStatus = Nothing,
        udf2Override = mbUdf2Override
      }

-------------------------------------------------------------------------------------------------------
----------------------------------- Basket-based Multi-Product Offers ---------------------------------
-------------------------------------------------------------------------------------------------------

offerListWithBasket ::
  (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, EsqDBFlow m r, BeamFlow m r) =>
  Id Merchant.Merchant ->
  Id Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  DOrder.PaymentServiceType ->
  [(Text, Price, [(Text, HighPrecMoney)])] -> -- [(productId, price, [(charge code, amount)] outside the offer)]
  [DEstimate.Estimate] -> -- matched to products by service tier
  [DQuote.Quote] -> -- matched to products by service tier
  Maybe DRide.Ride ->
  Maybe DRB.Booking ->
  Maybe OfferSearch ->
  Maybe (Text, [Text]) -> -- (offer id, charge codes): the charges a fixed-price offer includes, as fixed at select or booking
  m [(Text, Payment.OfferListResp)]
offerListWithBasket = offerListWithBasket' Nothing

-- | 'offerListWithBasket' with the offer texts in the given language rather than the person's.
offerListWithBasket' ::
  (MonadFlow m, CacheFlow m r, EncFlow m r, ServiceFlow m r, EsqDBReplicaFlow m r, EsqDBFlow m r, BeamFlow m r) =>
  Maybe Language ->
  Id Merchant.Merchant ->
  Id Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  DOrder.PaymentServiceType ->
  [(Text, Price, [(Text, HighPrecMoney)])] -> -- [(productId, price, [(charge code, amount)] outside the offer)]
  [DEstimate.Estimate] -> -- matched to products by service tier
  [DQuote.Quote] -> -- matched to products by service tier
  Maybe DRide.Ride ->
  Maybe DRB.Booking ->
  Maybe OfferSearch ->
  Maybe (Text, [Text]) -> -- (offer id, charge codes): the charges a fixed-price offer includes, as fixed at select or booking
  m [(Text, Payment.OfferListResp)]
offerListWithBasket' mbLanguage merchantId personId merchantOperatingCityId paymentServiceType products estimates quotes mbRide mbBooking mbOfferSearch mbFixedIncludedCharges = do
  let mbSearchReq = mbOfferSearch >>= offerSearchRequest
  -- Confirm also passes a search request, so a booking marks it as not being the quote flow.
  let isQuoteFlow = isJust mbSearchReq && isNothing mbBooking && isNothing (mbSearchReq >>= (.parentSearchRequestId))
  (person, personOfferStats, mbPersonStats) <- timeQuoteOfferStep isQuoteFlow "quotesOfferSetupReads" $ do
    person <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
    personOfferStats <- QOfferStats.findAllByEntityIdAndEntityType personId.getId DOfferStats.Person
    mbPersonStats <- QPersonStats.findByPersonId personId
    pure (person, personOfferStats, mbPersonStats)
  let isDriverNumberSameAsCustomer = mkIsDriverNumberSameAsCustomer person mbRide
  useDomainOffers <- TPayment.useDomainOffers merchantId merchantOperatingCityId Nothing paymentServiceType
  autoApplyOfferCodes <- getAutoApplyOfferCodes person.customerNammaTags
  eligibilityTags <- offerEligibilityTags person.customerNammaTags
  let mbSearchReqData = offerSearchRequestData <$> mbOfferSearch
  productOffers <-
    if useDomainOffers
      then do
        let productsWithAmount = map (\(pid, p, chargesOutside) -> (pid, p.amount, chargesOutside)) products
        (mbRider, staticPersonOfferStats, deviceOfferStats, mbPersonDailyOfferStats) <- timeQuoteOfferStep isQuoteFlow "quotesOfferDomainReads" $ do
          mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
          when (isNothing mbRiderConfig) $ logWarning $ "No rider config for city " <> merchantOperatingCityId.getId <> ": offers with a maxApplyCount are withheld"
          -- a booking means the rider already chose the offer, so a used-up budget does not take it away
          let mbRider = mbRiderConfig <&> \riderConfig -> Counters.OfferRiderContext {personId = personId.getId, deviceId = person.deviceId, timeDiffFromUtc = riderConfig.timeDiffFromUtc, offerAlreadyChosen = isJust mbBooking}
          staticPersonOfferStats <- do
            personPhone <- mapM decrypt person.mobileNumber
            case personPhone of
              Just phone -> do
                staticId <- SLUtils.getStaticCustomerId person phone
                if staticId /= personId.getId
                  then QOfferStats.findAllByEntityIdAndEntityType staticId DOfferStats.StaticPerson
                  else pure []
              Nothing -> pure []
          deviceOfferStats <- case person.deviceId of
            Just did | not (T.null did) -> QOfferStats.findAllByEntityIdAndEntityType did DOfferStats.Device
            _ -> pure []
          today <- utctDay <$> getCurrentTime
          mbPersonDailyOfferStats <- QPersonDailyOfferStats.findByPersonIdAndDate personId.getId today
          pure (mbRider, staticPersonOfferStats, deviceOfferStats, mbPersonDailyOfferStats)
        -- RideHailing product ids are service tiers (show vehicleServiceTierType), so each
        -- product's eligibility runs with its own serviceTierType for tier-specific offer rules.
        let domainContextFor productId =
              let mbEstimate = find (\e -> show e.vehicleServiceTierType == productId) estimates
                  mbQuote = find (\q -> show q.vehicleServiceTierType == productId) quotes
               in Just $
                    A.toJSON
                      OfferEligibilityInput
                        { personOfferStats = personOfferStats,
                          staticPersonOfferStats = staticPersonOfferStats,
                          deviceOfferStats = deviceOfferStats,
                          personDailyOfferStats = mbPersonDailyOfferStats,
                          personStats = mbPersonStats,
                          serviceTierType = Just productId,
                          searchReq = mbSearchReqData,
                          hasTakenValidRide = person.hasTakenValidRide,
                          totalRidesCount = person.totalRidesCount,
                          totalValidRidesCount = person.totalValidRidesCount,
                          personTags = eligibilityTags,
                          estimate = mkEstimateData <$> mbEstimate,
                          quote = mkQuoteData <$> mbQuote
                        }
            currency = maybe INR (\(_, p, _) -> p.currency) (listToMaybe products)
            -- Only offers still being chosen are held to their minimum app version; a booked offer is never taken away.
            -- The search's own headers come first: the person row is updated in a fork and can still hold the previous app.
            mbRiderAppVersion =
              if isNothing mbBooking && isNothing mbRide
                then
                  Just
                    DPayment.RiderAppVersion
                      { osType = (.deviceType) <$> ((mbSearchReq >>= (.clientDevice)) <|> person.clientDevice),
                        sdkVersion = (mbSearchReq >>= (.clientSdkVersion)) <|> person.clientSdkVersion,
                        bundleVersion = (mbSearchReq >>= (.clientBundleVersion)) <|> person.clientBundleVersion
                      }
                else Nothing
        offersByProduct <- timeQuoteOfferStep isQuoteFlow "quotesOfferEligibility" $ DPayment.listDomainOffersWithBasket merchantId.getId merchantOperatingCityId.getId productsWithAmount currency domainContextFor mbRider mbRiderAppVersion mbFixedIncludedCharges
        let mbRideData = mkRideData <$> mbRide
            mbBookingData = mkBookingData <$> mbBooking
            language = fromMaybe ENGLISH (mbLanguage <|> person.language)
        fraudLogics <- if null offersByProduct then pure [] else getOffersFraudChecksLogics merchantOperatingCityId
        isMultipleOrNoDeviceIdExist <- mkIsMultipleOrNoDeviceIdExist fraudLogics person
        forM offersByProduct $ \(productId, offersForProduct) -> do
          filteredOffers <- applyOffersFraudChecksWithLogics fraudLogics offersForProduct mbRide mbBooking mbSearchReq mbRideData mbBookingData mbSearchReqData isMultipleOrNoDeviceIdExist isDriverNumberSameAsCustomer personOfferStats mbPersonStats person.hasTakenValidRide person.totalRidesCount
          translatedOffers <- translateOfferListResp merchantOperatingCityId language filteredOffers
          pure (productId, translatedOffers)
      else do
        let totalAmount = sum $ map (\(_, p, _) -> p.amount) products
            currency = maybe INR (\(_, p, _) -> p.currency) (listToMaybe products)
            basketItems = map (\(pid, p, _) -> Payment.Basket {id = pid, unitPrice = p.amount, quantity = 1}) products
            productsWithAmount = map (\(pid, p, _) -> (pid, p.amount)) products
        req <- mkOfferListReqWithBasket person totalAmount currency basketItems
        resp <- TPayment.offerList merchantId merchantOperatingCityId Nothing paymentServiceType Nothing person.clientSdkVersion req
        let offersByProduct = DPayment.splitOfferRespByProduct productsWithAmount resp
            mbRideData = mkRideData <$> mbRide
            mbBookingData = mkBookingData <$> mbBooking
        fraudLogics <- if null offersByProduct then pure [] else getOffersFraudChecksLogics merchantOperatingCityId
        isMultipleOrNoDeviceIdExist <- mkIsMultipleOrNoDeviceIdExist fraudLogics person
        forM offersByProduct $ \(productId, offersForProduct) -> do
          filteredOffers <- applyOffersFraudChecksWithLogics fraudLogics offersForProduct mbRide mbBooking mbSearchReq mbRideData mbBookingData mbSearchReqData isMultipleOrNoDeviceIdExist isDriverNumberSameAsCustomer personOfferStats mbPersonStats person.hasTakenValidRide person.totalRidesCount
          pure (productId, filteredOffers)
  let rideCurrencies = guard (isJust mbSearchReq || isJust mbBooking) *> map (\(pid, p, _) -> (pid, p.currency)) products
      roundDiscounts productId resp = maybe resp (\currency -> resp {Payment.offerResp = map (wholeDiscount currency) resp.offerResp}) (lookup productId rideCurrencies)
  pure $ map (\(productId, resp) -> (productId, overrideOfferListRespAutoApply autoApplyOfferCodes (roundDiscounts productId resp))) productOffers

wholeDiscount :: Currency -> Payment.OfferResp -> Payment.OfferResp
wholeDiscount currency offer@Payment.OfferResp {..}
  | getAccuracy currency == 0 = Payment.OfferResp {discountAmount = whole, finalOrderAmount = finalOrderAmount + discountAmount - whole, ..}
  | otherwise = offer
  where
    whole = fromIntegral (floor (discountAmount + 0.005) :: Integer)

-- | Records a step only for the ride search quote flow, so other offer callers don't skew it.
--   Calls 'withTime' directly because 'withTimeAPI' would add its flag fields to the constraints
--   of every offer caller, including all of Confirm; the metric is always on and the log always off.
timeQuoteOfferStep :: (MonadFlow m, CacheFlow m r) => Bool -> Text -> m a -> m a
timeQuoteOfferStep isQuoteFlow operationName action
  | isQuoteFlow = withTime "rideSearch" operationName False True action
  | otherwise = action

applyOffersFraudChecks :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, BeamFlow m r) => Id DMOC.MerchantOperatingCity -> Payment.OfferListResp -> Maybe DRide.Ride -> Maybe DRB.Booking -> Maybe SSR.SearchRequest -> Maybe Y.RideData -> Maybe Y.BookingData -> Maybe Y.SearchRequestData -> Maybe Bool -> Bool -> [DOfferStats.OfferStats] -> Maybe DPS.PersonStats -> Bool -> Maybe Int -> m Payment.OfferListResp
applyOffersFraudChecks merchantOperatingCityId offerListResp mbRideEntity mbBookingEntity mbSearchReqEntity mbRide mbBooking mbSearchReq isMultipleOrNoDeviceIdExist isDriverNumberSameAsCustomer personOfferStats mbPersonStats hasTakenValidRide totalRidesCount = do
  logics <- getOffersFraudChecksLogics merchantOperatingCityId
  applyOffersFraudChecksWithLogics logics offerListResp mbRideEntity mbBookingEntity mbSearchReqEntity mbRide mbBooking mbSearchReq isMultipleOrNoDeviceIdExist isDriverNumberSameAsCustomer personOfferStats mbPersonStats hasTakenValidRide totalRidesCount

-- | Same idea as 'getCumulativeOfferLogics': the fraud-check rules depend only on the city.
getOffersFraudChecksLogics :: (MonadFlow m, BeamFlow m r) => Id DMOC.MerchantOperatingCity -> m [A.Value]
getOffersFraudChecksLogics merchantOperatingCityId = do
  now <- getCurrentTime
  (logics, _version) <- TDL.getAppDynamicLogic (cast merchantOperatingCityId) LYT.OFFERS_FRAUD_CHECKS now Nothing Nothing
  pure logics

applyOffersFraudChecksWithLogics :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, BeamFlow m r) => [A.Value] -> Payment.OfferListResp -> Maybe DRide.Ride -> Maybe DRB.Booking -> Maybe SSR.SearchRequest -> Maybe Y.RideData -> Maybe Y.BookingData -> Maybe Y.SearchRequestData -> Maybe Bool -> Bool -> [DOfferStats.OfferStats] -> Maybe DPS.PersonStats -> Bool -> Maybe Int -> m Payment.OfferListResp
applyOffersFraudChecksWithLogics logics offerListResp mbRideEntity mbBookingEntity mbSearchReqEntity mbRide mbBooking mbSearchReq isMultipleOrNoDeviceIdExist isDriverNumberSameAsCustomer personOfferStats mbPersonStats hasTakenValidRide totalRidesCount =
  if null logics
    then pure offerListResp
    else do
      result <- LYTUtils.runLogics logics (OffersFraudChecksReq offerListResp mbRide mbBooking mbSearchReq isMultipleOrNoDeviceIdExist isDriverNumberSameAsCustomer personOfferStats mbPersonStats hasTakenValidRide totalRidesCount)
      case A.fromJSON result.result :: A.Result OffersFraudChecksResp of
        A.Success logicResult -> do
          let mbFailureReason = (T.strip <$> logicResult.failureReason) >>= (\reason -> if T.null reason then Nothing else Just reason)
          whenJust mbFailureReason $ \failureReason -> do
            whenJust (mbRideEntity <&> (.id)) $ \rideId -> QRide.updateOffersFraudCheckFailureReason rideId failureReason
            whenJust (mbBookingEntity <&> (.id)) $ \bookingId -> QBooking.updateOffersFraudCheckFailureReason bookingId failureReason
            whenJust (mbSearchReqEntity <&> (.id)) $ \searchReqId -> QSearchRequest.updateOffersFraudCheckFailureReason searchReqId failureReason
          pure logicResult.offerListResp
        A.Error err -> do
          logError $ "Failed to parse OFFERS_FRAUD_CHECKS result: " <> show err
          pure offerListResp

mkRideData :: DRide.Ride -> Y.RideData
mkRideData DRide.Ride {updatedAt = updatedAt', ..} =
  Y.RideData
    { updatedAt = updatedAt',
      ..
    }

-- | Only the fraud rules read this flag, so skip the lookup when there are none to run.
mkIsMultipleOrNoDeviceIdExist :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [A.Value] -> Person.Person -> m (Maybe Bool)
mkIsMultipleOrNoDeviceIdExist fraudLogics person =
  case person.deviceId of
    Just deviceId | not (null fraudLogics) -> do
      personsWithSameDeviceId <- QPerson.findUpToTwoByDeviceIdAndMerchantId deviceId person.merchantId
      pure $ Just (length personsWithSameDeviceId > 1)
    _ -> pure Nothing

mkIsDriverNumberSameAsCustomer :: Person.Person -> Maybe DRide.Ride -> Bool
mkIsDriverNumberSameAsCustomer person mbRide =
  let mbDriverMobileHash = mbRide >>= (.driverPhoneNumber) <&> (.hash)
      mbRiderMobileHash = person.mobileNumber <&> (.hash)
   in isJust mbDriverMobileHash && isJust mbRiderMobileHash && mbDriverMobileHash == mbRiderMobileHash

mkBookingData :: DRB.Booking -> Y.BookingData
mkBookingData DRB.Booking {fromLocation, initialPickupLocation, paymentMethodId = paymentMethodId', ..} =
  Y.BookingData
    { fromLocationId = fromLocation.id.getId,
      initialPickupLocationId = initialPickupLocation.id.getId,
      paymentMethodId = show <$> paymentMethodId',
      ..
    }

mkEstimateData :: DEstimate.Estimate -> Y.EstimateData
mkEstimateData DEstimate.Estimate {..} =
  Y.EstimateData
    { id = id.getId,
      requestId = requestId.getId,
      bppEstimateId = bppEstimateId.getId,
      status = show status,
      minTotalFare = totalFareRange.minFare,
      maxTotalFare = totalFareRange.maxFare,
      fareSettlementType = show <$> fareSettlementType,
      ..
    }

mkQuoteData :: DQuote.Quote -> Y.QuoteData
mkQuoteData DQuote.Quote {..} =
  Y.QuoteData
    { id = id.getId,
      requestId = requestId.getId,
      fareSettlementType = show <$> fareSettlementType,
      ..
    }

-- | The search an offer's rule reads: the search request before a booking, then what the booking keeps of it.
data OfferSearch = SearchOf SSR.SearchRequest | BookedSearchOf Y.SearchRequestData

offerSearchRequest :: OfferSearch -> Maybe SSR.SearchRequest
offerSearchRequest = \case
  SearchOf searchRequest -> Just searchRequest
  BookedSearchOf _ -> Nothing

offerSearchRequestData :: OfferSearch -> Y.SearchRequestData
offerSearchRequestData = \case
  SearchOf searchRequest -> mkSearchRequestData searchRequest
  BookedSearchOf searchRequestData -> searchRequestData

mkSearchRequestData :: SSR.SearchRequest -> Y.SearchRequestData
mkSearchRequestData SSR.SearchRequest {..} =
  Y.SearchRequestData
    { id = id.getId,
      riderId = riderId.getId,
      clientId = fmap (.getId) clientId,
      merchantId = merchantId.getId,
      merchantOperatingCityId = merchantOperatingCityId.getId,
      riderPreferredOption = show riderPreferredOption,
      fromLocationId = fromLocation.id.getId,
      toLocationId = (.id.getId) <$> toLocation,
      stopsCount = length stops,
      selectedPaymentMethodId = show <$> selectedPaymentMethodId,
      selectedPaymentInstrument = show <$> selectedPaymentInstrument,
      clientBundleVersion = show <$> clientBundleVersion,
      clientSdkVersion = show <$> clientSdkVersion,
      clientConfigVersion = show <$> clientConfigVersion,
      cloudType = show <$> cloudType,
      backendConfigVersion = show <$> backendConfigVersion,
      initiatedBy = show <$> initiatedBy,
      vehicleCategory = show <$> vehicleCategory,
      searchMode = show <$> searchMode,
      fromLocation = Just (mkSearchLocationData fromLocation),
      toLocation = mkSearchLocationData <$> toLocation,
      ..
    }

mkSearchLocationData :: DLoc.Location -> Y.SearchLocationData
mkSearchLocationData loc =
  Y.SearchLocationData
    { lat = loc.lat,
      lon = loc.lon,
      geohash = T.pack <$> Geohash.encode 9 (loc.lat, loc.lon),
      title = loc.address.title,
      placeId = loc.address.placeId,
      area = loc.address.area,
      areaCode = loc.address.areaCode
    }

mkOfferListReqWithBasket :: (MonadFlow m, EncFlow m r, EsqDBReplicaFlow m r, CacheFlow m r, EsqDBFlow m r) => Person.Person -> HighPrecMoney -> Currency -> [Payment.Basket] -> m Payment.OfferListReq
mkOfferListReqWithBasket person totalAmount currency basketItems = do
  now <- getCurrentTime
  email <- mapM decrypt person.email
  personPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
  deviceIdentifier <- getDeviceIdentifier person
  staticCustomerId <- SLUtils.getStaticCustomerId person personPhone
  let offerOrder = Payment.OfferOrder {orderId = Nothing, amount = totalAmount, currency = currency, basket = basketItems}
      customerReq = Payment.OfferCustomer {customerId = person.id.getId, email = email, mobile = Just personPhone}
  return
    Payment.OfferListReq
      { order = offerOrder,
        customer = Just customerReq,
        planId = fromMaybe staticCustomerId deviceIdentifier,
        paymentMode = staticCustomerId,
        registrationDate = addUTCTime 19800 now,
        dutyDate = addUTCTime 19800 now,
        numOfRides = 0,
        offerListingMetric = Nothing,
        staticCustomerId = Just staticCustomerId,
        deviceImei = deviceIdentifier,
        membershipStatus = Nothing,
        udf2Override = Nothing
      }

getDeviceIdentifier :: (MonadFlow m, EncFlow m r) => Person.Person -> m (Maybe Text)
getDeviceIdentifier person = do
  imeiNumber <- decrypt `mapM` person.imeiNumber
  return $ person.deviceId <|> imeiNumber
