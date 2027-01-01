{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Confirm where

import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import qualified BecknV2.OnDemand.Utils.Common as BecknUtils
import Control.Applicative ((<|>))
import Control.Monad.Extra (anyM, maybeM)
import qualified Data.HashMap.Strict as HM
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Domain.Action.UI.Estimate as UEstimate
import qualified Domain.Action.UI.Quote as DQuote
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingPartiesLink as DBPL
import qualified Domain.Types.BookingStatus as DRB
import Domain.Types.CancellationReason
import qualified Domain.Types.DeliveryDetails as DTDD
import qualified Domain.Types.DriverOffer as Fields
import qualified Domain.Types.Estimate as Fields
import qualified Domain.Types.EstimateStatus as DEstimate
import qualified Domain.Types.Exophone as DExophone
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.InsuranceConfig as Fields
import qualified Domain.Types.InterCityDetails as Fields
import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.OfferEntity as DOfferEntity
import qualified Domain.Types.ParcelDetails as Fields
import qualified Domain.Types.ParcelType as DParcel
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PersonFlowStatus as DPFS
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.RentalDetails as Fields
import qualified Domain.Types.SearchRequest as DSReq
import qualified Domain.Types.SearchRequestPartiesLink as Fields
import Domain.Types.SharedRoute (SharedRunSpec)
import qualified Domain.Types.SpecialZoneQuote as Fields
import qualified Domain.Types.Trip as Trip
import qualified Domain.Types.VehicleVariant as DV
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.External.Types
import Kernel.Prelude
import Kernel.Randomizer (getRandomElement)
import Kernel.Storage.Esqueleto.Config
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Payment.Domain.Action as Fields
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import Lib.SessionizerMetrics.Types.Event
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.BetterDriverEligibility (decideBetterDriverEligibility)
import qualified SharedLogic.DisplayBookingId as DBI
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import SharedLogic.MerchantPaymentMethod
import qualified SharedLogic.Offer as SOffer
import SharedLogic.OneShotAssignTimer (OneShotTimerFlow, StepTimer, oneShotStepTimer, timeOneShotStep)
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.Reschedule as SReschedule
import qualified SharedLogic.RiderPayment.BeforeConfirm as BeforeConfirm
import qualified SharedLogic.Settlement as Settlement
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Exophone as CQExophone
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as QMPM
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.Exophone (ExophoneDimensions (..))
import Storage.ConfigPilot.Config.InsuranceConfig (InsuranceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantPaymentMethod (MerchantPaymentMethodDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import qualified Storage.Queries.Booking as QRideB
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.Estimate as QEstimate
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.OfferEntity as QOfferEntity
import qualified Storage.Queries.ParcelDetails as QParcel
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SearchRequest as QSReq
import qualified Storage.Queries.SearchRequestPartiesLink as QSRPL
import qualified Storage.Queries.Transformers.Booking as QTB
import Tools.Error
import Tools.Event
import qualified Tools.Fields as Fields
import TransactionLogs.Types

data DConfirmReq = DConfirmReq
  { personId :: Id DP.Person,
    quote :: DQuote.Quote,
    dashboardAgentId :: Maybe Text,
    paymentMethodId :: Maybe Payment.PaymentMethodId,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    merchant :: DM.Merchant,
    -- | One-shot assignment (internal oneShotAssign API): the BPP booking already
    -- exists, so the booking row is born TRIP_ASSIGNED with the BPP-known fields set —
    -- no NEW -> TRIP_ASSIGNED staircase. Nothing on every Beckn/UI path.
    mbOneShotDetails :: Maybe OneShotConfirmDetails,
    -- | Better-driver swap: replaces an already-active booking for the same rider, so
    -- the active-booking guard must not fire. Nothing on every other path.
    mbBetterDriverSwapDetails :: Maybe BetterDriverSwapDetails,
    supportsBookingDeposit :: Maybe Bool,
    -- | The group's counts, set only for a quote whose fare policy has the feature on.
    numberOfPassengers :: Maybe Int,
    numberOfCheckInBags :: Maybe Int,
    numberOfCabinBags :: Maybe Int
  }

-- | BPP-computed booking fields that legacy receives via init/on_init but one-shot
-- must set at build time (single write).
data OneShotConfirmDetails = OneShotConfirmDetails
  { bppBookingId :: Id DRB.BPPBooking,
    commission :: Maybe HighPrecMoney,
    paymentCharge :: Maybe HighPrecMoney,
    paymentChargeBearer :: Maybe Text,
    betterDriverAbortRadiusMeters :: Maybe Meters
  }

newtype BetterDriverSwapDetails = BetterDriverSwapDetails
  { oldBookingId :: Id DRB.Booking
  }

data DConfirmRes = DConfirmRes
  { providerId :: Text,
    providerUrl :: BaseUrl,
    itemId :: Text,
    fromLoc :: DL.Location,
    toLoc :: Maybe DL.Location,
    stops :: [DL.Location],
    vehicleVariant :: DV.VehicleVariant,
    bppQuoteId :: Text,
    booking :: DRB.Booking,
    riderPhone :: Maybe Text,
    riderName :: Maybe Text,
    searchRequestId :: Id DSReq.SearchRequest,
    merchant :: DM.Merchant,
    city :: Context.City,
    maxEstimatedDistance :: Maybe Distance,
    paymentMethodInfo :: Maybe DMPM.PaymentMethodInfo,
    isStripe :: Bool,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    confirmResDetails :: Maybe DConfirmResDetails,
    isAdvanceBookingEnabled :: Maybe Bool,
    isInsured :: Maybe Bool,
    insuredAmount :: Maybe Text,
    paymentMode :: Maybe DMPM.PaymentMode,
    riderGender :: Maybe Text,
    bookingOfferEntity :: Maybe DOfferEntity.OfferEntity,
    fixedPriceRedemptionMethod :: Maybe DOffer.DriverRedemptionMethod,
    paymentChargeDetails :: Maybe PaymentCharge.PaymentChargeDetails,
    bookingFeePending :: Bool,
    numberOfPassengers :: Maybe Int,
    numberOfCheckInBags :: Maybe Int,
    numberOfCabinBags :: Maybe Int,
    -- | A seat on a shared-route run: the run it is on, sent to the BPP in the init (tag group SHARED_RUN_INFO) so
    -- the run is made from the first seat's init. Nothing for every other booking; the corporate shuttle sets it
    -- (SharedLogic.CorporateShuttle.Trips) before sending the init.
    sharedRun :: Maybe SharedRunSpec
  }
  deriving (Show, Generic)

data DConfirmResDetails = DConfirmResDelivery DTDD.DeliveryDetails
  deriving (Show, Generic)

initTriggerLockKey :: Id DSReq.SearchRequest -> Text
initTriggerLockKey searchRequestId = "Customer:Init:Trigger:SearchRequestId:-" <> searchRequestId.getId

tryInitTriggerLock :: (Redis.HedisFlow m r) => Id DSReq.SearchRequest -> m Bool
tryInitTriggerLock searchRequestId = do
  let lockExpiryTime = 10 -- Note: this value should be decided based on the delay between consecutive quotes in on_select api & also considering reallocation.
  Redis.tryLockRedis (initTriggerLockKey searchRequestId) lockExpiryTime

-- | Deliberate escape hatch for the one-shot assign handler ONLY: it serializes all
-- attempts for a transaction behind its own waiting lock, so when booking creation
-- fails before the booking row exists it can safely release this gate — otherwise the
-- BPP's immediate retry dies on the dead attempt's un-released 10s acquire
-- ("Booking creation lock already held", seen in prod) and a winnable assignment is
-- cancelled. Beckn/UI callers must NOT release: for them the TTL is the exclusion.
releaseInitTriggerLock :: (Redis.HedisFlow m r) => Id DSReq.SearchRequest -> m ()
releaseInitTriggerLock = Redis.unlockRedis . initTriggerLockKey

-- | Capture pending payment before allowing new ride.
-- Finds rides with uncaptured payment (Initiated or NotInitiated), attempts capture.
-- Success -> allow new ride. Failure -> block ride; user can retry via Get Dues / Clear Dues.
-- | SIMPLIFIED: Check for failed invoices on most recent ride and block new ride if found
-- Uses invoice-based approach instead of ride.payment_status
confirm ::
  ( EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    EventStreamFlow m r,
    HasField "shortDurationRetryCfg" r RetryCfg,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl, "nwAddress" ::: BaseUrl, "version" ::: DeploymentVersion],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    EncFlow m r,
    SchedulerFlow r,
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "blackListedJobs" r [Text],
    Finance.HasActorInfo m r,
    OneShotTimerFlow m r
  ) =>
  DConfirmReq ->
  m DConfirmRes
confirm DConfirmReq {..} = do
  let isOneShot = isJust mbOneShotDetails
  now <- getCurrentTime
  when (quote.validTill < now) $ throwError (InvalidRequest $ "Quote expired " <> show quote.id) -- init validation check
  (bppQuoteId, mbEsimateId) <- timeOneShotStep isOneShot "createBooking.readEstimate" $ getBppQuoteId now quote.quoteDetails
  searchRequest <- timeOneShotStep isOneShot "createBooking.readSearchRequest" $ QSReq.findById quote.requestId >>= fromMaybeM (SearchRequestNotFound quote.requestId.getId)
  person <- timeOneShotStep isOneShot "createBooking.readPerson" $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  when (merchant.onlinePayment && paymentInstrument `notElem` [Just DMPM.Cash, Just DMPM.BoothOnline]) $ do
    when (isNothing paymentMethodId) $ throwError PaymentMethodRequired
    whenJust paymentMethodId $ \pmId ->
      SPayment.updateDefaultPersonPaymentMethodId person pmId -- Make payment method as default payment method for customer
      -- Rescheduling (static quotes only): this confirm is the rider's accept, so it gets the
      -- authoritative check. The new booking replaces the old one the way a better-driver swap does
      -- (past the active-booking check, recorded in supersededByBookingId); the old booking stays live
      -- until on_confirm retires it.
  mbRescheduleSource <- case searchRequest.rescheduledFromBookingId of
    Nothing -> pure Nothing
    Just oldBookingId -> Just <$> (SReschedule.findActiveRescheduleSource searchRequest >>= fromMaybeM (RescheduleBookingNotActive $ "booking " <> oldBookingId <> " is no longer live"))
  whenJust mbRescheduleSource $ \oldBooking -> do
    SReschedule.validateRescheduleAccept personId merchant searchRequest oldBooking quote.providerId quote.vehicleServiceTierType quote.tripCategory
    SReschedule.acquireRescheduleLock searchRequest oldBooking
  let mbReplacedBooking = mbBetterDriverSwapDetails <|> ((\oldBooking -> BetterDriverSwapDetails {oldBookingId = oldBooking.id}) <$> mbRescheduleSource)
  activeBooking <- timeOneShotStep isOneShot "createBooking.activeBookingCheck" $ QRideB.findLatestSelfAndPartyBookingByRiderIdTimed (oneShotStepTimer isOneShot "createBooking.activeBookingCheck") personId --This query also checks for booking parties
  case activeBooking of
    -- a seat on a shared-route run is a standing commute next to the rider's rides, never the one active booking
    Just booking | isNothing mbReplacedBooking && not (isMeterRide quote.quoteDetails) && not (isSharedRouteQuote quote) -> DQuote.processActiveBooking booking searchRequest.isDashboardRequest OnConfirm
    _ -> pure ()

  existingBookingForQuote <- timeOneShotStep isOneShot "createBooking.existingBookingForQuote" $ QRideB.findByQuoteId (Just quote.id)
  whenJust existingBookingForQuote $ \existingBooking ->
    unless (existingBooking.status `elem` DRB.terminalBookingStatus) $
      throwError $ InvalidRequest ("Booking already exists for quoteId: " <> quote.id.getId)
  -- when (searchRequest.validTill < now) $
  --   throwError SearchRequestExpired
  unless (searchRequest.riderId == personId) $ QSReq.updateRiderId personId searchRequest.id
  let fromLocation = searchRequest.fromLocation
      mbToLocation = searchRequest.toLocation
  let merchantOperatingCityId = searchRequest.merchantOperatingCityId
  city <- timeOneShotStep isOneShot "createBooking.readCity" $ CQMOC.findById merchantOperatingCityId >>= fmap (.city) . fromMaybeM (MerchantOperatingCityNotFound merchantOperatingCityId.getId)
  exophone <- timeOneShotStep isOneShot "createBooking.findExophone" $ findRandomExophone (oneShotStepTimer isOneShot "createBooking.findExophone") merchantOperatingCityId
  -- the driver platform decides what is a scheduled ride (its buffer before the pickup); it said so in its on_search
  let isScheduled = searchRequest.isScheduled == Just True
  let driverPreference = extractDriverPreference person.customerNammaTags
  -- A quote confirm carries the counts itself; an estimate booking has them from select.
  let searchRequestWithLuggage =
        searchRequest
          { DSReq.numberOfPassengers = maybe searchRequest.numberOfPassengers Just numberOfPassengers,
            DSReq.numberOfCheckInBags = maybe searchRequest.numberOfCheckInBags Just numberOfCheckInBags,
            DSReq.numberOfCabinBags = maybe searchRequest.numberOfCabinBags Just numberOfCabinBags
          }
  -- requiresPaymentBeforeConfirm and the deposit amount are decided below, once the row exists, by the
  -- Charges the city's policy times BeforeConfirm (SharedLogic.RiderPayment.BeforeConfirm)
  (builtBooking, bookingParties) <- timeOneShotStep isOneShot "createBooking.buildBooking" $ buildBooking (oneShotStepTimer isOneShot "createBooking.buildBooking") merchant personId searchRequestWithLuggage bppQuoteId quote fromLocation mbToLocation exophone now Nothing paymentMethodId paymentInstrument isScheduled searchRequest.disabilityTag searchRequest.configInExperimentVersions person.paymentMode dashboardAgentId False driverPreference mbOneShotDetails Nothing
  -- One-shot bookings already have a driver, so decide here if the rider can look for a better one, and save it
  -- with the booking. Other bookings decide this later, when a driver is assigned.
  mbBetterDriverEligible <-
    if isOneShot
      then Just <$> timeOneShotStep isOneShot "createBooking.betterDriverEligibility" (decideBetterDriverEligibility (isJust mbBetterDriverSwapDetails) builtBooking)
      else pure Nothing
  let booking0 = (maybe builtBooking (`SReschedule.forReplacementOf` builtBooking) mbRescheduleSource) {DRB.eligibleForBetterDriverSearch = mbBetterDriverEligible}
  mbFixedPriceTerms <- timeOneShotStep isOneShot "createBooking.offerTerms" $ maybe (pure Nothing) SOffer.fixedPriceTerms booking0.selectedOfferId
  mbBookingOfferEntity <-
    case booking0.selectedOfferId of
      Just offerId -> do
        fareBreakups <- timeOneShotStep isOneShot "createBooking.offerFareBreakup" $ SFareBreakupInfo.getFareBreakupsWithFallback quote.id.getId DFareBreakup.QUOTE (pure [])
        let (fareCtx, offerBaseAmount) = SOffer.offerFareCtx booking0.fareSettlementType booking0.estimatedTotalFare.amount fareBreakups
            offerBasePrice = mkPrice (Just booking0.estimatedTotalFare.currency) offerBaseAmount
        -- A list pinned at select keeps the terms select sent to the driver side; the offer's list is used only when none was pinned.
        let includedCharges = quote.fixedPriceIncludedCharges <|> ((.includedCharges) <$> mbFixedPriceTerms)
        mbListedOfferDetails <- timeOneShotStep isOneShot "createBooking.offerDetails" $ SOffer.getSelectedOfferDetailsWithBasket searchRequest.merchantId person.id merchantOperatingCityId DOrder.RideHailing (show quote.vehicleServiceTierType) offerBasePrice offerId includedCharges fareCtx Nothing (Just booking0) (Just (SOffer.SearchOf searchRequest))
        -- The fixed price the rider was shown at select is kept even when it no longer qualifies, as they confirm on that price.
        mbOfferDetails <- case (mbListedOfferDetails, quote.fixedPriceIncludedCharges) of
          (Nothing, Just pinnedCharges) | quote.selectedOfferId == Just offerId -> SOffer.shownFixedPriceOfferDetails offerId pinnedCharges offerBasePrice fareCtx
          _ -> pure mbListedOfferDetails
        case mbOfferDetails of
          Just (offerDetails, computed) -> do
            bookingOfferId <- generateGUID
            -- A fixed price's discount depends on the quote's lines (pet and luggage are added at select), so it is priced on the quote.
            let (entityDiscount, entityAmountSaved, entityPostOfferAmount) = case mfilter (> 0) quote.selectedOfferDiscountAmount of
                  Just pinnedDiscount
                    | computed.discountAmount > 0 && isNothing includedCharges ->
                      let applied = maybe pinnedDiscount (\(fare, breakupLines) -> FB.clampDiscount fare breakupLines pinnedDiscount) fareCtx
                       in (pinnedDiscount, applied + computed.payoutAmount, maybe computed.postOfferAmount (subtract applied . fst) fareCtx)
                  _ -> (computed.discountAmount, computed.amountSaved, computed.postOfferAmount)
            return $
              Just $
                DOfferEntity.OfferEntity
                  { id = bookingOfferId,
                    entityId = booking0.id.getId,
                    entityType = DOfferEntity.BOOKING,
                    offerId = offerDetails.offerId,
                    offerCode = offerDetails.offerCode,
                    offerTitle = offerDetails.offerTitle,
                    offerDescription = offerDetails.offerDescription,
                    offerTnc = offerDetails.offerTnc,
                    offerSponsoredBy = offerDetails.offerSponsoredBy,
                    autoApply = offerDetails.autoApply,
                    isHidden = offerDetails.isHidden,
                    discountAmount = entityDiscount,
                    payoutAmount = computed.payoutAmount,
                    amountSaved = entityAmountSaved,
                    postOfferAmount = entityPostOfferAmount,
                    frequencyType = offerDetails.frequencyType,
                    appliedCount = offerDetails.appliedCount,
                    maxApplyCount = offerDetails.maxApplyCount,
                    showMilestoneCard = offerDetails.showMilestoneCard,
                    fixedPriceIncludedCharges = includedCharges,
                    merchantId = searchRequest.merchantId,
                    merchantOperatingCityId = merchantOperatingCityId,
                    createdAt = now,
                    updatedAt = now
                  }
          Nothing -> return Nothing
      Nothing -> return Nothing
  -- Through init the driver side learns only of an offer recorded here, so one that does not qualify now (and, for a
  -- fixed price, was not shown at select) is not kept.
  -- A one-shot booking's driver side already holds the discount select sent, so it keeps the offer.
  let dropsOffer = isNothing mbOneShotDetails && isNothing mbBookingOfferEntity
      bookingWithOffer = if dropsOffer then booking0 {DRB.selectedOfferId = Nothing} else booking0
  when dropsOffer $
    whenJust booking0.selectedOfferId $ \offerId ->
      logInfo $ "Offer " <> offerId <> " not kept on booking " <> booking0.id.getId <> ": it does not qualify at confirm"
  -- check also for the booking parties
  timeOneShotStep isOneShot "createBooking.partiesActiveCheck" $ checkIfActiveRidePresentForParties bookingParties
  timeOneShotStep isOneShot "createBooking.insertBooking" $ QRideB.createBookingTimed (oneShotStepTimer isOneShot "createBooking.insertBooking") bookingWithOffer
  timeOneShotStep isOneShot "createBooking.saveParties" $ void $ QBPL.createMany bookingParties
  whenJust mbReplacedBooking $ \swapDetails ->
    timeOneShotStep isOneShot "createBooking.supersedeOldBooking" $ QRideB.updateSupersededByBookingId swapDetails.oldBookingId (Just booking0.id)
  -- Every Charge the city's policy collects before confirm (a deposit, a booth rider's prepaid fare) is
  -- planned and reserved now; the confirm is withheld while any of them waits for money. A reschedule
  -- plans nothing: the old booking's Charges move onto this one at on_confirm.
  planned <-
    if isJust mbRescheduleSource
      then pure BeforeConfirm.PlanOutcome {awaitingFunds = False, depositAmount = Nothing, payWindowSeconds = 0}
      else timeOneShotStep isOneShot "createBooking.planBeforeConfirm" $ BeforeConfirm.planAtConfirm (oneShotStepTimer isOneShot "createBooking.planBeforeConfirm") bookingWithOffer quote supportsBookingDeposit
  let booking =
        bookingWithOffer
          { DRB.requiresPaymentBeforeConfirm = planned.awaitingFunds,
            DRB.bookingDepositAmount = booking0.bookingDepositAmount <|> planned.depositAmount
          }
  when planned.awaitingFunds $
    QRideB.updateRequiresPaymentBeforeConfirm booking.id True
  whenJust planned.depositAmount $ \amount ->
    QRideB.updateBookingDepositAmount booking.id (Just amount)
  riderPhone <- timeOneShotStep isOneShot "createBooking.riderPhone" $ confirmRiderPhone (oneShotStepTimer isOneShot "createBooking.riderPhone") searchRequest person booking
  timeOneShotStep isOneShot "createBooking.bookingCreatedEvent" $ triggerBookingCreatedEvent BookingEventData {booking = booking}
  whenJust mbBookingOfferEntity $ \bookingOfferEntity -> do
    timeOneShotStep isOneShot "createBooking.saveOffer" $ QOfferEntity.create bookingOfferEntity
  if planned.awaitingFunds
    then
      void $
        QPFS.updateStatusWithTtl
          personId
          DPFS.WAITING_FOR_BOOKING_FEE_PAYMENT
            { bookingId = booking.id,
              validTill = addUTCTime (fromIntegral planned.payWindowSeconds) booking.createdAt,
              fareProductType = Just (QTB.getFareProductType booking.bookingDetails),
              tripCategory = booking.tripCategory
            }
          (planned.payWindowSeconds + 60)
    else
      unless isScheduled $
        timeOneShotStep isOneShot "createBooking.updateFlowStatus" $ void $ QPFS.updateStatus personId DPFS.WAITING_FOR_DRIVER_ASSIGNMENT {bookingId = booking.id, validTill = searchRequest.validTill, fareProductType = Just (QTB.getFareProductType booking.bookingDetails), tripCategory = booking.tripCategory}
  timeOneShotStep isOneShot "createBooking.completeEstimate" $ whenJust mbEsimateId $ QEstimate.updateStatus DEstimate.COMPLETED
  confirmResDetails <- case quote.tripCategory of
    Just (Trip.Delivery _) -> Just <$> makeDeliveryDetails booking bookingParties
    _ -> return Nothing

  -- FIXME Currently paymentMethodId used in two different ways. Find better way to differentiate between these two
  (paymentMethodInfo, isStripe) <- timeOneShotStep isOneShot "createBooking.paymentMethod" $ case paymentMethodId of
    Nothing -> pure (Nothing, False)
    Just paymentMethodId' -> do
      getOneConfig (MerchantPaymentMethodDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, configId = Just paymentMethodId'}) (Just (maybeToList <$> QMPM.findById (Id paymentMethodId'))) >>= \case
        Just merchantPaymentMethod -> do
          -- 1. merchantPaymentMethod.id from db
          pure (Just $ mkPaymentMethodInfo merchantPaymentMethod, False)
        Nothing -> do
          -- 2. paymentMethodId which provided by Stripe SDK
          if merchant.onlinePayment && paymentInstrument `notElem` [Just DMPM.Cash, Just DMPM.BoothOnline]
            then pure (Nothing, True)
            else pure (Nothing, False)

  paymentChargeDetails <- timeOneShotStep isOneShot "createBooking.paymentCharge" $ Settlement.resolvePaymentChargeDetails merchantOperatingCityId paymentInstrument
  pure $ mkDConfirmRes merchant person searchRequest quote booking bppQuoteId city riderPhone ConfirmPayment {..} confirmResDetails mbBookingOfferEntity (mbFixedPriceTerms >>= (.driverRedemptionMethod)) planned.awaitingFunds (numberOfPassengers, numberOfCheckInBags, numberOfCabinBags) Nothing
  where
    isSharedRouteQuote q = Trip.hasSharedRouteTrip q.tripCategory

    isMeterRide = \case
      DQuote.MeterRideDetails _ -> True
      _ -> False

    getBppQuoteId now = \case
      DQuote.OneWayDetails details -> pure (details.quoteId, Nothing)
      DQuote.AmbulanceDetails driverOffer -> getBppQuoteIdFromDriverOffer driverOffer now
      DQuote.DeliveryDetails driverOffer -> getBppQuoteIdFromDriverOffer driverOffer now
      DQuote.RentalDetails rentalDetails -> pure (rentalDetails.id.getId, Nothing)
      DQuote.DriverOfferDetails driverOffer -> getBppQuoteIdFromDriverOffer driverOffer now
      DQuote.OneWaySpecialZoneDetails details -> pure (details.quoteId, Nothing)
      DQuote.InterCityDetails details -> pure (details.id.getId, Nothing)
      DQuote.MeterRideDetails details -> pure (details.quoteId, Nothing)
      -- EasyBookingDetails reuses RentalDetails's shape, so `.id` is the bpp quote id, same as Rental above.
      DQuote.EasyBookingDetails details -> pure (details.id.getId, Nothing)

    getBppQuoteIdFromDriverOffer driverOffer now = do
      estimate <- QEstimate.findById driverOffer.estimateId >>= fromMaybeM EstimateNotFound
      when (UEstimate.isCancelled estimate.status) $ throwError $ EstimateCancelled estimate.id.getId
      when (driverOffer.validTill < now) $ throwError $ QuoteExpired quote.id.getId
      pure (driverOffer.bppQuoteId, Just estimate.id)

    checkIfActiveRidePresentForParties :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [DBPL.BookingPartiesLink] -> m ()
    checkIfActiveRidePresentForParties bookingParties = do
      let partyIds = map (.partyId) bookingParties
      isActiveBookingPresentForAnyParty <- anyM (\partyId -> isJust <$> QRideB.findLatestSelfAndPartyBookingByRiderId partyId) partyIds
      when isActiveBookingPresentForAnyParty $ throwError $ InvalidRequest "ACTIVE_BOOKING_PRESENT_FOR_OTHER_INVOLVED_PARTIES"

    makeDeliveryDetails :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r) => DRB.Booking -> [DBPL.BookingPartiesLink] -> m DConfirmResDetails
    makeDeliveryDetails booking bookingParties = do
      senderParty <- fromMaybeM (InternalError "SenderParty not found") $ find (\party -> party.partyType == Trip.DeliveryParty Trip.Sender) bookingParties
      receiverParty <- fromMaybeM (InternalError "ReceiverParty not found") $ find (\party -> party.partyType == Trip.DeliveryParty Trip.Receiver) bookingParties
      senderPerson <- QPerson.findById senderParty.partyId >>= fromMaybeM (PersonDoesNotExist senderParty.partyId.getId)
      encSenderMobileNumber <- senderPerson.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber")
      receiverPerson <- QPerson.findById receiverParty.partyId >>= fromMaybeM (PersonDoesNotExist receiverParty.partyId.getId)
      encReceiverMobileNumber <- receiverPerson.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber")
      senderMobileNumber <- decrypt encSenderMobileNumber
      receiverMobileNumber <- decrypt encReceiverMobileNumber
      toLocation <- case booking.bookingDetails of
        DRB.DeliveryDetails details -> return details.toLocation
        _ -> throwError (InternalError $ "DeliveryBookingDetails not found for booking" <> booking.id.getId)
      (Trip.DeliveryParty initiatedBy) <- booking.initiatedBy & fromMaybeM (InternalError $ "BookingInitiatedBy not found for booking" <> booking.id.getId)
      let (parcelType, parcelQuantity) = case booking.bookingDetails of
            DRB.DeliveryDetails details -> (Just details.parcelType, details.parcelQuantity)
            _ -> (Nothing, Nothing)
      return $
        DConfirmResDelivery $
          DTDD.DeliveryDetails
            { senderDetails =
                DTDD.PersonDetails
                  { DTDD.name = senderParty.partyName,
                    DTDD.phoneNumber = senderMobileNumber,
                    DTDD.countryCode = Nothing,
                    DTDD.address = booking.fromLocation.address
                  },
              receiverDetails =
                DTDD.PersonDetails
                  { DTDD.name = receiverParty.partyName,
                    DTDD.phoneNumber = receiverMobileNumber,
                    DTDD.countryCode = Nothing,
                    DTDD.address = toLocation.address
                  },
              DTDD.initiatedAs = initiatedBy,
              ..
            }

-- | How the booking pays, as the confirm resolved it; a booking that settles nothing at confirm pays with none of it.
data ConfirmPayment = ConfirmPayment
  { paymentMethodInfo :: Maybe DMPM.PaymentMethodInfo,
    isStripe :: Bool,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    paymentChargeDetails :: Maybe PaymentCharge.PaymentChargeDetails
  }

-- | The confirm's answer, what the BPP's init is built from (Beckn.ACL.Init): the booking with its search, quote and
-- rider. The corporate shuttle builds it the same way for a seat it sends on its own (SharedLogic.CorporateShuttle.Trips).
mkDConfirmRes ::
  DM.Merchant ->
  DP.Person ->
  DSReq.SearchRequest ->
  DQuote.Quote ->
  DRB.Booking ->
  Text ->
  Context.City ->
  Maybe Text ->
  ConfirmPayment ->
  Maybe DConfirmResDetails ->
  Maybe DOfferEntity.OfferEntity ->
  Maybe DOffer.DriverRedemptionMethod ->
  Bool ->
  (Maybe Int, Maybe Int, Maybe Int) ->
  Maybe SharedRunSpec ->
  DConfirmRes
mkDConfirmRes merchant person searchRequest quote booking bppQuoteId city riderPhone ConfirmPayment {..} confirmResDetails bookingOfferEntity fixedPriceRedemptionMethod bookingFeePending (numberOfPassengers, numberOfCheckInBags, numberOfCabinBags) sharedRun =
  DConfirmRes
    { providerId = quote.providerId,
      providerUrl = quote.providerUrl,
      itemId = booking.bppEstimateId,
      fromLoc = searchRequest.fromLocation,
      toLoc = searchRequest.toLocation,
      stops = searchRequest.stops,
      vehicleVariant = DV.castServiceTierToVariant quote.vehicleServiceTierType,
      riderName = person.firstName,
      searchRequestId = searchRequest.id,
      maxEstimatedDistance = searchRequest.maxDistance,
      isAdvanceBookingEnabled = searchRequest.isAdvanceBookingEnabled,
      isInsured = Just booking.isInsured,
      insuredAmount = booking.driverInsuredAmount,
      paymentMode = booking.paymentMode,
      riderGender = Just (show person.gender),
      ..
    }

-- | The rider's number as the BPP may have it: the real one for a value-add partner (a dashboard booking without one
-- gets a placeholder), else the booking's exophone.
confirmRiderPhone :: (CacheFlow m r, EsqDBFlow m r, EncFlow m r) => StepTimer m -> DSReq.SearchRequest -> DP.Person -> DRB.Booking -> m (Maybe Text)
confirmRiderPhone timer searchRequest person booking = do
  isValueAddNP <- timer "valueAddCheck" $ CQVAN.isValueAddNP booking.providerId
  if isValueAddNP
    then do
      mbDecrypted <- timer "decrypt" $ mapM decrypt person.mobileNumber
      pure $ case mbDecrypted of
        Just _ -> mbDecrypted
        Nothing | searchRequest.isDashboardRequest == Just True -> Just "1111111111"
        Nothing -> Nothing
    else pure . Just $ "0" <> booking.primaryExophone

buildBooking ::
  ( EsqDBFlow m r,
    MonadFlow m,
    CacheFlow m r,
    HasFlowEnv m r '["version" ::: DeploymentVersion]
  ) =>
  StepTimer m ->
  DM.Merchant ->
  Id DP.Person ->
  DSReq.SearchRequest ->
  Text ->
  DQuote.Quote ->
  DL.Location ->
  Maybe DL.Location ->
  DExophone.Exophone ->
  UTCTime ->
  Maybe Text ->
  Maybe Payment.PaymentMethodId ->
  Maybe DMPM.PaymentInstrument ->
  Bool ->
  Maybe Text ->
  [LYT.ConfigVersionMap] ->
  Maybe DMPM.PaymentMode ->
  Maybe Text ->
  Bool ->
  Maybe [Text] ->
  -- | One-shot assignment: booking is born TRIP_ASSIGNED with the BPP fields set (single write)
  Maybe OneShotConfirmDetails ->
  -- | the deposit this booking carries; Nothing at confirm, set once the city's before-confirm Charges are planned
  Maybe HighPrecMoney ->
  m (DRB.Booking, [DBPL.BookingPartiesLink])
buildBooking timer merchant riderId searchRequest bppQuoteId quote fromLoc mbToLoc exophone now otpCode paymentMethodId paymentInstrument isScheduled disabilityTag configInExperimentVersions paymentMode dashboardAgentId requiresPaymentBeforeConfirm driverPreference mbOneShotDetails bookingDepositAmount = do
  id <- generateGUID
  let bookingId = Id id
  displayBookingId <- timer "displayId" $ Just <$> DBI.generateDisplayBookingId merchant.shortId bookingId now
  bookingDetails <- timer "details" buildBookingDetails
  bookingParties <- timer "parties" $ buildPartiesLinks id
  deploymentVersion <- asks (.version)
  (isInsured, insuredAmount, driverInsuredAmount) <- timer "insuranceConfig" isBookingInsured
  -- rider's original pickup/drop from the parent search (This is related to walk and save feature)
  mbParentSearchRequestLocationInfo <- case searchRequest.parentSearchRequestId of
    Nothing -> do
      logDebug $ "SharedLogic.Confirm.buildBooking: no parent search request for search request " <> searchRequest.id.getId
      pure Nothing
    Just parentSearchRequestId -> do
      mbParentSearchRequest <- timer "parentSearchRequest" $ QSReq.findById parentSearchRequestId
      case mbParentSearchRequest of
        Nothing -> do
          logDebug $ "SharedLogic.Confirm.buildBooking: parent search request " <> parentSearchRequestId.getId <> " not found for shadow " <> searchRequest.id.getId
          pure Nothing
        Just parent -> do
          let mbOriginalLocationInfo = do
                parentToLocation <- parent.toLocation
                pure
                  DRB.ParentSearchRequestLocationInfo
                    { sourceLat = parent.fromLocation.lat,
                      sourceLon = parent.fromLocation.lon,
                      sourceAddress = parent.fromLocation.address,
                      destLat = parentToLocation.lat,
                      destLon = parentToLocation.lon,
                      destAddress = parentToLocation.address
                    }
          logDebug $ "SharedLogic.Confirm.buildBooking: resolved walk-and-save parent search request location info " <> searchRequest.id.getId <> " from parent " <> parentSearchRequestId.getId <> ": " <> show mbOriginalLocationInfo
          pure mbOriginalLocationInfo
  return $
    ( DRB.Booking
        { id = bookingId,
          clientId = searchRequest.clientId,
          transactionId = searchRequest.id.getId,
          bppBookingId = mbOneShotDetails <&> (.bppBookingId),
          fulfillmentId = Just bppQuoteId,
          quoteId = Just quote.id,
          paymentMethodId,
          paymentUrl = Nothing,
          status = maybe DRB.NEW (const DRB.TRIP_ASSIGNED) mbOneShotDetails,
          providerId = quote.providerId,
          primaryExophone = exophone.primaryPhone,
          providerUrl = quote.providerUrl,
          bppEstimateId = quote.itemId,
          isBookingUpdated = False,
          startTime = searchRequest.startTime,
          returnTime = searchRequest.returnTime,
          roundTrip = searchRequest.roundTrip,
          riderId,
          fromLocation = fromLoc,
          initialPickupLocation = fromLoc,
          parentSearchRequestLocationInfo = mbParentSearchRequestLocationInfo,
          estimatedFare = quote.estimatedFare,
          discount = quote.discount,
          estimatedTotalFare = quote.estimatedTotalFare,
          bookingDepositAmount,
          estimatedDistance = searchRequest.distance,
          estimatedDuration = searchRequest.estimatedRideDuration,
          estimatedStaticDuration = searchRequest.estimatedRideStaticDuration,
          bookingDetails,
          isPetRide = fromMaybe False searchRequest.isPetRide,
          merchantId = searchRequest.merchantId,
          merchantOperatingCityId = searchRequest.merchantOperatingCityId,
          specialLocationTag = quote.specialLocationTag,
          isScheduled = isScheduled,
          createdAt = now,
          updatedAt = now,
          billingCategory = quote.billingCategory,
          serviceTierName = quote.serviceTierName,
          vehicleServiceTierType = quote.vehicleServiceTierType,
          vehicleServiceTierSeatingCapacity = quote.vehicleServiceTierSeatingCapacity,
          vehicleServiceTierLuggageCapacity = quote.vehicleServiceTierLuggageCapacity,
          numberOfPassengers = searchRequest.numberOfPassengers,
          numberOfCheckInBags = searchRequest.numberOfCheckInBags,
          numberOfCabinBags = searchRequest.numberOfCabinBags,
          vehicleServiceTierAirConditioned = quote.vehicleServiceTierAirConditioned,
          vehicleIconUrl = quote.vehicleIconUrl,
          isAirConditioned = quote.isAirConditioned,
          driverCancellationNotAllowed = quote.driverCancellationNotAllowed,
          serviceTierShortDesc = quote.serviceTierShortDesc,
          clientBundleVersion = quote.clientBundleVersion,
          clientSdkVersion = quote.clientSdkVersion,
          clientDevice = quote.clientDevice,
          clientConfigVersion = quote.clientConfigVersion,
          backendConfigVersion = quote.backendConfigVersion,
          backendAppVersion = Just deploymentVersion.getDeploymentVersion,
          paymentStatus = Nothing,
          distanceUnit = searchRequest.distanceUnit,
          specialLocationName = quote.specialLocationName,
          specialLocationSupportNumber = quote.specialLocationSupportNumber,
          pickupArea = quote.area,
          fareSettlementType = quote.fareSettlementType,
          isDashboardRequest = searchRequest.isDashboardRequest,
          isWhatsappRequest = searchRequest.isWhatsappRequest,
          tripCategory = quote.tripCategory,
          initiatedBy = searchRequest.initiatedBy,
          hasStops = searchRequest.hasStops,
          isReferredRide = searchRequest.driverIdentifier $> True,
          preferSafetyPlus = quote.isSafetyPlus,
          driverPreference = driverPreference,
          recentLocationId = searchRequest.recentLocationId,
          isMultimodalSearch = searchRequest.isMultimodalSearch,
          multimodalSearchRequestId = searchRequest.multimodalSearchRequestId,
          vehicleCategory = Just $ fromMaybe (BecknUtils.mapServiceTierToCategory quote.vehicleServiceTierType) searchRequest.vehicleCategory,
          dashboardAgentId,
          requiresPaymentBeforeConfirm,
          -- Commission is calculated on BPP side (requires fare policy config). Legacy
          -- receives it via on_init (updateCommission/updatePaymentCharge); one-shot
          -- carries it in the internal payload and sets it at build time.
          commission = mbOneShotDetails >>= (.commission),
          paymentCharge = mbOneShotDetails >>= (.paymentCharge),
          paymentChargeBearer = mbOneShotDetails >>= (.paymentChargeBearer),
          riderTaxRates = quote.riderTaxRates,
          selectedOfferId = quote.selectedOfferId,
          offersFraudCheckFailureReason = Nothing,
          issuedById = Nothing,
          issuedByName = Nothing,
          issuedByAddress = Nothing,
          supplierName = Nothing,
          supplierAddress = Nothing,
          supplierGSTIN = Nothing,
          supplierTaxNo = Nothing,
          issuedByGstin = Nothing,
          issuedByTaxNo = Nothing,
          issuedByLogoUrl = Nothing,
          supplierId = Nothing,
          -- Filled in by confirm (one-shot) or once a driver is assigned; the swap link when a swap replaces this booking.
          eligibleForBetterDriverSearch = Nothing,
          supersededByBookingId = Nothing,
          -- a corporate shuttle seat's trip (SharedLogic.CorporateShuttle.Trips) sets these on the booking it builds
          routeCode = Nothing,
          slotTime = Nothing,
          betterDriverAbortRadiusMeters = mbOneShotDetails >>= (.betterDriverAbortRadiusMeters) <&> (.getMeters),
          ..
        },
      bookingParties
    )
  where
    buildPartiesLinks bookingId = case quote.quoteDetails of
      DQuote.DeliveryDetails _ -> makeDeliveryParties bookingId
      _ -> pure []
    -- a seat on a shared-route run is its own leg; the run's stops are mapped once under the run's key, the quote's item
    buildBookingDetails
      | Trip.hasSharedRouteTrip quote.tripCategory = DRB.OneWayDetails <$> buildSharedRouteDetails
      | otherwise = case quote.quoteDetails of
        DQuote.OneWayDetails _ -> DRB.OneWayDetails <$> buildOneWayDetails Nothing
        DQuote.AmbulanceDetails _ -> DRB.AmbulanceDetails <$> buildAmbulanceDetails
        DQuote.DeliveryDetails _ -> DRB.DeliveryDetails <$> buildDeliveryDetails
        DQuote.RentalDetails _ -> pure $ DRB.RentalDetails (DRB.RentalBookingDetails {stopLocation = mbToLoc, stops = searchRequest.stops, ..})
        DQuote.DriverOfferDetails driverOffer -> DRB.DriverOfferDetails <$> (buildOneWayDetails driverOffer.isUpgradedToCab)
        DQuote.OneWaySpecialZoneDetails _ -> DRB.OneWaySpecialZoneDetails <$> buildOneWaySpecialZoneDetails
        DQuote.InterCityDetails _ -> DRB.InterCityDetails <$> buildInterCityDetails
        DQuote.MeterRideDetails _ -> DRB.MeterRideDetails <$> buildMeterRideDetails
        -- Same RentalBookingDetails shape as Rental (line above) — EasyBooking has no separate table.
        DQuote.EasyBookingDetails _ -> pure $ DRB.EasyBookingDetails (DRB.RentalBookingDetails {stopLocation = mbToLoc, stops = [], ..})

    buildSharedRouteDetails = do
      toLocation <- mbToLoc & fromMaybeM (InternalError "toLocation is null for shared route search request")
      distance <- searchRequest.distance & fromMaybeM (InternalError "distance is null for shared route search request")
      runStopMappings <- QLM.getLatestStopsByEntityId' bppQuoteId
      stops <- forM runStopMappings $ \mapping -> QL.findById (DLM.locationId mapping) >>= fromMaybeM (StopsLocationNotFound (DLM.locationId mapping).getId)
      pure DRB.OneWayBookingDetails {isUpgradedToCab = Nothing, ..}
    buildInterCityDetails = do
      -- we need to throw errors here because of some redundancy of our domain model
      toLocation <- mbToLoc & fromMaybeM (InternalError "toLocation is null for one way search request")
      distance <- searchRequest.distance & fromMaybeM (InternalError "distance is null for one way search request")
      let stops = searchRequest.stops
      pure DRB.InterCityBookingDetails {..}
    buildOneWayDetails isUpgradedToCab = do
      -- we need to throw errors here because of some redundancy of our domain model
      toLocation <- mbToLoc & fromMaybeM (InternalError "toLocation is null for one way search request")
      distance <- searchRequest.distance & fromMaybeM (InternalError "distance is null for one way search request")
      let stops = searchRequest.stops
      pure DRB.OneWayBookingDetails {..}
    buildAmbulanceDetails = do
      -- we need to throw errors here because of some redundancy of our domain model
      toLocation <- mbToLoc & fromMaybeM (InternalError "toLocation is null for one way search request")
      distance <- searchRequest.distance & fromMaybeM (InternalError "distance is null for one way search request")
      pure DRB.AmbulanceBookingDetails {..}
    buildOneWaySpecialZoneDetails = do
      -- we need to throw errors here because of some redundancy of our domain model
      toLocation <- mbToLoc & fromMaybeM (InternalError "toLocation is null for one way search request")
      let stops = searchRequest.stops
      distance <- searchRequest.distance & fromMaybeM (InternalError "distance is null for one way search request")
      pure DRB.OneWaySpecialZoneBookingDetails {..}
    buildDeliveryDetails = do
      toLocation <- mbToLoc & fromMaybeM (InternalError "toLocation is null for one way search request")
      distance <- searchRequest.distance & fromMaybeM (InternalError "distance is null for one way search request")
      parcelDetails <- QParcel.findBySearchRequestId searchRequest.id
      let parcelType = maybe (DParcel.Others "Unknown") (.parcelType) parcelDetails
          parcelQuantity = parcelDetails >>= (.quantity)
      pure DRB.DeliveryBookingDetails {..}
    buildMeterRideDetails = pure DRB.MeterRideBookingDetails {toLocation = Nothing, distanceCovered = Nothing}

    makeDeliveryParties :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Text -> m [DBPL.BookingPartiesLink]
    makeDeliveryParties bookingId = do
      allSearchReqParties <- QSRPL.findAllBySearchRequestId searchRequest.id
      when (length allSearchReqParties < 2) $ throwError $ InternalError "No parties found for search request delivery"
      mapM
        ( \party -> do
            bookingPartyId <- generateGUID
            return $
              DBPL.BookingPartiesLink
                { id = Id bookingPartyId,
                  bookingId = Id bookingId,
                  partyId = party.partyId,
                  partyType = party.partyType,
                  partyName = party.partyName,
                  isActive = True,
                  createdAt = now,
                  updatedAt = now
                }
        )
        allSearchReqParties

    isBookingInsured :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => m (Bool, Maybe Text, Maybe Text)
    isBookingInsured = do
      insuranceConfig <-
        maybeM
          (pure Nothing)
          ( \tp ->
              getConfig
                InsuranceConfigDimensions
                  { merchantOperatingCityId = searchRequest.merchantOperatingCityId.getId,
                    merchantId = searchRequest.merchantId.getId,
                    tripCategory = tp,
                    vehicleCategory = DV.castServiceTierToVehicleCategory quote.vehicleServiceTierType
                  }
                Nothing
          )
          (pure quote.tripCategory)
      pure $
        maybe
          (False, Nothing, Nothing)
          ( \inc ->
              case inc.allowedVehicleServiceTiers of
                Just allowedTiers -> case quote.vehicleServiceTierType `elem` allowedTiers of
                  True -> (True, inc.insuredAmount, inc.driverInsuredAmount)
                  False -> (False, inc.insuredAmount, inc.driverInsuredAmount)
                Nothing -> (True, inc.insuredAmount, inc.driverInsuredAmount)
          )
          insuranceConfig

extractDriverPreference :: Maybe [LYT.TagNameValueExpiry] -> Maybe [Text]
extractDriverPreference mbTags = do
  tags <- mbTags
  tagText <- find (T.isPrefixOf "driverPreference#" . LYT.getTagNameValueExpiry) tags
  case T.splitOn "#" (LYT.getTagNameValueExpiry tagText) of
    _ : value : _ -> Just $ filter (not . T.null) (T.splitOn "&" value)
    _ -> Nothing

findRandomExophone :: (CacheFlow m r, EsqDBFlow m r) => StepTimer m -> Id DMOC.MerchantOperatingCity -> m DExophone.Exophone
findRandomExophone timer merchantOperatingCityId = do
  merchantServiceUsageConfig <- timer "usageConfig" $ getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound $ "merchantOperatingCityId:- " <> merchantOperatingCityId.getId)
  exophones <- timer "exophones" $ getConfig (ExophoneDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, phoneNumber = Nothing, callService = Just merchantServiceUsageConfig.getExophone}) (Just (CQExophone.findByMerchantOperatingCityIdAndService merchantOperatingCityId merchantServiceUsageConfig.getExophone))
  nonEmptyExophones <- case exophones of
    [] -> throwError $ ExophoneNotFound merchantOperatingCityId.getId
    e : es -> pure $ e :| es
  getRandomElement nonEmptyExophones
