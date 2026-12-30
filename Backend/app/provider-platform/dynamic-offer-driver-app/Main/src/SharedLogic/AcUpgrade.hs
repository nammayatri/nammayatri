{-# LANGUAGE TupleSections #-}

-- | AC upgrade: a rider on a ride whose tier is non-AC, and whose driver's car has working AC, asks to turn the AC on.
-- The tier stays the same; once the driver accepts, a fee from the city's AC rule ('AcUpgradeChargeRule', the
-- acUpgradeCharge column of ride_edit_charge_config) is added to the fare as its own line (acUpgradeCharge).
--
-- The fee is flat, or the charge of the slab that holds the distance left to travel when the rider asks: the booked
-- distance before pickup, the booked distance minus the distance travelled during the ride. It is fixed on accept
-- and worked out again only when a destination or stop edit changes the distance left ('acUpgradeChargeAfterEdit').
module SharedLogic.AcUpgrade
  ( AcUpgradeIneligibility,
    Enums.AcUpgradeError (..),
    AcUpgradeFacts (..),
    acUpgradeEligibility,
    acUpgradeChargeFor,
    acUpgradeChargeAfterEdit,
    distanceLeft,
    acUpgradeRuleErrors,
    getAcUpgradeRule,
    dropAcUpgradeForReallocation,
    checkAcUpgrade,
    offerAcUpgrade,
    findAcUpgradeOverlay,
    acUpgradeOverlayKey,
    acUpgradeEnabledFor,
    requestPredatesRide,
    ineligibilityMessage,
    AcceptFacts (..),
    AcceptPlan (..),
    acceptApplied,
    otherAcAcceptedOnRide,
    planAccept,
    rideOpenForAccept,
    ResendStep (..),
    resendStep,
  )
where

import BecknV2.OnDemand.Enums (AcUpgradeError (..))
import qualified BecknV2.OnDemand.Enums as Enums
import Control.Applicative ((<|>))
import Data.List (sortOn)
import qualified Data.Text as T
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.Common as DTC
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.FareParameters as DFParams
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Overlay as DOverlay
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import Domain.Types.RideEditChargeConfig
import Domain.Types.TransporterConfig (TransporterConfig (..))
import qualified Domain.Types.VehicleServiceTier as DVST
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import SharedLogic.ClientFeatures (ClientFeature (AC_UPGRADE), supportsClientFeature)
import qualified SharedLogic.DriverPreferenceLocks as SDPL
import SharedLogic.MerchantPaymentMethod (resolveBookingPaymentMethodInfo)
import qualified Storage.CachedQueries.Merchant.Overlay as CMP
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.RideEditChargeConfig (RideEditChargeConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.FareParameters as QFP

-- | Why a booking can't be upgraded: the shared protocol codes ('Enums.AcUpgradeError'), sent to the rider side as the
-- error code. MULTIMODAL_NOT_SUPPORTED is only the rider side's.
type AcUpgradeIneligibility = Enums.AcUpgradeError

-- | What 'acUpgradeEligibility' decides on, read by the caller.
data AcUpgradeFacts = AcUpgradeFacts
  { rule :: Maybe AcUpgradeChargeRule,
    -- | The booking tier's AC flag; only an explicit False counts as non-AC.
    tierIsAirConditioned :: Maybe Bool,
    bookingIsAirConditioned :: Maybe Bool,
    bookingAcUpgradeCharge :: Maybe HighPrecMoney,
    -- | The booking's trip category as shown, e.g. OneWay_OneWayOnDemandDynamicOffer.
    tripCategory :: Text,
    rideStatus :: DRide.RideStatus,
    vehicleAirConditioned :: Maybe Bool,
    airConditionScore :: Maybe Double,
    acUsageRestrictionType :: DI.AirConditionedRestrictionType,
    driverAppSupportsAcUpgrade :: Bool,
    otherUpdatePending :: Bool,
    attemptsSoFar :: Int,
    paymentCollectedAtEnd :: Bool,
    distanceLeftToTravel :: Meters
  }

-- | The fee the rider would pay, or the first rule the booking fails, in the order the plan lists them.
acUpgradeEligibility :: AcUpgradeFacts -> Either AcUpgradeIneligibility HighPrecMoney
acUpgradeEligibility facts = do
  rule <- maybe (Left NOT_ENABLED) Right (mfilter (.enabled) facts.rule)
  check (facts.tierIsAirConditioned == Just False) TIER_ALREADY_AC_OR_UNKNOWN
  check (facts.bookingIsAirConditioned /= Just True && isNothing facts.bookingAcUpgradeCharge) ALREADY_UPGRADED
  check (facts.tripCategory `elem` rule.tripCategories) TRIP_NOT_SUPPORTED
  check (facts.rideStatus `elem` rule.allowedRideStatuses) RIDE_STATUS_NOT_ALLOWED
  -- Mid-ride the distance travelled isn't known here (the ride's travelled distance stays 0 until the end on a ride
  -- that didn't deviate), so a slab fee would be priced on the whole trip: a slab rule is for rides not started yet.
  check (not (rule.chargeType == SLAB && facts.rideStatus == DRide.INPROGRESS)) RIDE_STATUS_NOT_ALLOWED
  check (facts.vehicleAirConditioned == Just True) VEHICLE_HAS_NO_AC
  check (fromMaybe 0 facts.airConditionScore <= rule.acScoreThreshold && facts.acUsageRestrictionType /= DI.ToggleNotAllowed) AC_RESTRICTED
  check facts.driverAppSupportsAcUpgrade DRIVER_APP_NOT_SUPPORTED
  check (not facts.otherUpdatePending) UPDATE_PENDING
  check (facts.attemptsSoFar < rule.maxAttemptsPerRide) NO_ATTEMPTS_LEFT
  check facts.paymentCollectedAtEnd PAYMENT_NOT_SUPPORTED
  maybe (Left NO_FEE_FOR_DISTANCE) Right (acUpgradeChargeFor rule facts.distanceLeftToTravel)
  where
    check ok reason = unless ok (Left reason)

-- | The fee for a distance left to travel, capped by maxCharge. Nothing when no slab holds the distance, the flat
-- charge is missing, or the fee comes to 0.
acUpgradeChargeFor :: AcUpgradeChargeRule -> Meters -> Maybe HighPrecMoney
acUpgradeChargeFor rule remaining = do
  raw <- case rule.chargeType of
    FLAT -> rule.flatCharge
    SLAB -> (.charge) <$> find inSlab rule.slabs
  let charge = maybe raw (min raw) rule.maxCharge
  guard $ charge > 0
  pure charge
  where
    inSlab slab = remaining.getMeters >= slab.minDistanceMeters && maybe True (remaining.getMeters <) slab.maxDistanceMeters

-- | The distance left: the booked distance less the distance travelled, never below 0.
distanceLeft :: Meters -> Meters -> Meters
distanceLeft booked travelled = max 0 (booked - travelled)

-- | The fee after a destination or stop edit on an upgraded booking. A flat fee, a booking with no fee, or a rule
-- that is gone or switched off keep the fee as it is (the rider already agreed to it); a slab fee is worked out
-- again on the edit's new distance less the distance travelled when the upgrade was accepted. If no slab holds the
-- new distance, the fee stays as it was.
acUpgradeChargeAfterEdit :: Maybe AcUpgradeChargeRule -> Maybe HighPrecMoney -> Meters -> Meters -> Maybe HighPrecMoney
acUpgradeChargeAfterEdit mbRule currentCharge travelledAtUpgrade newDistance = case (currentCharge, mbRule) of
  (Just _, Just rule)
    | rule.enabled && rule.chargeType == SLAB ->
      acUpgradeChargeFor rule (distanceLeft newDistance travelledAtUpgrade) <|> currentCharge
  _ -> currentCharge

-- | What is wrong with a row's AC rule, checked with the rest of the row on create and verify.
acUpgradeRuleErrors :: AcUpgradeChargeRule -> [Text]
acUpgradeRuleErrors rule =
  ["acUpgradeCharge.maxCharge must be more than 0" | maybe False (<= 0) rule.maxCharge]
    <> ["acUpgradeCharge.flatCharge must be set and more than 0 when chargeType is FLAT" | rule.chargeType == FLAT && maybe True (<= 0) rule.flatCharge]
    <> ["acUpgradeCharge.slabs can't be empty when chargeType is SLAB" | rule.chargeType == SLAB && null rule.slabs]
    <> ["acUpgradeCharge.acScoreThreshold can't be negative" | rule.acScoreThreshold < 0]
    <> ["acUpgradeCharge.maxAttemptsPerRide must be at least 1" | rule.maxAttemptsPerRide < 1]
    <> ["acUpgradeCharge.requestTimeoutSeconds must be more than 0" | maybe False (<= 0) rule.requestTimeoutSeconds]
    -- The rider is offered AC when the driver is assigned, so a rule without NEW never shows the offer.
    <> ["acUpgradeCharge.allowedRideStatuses must include NEW" | DRide.NEW `notElem` rule.allowedRideStatuses]
    <> ["acUpgradeCharge.allowedRideStatuses can't include INPROGRESS when chargeType is SLAB: the distance left isn't known mid-ride" | rule.chargeType == SLAB && DRide.INPROGRESS `elem` rule.allowedRideStatuses]
    <> ["acUpgradeCharge.tripCategories has an unknown trip category: " <> c | c <- rule.tripCategories, isNothing (readMaybe (T.unpack c) :: Maybe DTC.TripCategory)]
    <> concatMap slabErrors rule.slabs
    <> [ "acUpgradeCharge slabs " <> slabName a <> " and " <> slabName b <> " must follow on from each other (no gap or overlap)"
         | (a, b) <- zip sorted (drop 1 sorted),
           a.maxDistanceMeters /= Just b.minDistanceMeters
       ]
  where
    sorted = sortOn (.minDistanceMeters) rule.slabs
    slabErrors slab =
      ["acUpgradeCharge slab " <> slabName slab <> ": minDistanceMeters can't be negative" | slab.minDistanceMeters < 0]
        <> ["acUpgradeCharge slab " <> slabName slab <> ": maxDistanceMeters must be more than minDistanceMeters" | maybe False (<= slab.minDistanceMeters) slab.maxDistanceMeters]
        -- A fee of 0 is no fee: an edit into such a slab would keep the old one. Leave the distance out of the slabs instead.
        <> ["acUpgradeCharge slab " <> slabName slab <> ": charge must be more than 0" | slab.charge <= 0]
    slabName slab = show slab.minDistanceMeters <> "-" <> maybe "" show slab.maxDistanceMeters

-- | The AC rule for a booking's tier. Config Pilot falls back to the city row (no tier) only when the tier has no
-- row at all, so a tier row holding only a stop-edit rule would hide the city's AC rule: read the tier row first
-- and, when it has no AC rule, the city row. Both reads are cached.
getAcUpgradeRule :: (CacheFlow m r, MonadFlow m, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> DTC.ServiceTierType -> m (Maybe AcUpgradeChargeRule)
getAcUpgradeRule cityId tier = do
  forTier <- rulesOf (Just tier)
  case forTier of
    Just rule -> pure (Just rule)
    Nothing -> rulesOf Nothing
  where
    -- Read with no tier, Config Pilot returns every row of the city: keep only the rows with no tier.
    rulesOf mbTier = do
      rows <- getConfig (RideEditChargeConfigDimensions {merchantOperatingCityId = cityId.getId, vehicleServiceTier = mbTier}) Nothing
      pure $ listToMaybe (mapMaybe (.acUpgradeCharge) (filter (\row -> row.vehicleServiceTier == mbTier) rows))

-- | Reallocation that keeps the booking offers it to a new driver, whose car may have no AC: the booking goes back
-- to the fare and AC flag it had before the upgrade, and the fee is gone. The rider can ask again once a new driver
-- is assigned.
dropAcUpgradeForReallocation :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DBooking.Booking -> m DBooking.Booking
dropAcUpgradeForReallocation booking' = do
  -- Read again: the cancel flow loaded the booking earlier, and an accept may have been saved since.
  bookingNow <- QRB.findById booking'.id <&> fromMaybe booking'
  dropped <- dropFee bookingNow
  pure booking' {DBooking.fareParams = dropped.fareParams, DBooking.estimatedFare = dropped.estimatedFare, DBooking.isAirConditioned = dropped.isAirConditioned}
  where
    dropFee booking = case booking.fareParams.acUpgradeCharge of
      Nothing -> pure booking
      Just charge -> do
        newId <- generateGUID
        now <- getCurrentTime
        let fareParams = booking.fareParams {DFParams.id = newId, DFParams.acUpgradeCharge = Nothing, DFParams.updatedAt = now}
            estimatedFare = booking.estimatedFare - charge
        QFP.create fareParams
        QRB.updateAcUpgradeFare booking.id (Just False) fareParams.id estimatedFare
        pure booking {DBooking.fareParams = fareParams, DBooking.estimatedFare = estimatedFare, DBooking.isAirConditioned = Just False}

-- | Whether the rider may ask for AC on this ride now, and the fee: the rule, the booking's tier, the driver's car and
-- AC standing, the driver's app, the booking's other update requests and its payment are read here.
-- | The rider-facing message sent with a refusal or an answer; the rider side shows it under the code's title.
ineligibilityMessage :: AcUpgradeIneligibility -> Text
ineligibilityMessage = \case
  NOT_ENABLED -> "AC upgrade is not available here."
  TIER_ALREADY_AC_OR_UNKNOWN -> "This ride is already an AC ride."
  ALREADY_UPGRADED -> "AC is already on for this ride."
  TRIP_NOT_SUPPORTED -> "AC upgrade is not available for this kind of trip."
  RIDE_STATUS_NOT_ALLOWED -> "AC upgrade is not available at this stage of the ride."
  VEHICLE_HAS_NO_AC -> "Your driver's vehicle has no AC."
  AC_RESTRICTED -> "Your driver can't turn the AC on for this ride."
  DRIVER_APP_NOT_SUPPORTED -> "Your driver's app can't take an AC request yet."
  UPDATE_PENDING -> "Another change to this ride is waiting for an answer."
  NO_ATTEMPTS_LEFT -> "You can't ask for AC again on this ride."
  NO_FEE_FOR_DISTANCE -> "AC upgrade is not available for this distance."
  PAYMENT_NOT_SUPPORTED -> "AC upgrade is not available with this payment method."
  MULTIMODAL_NOT_SUPPORTED -> "AC upgrade is not available for this journey."
  AC_DECLINED_BY_DRIVER -> "Your driver declined the AC request."
  AC_UNANSWERED_BY_DRIVER -> "Your driver did not respond to the AC request."
  AC_DRIVER_CHANGED -> "Your driver changed. Please ask for AC again."
  AC_PREVIEW_EXPIRED -> "This AC price has expired. Please ask for AC again."

-- | Whether a request was made before this ride was assigned, so for a driver the booking had before reallocation.
requestPredatesRide :: DBUR.BookingUpdateRequest -> DRide.Ride -> Bool
requestPredatesRide request ride = request.createdAt < ride.createdAt

-- | The AC fee to put on a ride-assigned message, if the rider may ask for AC. It never fails the message: a
-- failure to work it out is logged and the ride goes out without the offer.
offerAcUpgrade :: SDPL.LockFlow m r => DBooking.Booking -> DRide.Ride -> m (Maybe HighPrecMoney)
offerAcUpgrade booking ride =
  withTryCatch "offerAcUpgrade" (checkAcUpgrade booking ride) >>= \case
    Left err -> do
      logError $ "AC upgrade offer not worked out for ride " <> ride.id.getId <> ": " <> show err
      pure Nothing
    Right (_, result) -> pure $ either (const Nothing) Just result

-- | Whether riders can ask for AC in the city (or the tier): an enabled rule, and the city allows it.
acUpgradeEnabledFor :: (CacheFlow m r, MonadFlow m, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> DTC.ServiceTierType -> m Bool
acUpgradeEnabledFor cityId tier = do
  ruleOn <- isJust . mfilter (.enabled) <$> getAcUpgradeRule cityId tier
  if ruleOn then not <$> acUpgradeBlockedInCity cityId else pure False

-- | A better driver taking over a reused booking doesn't tell the rider yet (that flow's gap), so the rider would keep
-- the AC fee the provider drops: AC upgrade stays off where both are on, until that is fixed.
acUpgradeBlockedInCity :: (CacheFlow m r, MonadFlow m, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> m Bool
acUpgradeBlockedInCity cityId = do
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  pure $ maybe False (\tc -> tc.enableBppReallocation == Just True && isJust tc.betterDriverSearchMaxRadiusMeters) mbTransporterConfig

checkAcUpgrade :: SDPL.LockFlow m r => DBooking.Booking -> DRide.Ride -> m (Maybe AcUpgradeChargeRule, Either AcUpgradeIneligibility HighPrecMoney)
checkAcUpgrade booking ride = do
  now <- getCurrentTime
  mbRule <- getAcUpgradeRule booking.merchantOperatingCityId booking.vehicleServiceTier
  case mfilter (.enabled) mbRule of
    -- Most cities have no rule: nothing else is read.
    Nothing -> pure (mbRule, Left NOT_ENABLED)
    Just _ -> do
      blocked <- acUpgradeBlockedInCity booking.merchantOperatingCityId
      if blocked
        then do
          logWarning $ "AC upgrade off in " <> booking.merchantOperatingCityId.getId <> ": better-driver takeover with BPP reallocation is on"
          pure (mbRule, Left NOT_ENABLED)
        else checkEligible now mbRule
  where
    checkEligible now mbRule = do
      mbLocked <- SDPL.findWithPreferenceLocks ride.driverId
      mbTier <- CQVST.findByServiceTierTypeAndCityIdInRideFlow booking.vehicleServiceTier booking.merchantOperatingCityId Nothing
      requests <- QBUR.findAllByBookingId Nothing Nothing booking.id
      mbPaymentInfo <- resolveBookingPaymentMethodInfo booking
      -- Only this ride's requests count: a booking reused after reallocation starts afresh with its new driver.
      let ridesRequests = filter (not . (`requestPredatesRide` ride)) requests
          -- Waiting on the driver: a fare preview the rider hasn't confirmed (or closed) doesn't block a new ask.
          isPending r = r.status == DBUR.USER_CONFIRMED && r.validTill > now
          -- A request counts as an attempt once the rider confirmed it, so a fare preview the rider dropped doesn't.
          isAttempt r = r.changeType == Just DBUR.AC_UPGRADE && r.status /= DBUR.SOFT
          collectedAtEnd info = info.paymentType == DMPM.ON_FULFILLMENT && not (DMPM.isOnlinePaymentInstrument info.paymentInstrument)
          booked = fromMaybe 0 booking.estimatedDistance
          travelled = highPrecMetersToMeters ride.traveledDistance
      let result = case mbLocked of
            Nothing -> Left VEHICLE_HAS_NO_AC
            Just locked ->
              acUpgradeEligibility
                AcUpgradeFacts
                  { rule = mbRule,
                    tierIsAirConditioned = mbTier >>= DVST.isAirConditioned,
                    bookingIsAirConditioned = booking.isAirConditioned,
                    bookingAcUpgradeCharge = booking.fareParams.acUpgradeCharge,
                    tripCategory = show booking.tripCategory,
                    rideStatus = ride.status,
                    vehicleAirConditioned = locked.airConditioned,
                    airConditionScore = locked.records.driverInfo.airConditionScore,
                    acUsageRestrictionType = locked.records.driverInfo.acUsageRestrictionType,
                    driverAppSupportsAcUpgrade = supportsClientFeature AC_UPGRADE locked.records.person,
                    otherUpdatePending = any isPending ridesRequests,
                    attemptsSoFar = length (filter isAttempt ridesRequests),
                    paymentCollectedAtEnd = maybe True collectedAtEnd mbPaymentInfo,
                    distanceLeftToTravel = if ride.status == DRide.INPROGRESS then distanceLeft booked travelled else booked
                  }
      case (result, mbLocked) of
        (Right _, Just locked) -> do
          -- Without the overlay the driver can't be asked: not offered, instead of refused after the rider confirms.
          hasOverlay <- isJust <$> findAcUpgradeOverlay booking locked.records.person
          if hasOverlay
            then pure (mbRule, result)
            else do
              logError $ "Overlay " <> acUpgradeOverlayKey <> " not found for merchantOperatingCityId " <> booking.merchantOperatingCityId.getId
              pure (mbRule, Left NOT_ENABLED)
        _ -> pure (mbRule, result)

-- | The overlay the driver gets: its texts and actions come from the city's overlay row, like an edit's.
acUpgradeOverlayKey :: Text
acUpgradeOverlayKey = "AC_UPGRADE_REQUEST"

-- | The city's overlay in the driver's language, else in English.
findAcUpgradeOverlay :: (CacheFlow m r, MonadFlow m, EsqDBFlow m r) => DBooking.Booking -> DP.Person -> m (Maybe DOverlay.Overlay)
findAcUpgradeOverlay booking driver = do
  let language = fromMaybe ENGLISH driver.language
      findIn lang = CMP.findByMerchantOpCityIdPNKeyLangaugeUdfVehicleCategory booking.merchantOperatingCityId acUpgradeOverlayKey lang Nothing Nothing (Just booking.configInExperimentVersions)
  findIn language >>= \case
    Nothing | language /= ENGLISH -> findIn ENGLISH
    mbOverlay -> pure mbOverlay

-- | What decides how a driver's accept goes ahead, read from the booking as it is when the driver answers.
data AcceptFacts = AcceptFacts
  { bookingFareParamsId :: Id DFParams.FareParameters,
    -- | The fare the request priced (the preview's, or the one it was moved onto).
    requestFareParamsId :: Id DFParams.FareParameters,
    -- | The fare the request was priced against.
    requestOldFareParamsId :: Id DFParams.FareParameters,
    bookingHasAcFee :: Bool,
    bookingIsAc :: Bool,
    -- | Another AC request on this booking was accepted: the fee on the booking is that one's.
    otherAcRequestAccepted :: Bool
  }
  deriving (Show, Eq)

data AcceptPlan
  = RefuseAccept AcUpgradeError
  | -- | The booking's fare is the one the preview priced: it takes the preview's fare.
    ApplyPreviewFare
  | -- | An edit was accepted since the preview: the fee goes on the booking's new fare.
    RebaseOnEdit
  | -- | An earlier accept of this request stopped part way with the booking on its fare: the steps are done again.
    ResumeAccept
  | -- | An earlier accept of this request stopped part way, and an edit accepted since carried the fee over to a new
    -- fare: the booking is right, the rider is told with that fare.
    FinishAfterEdit
  deriving (Show, Eq)

-- | Another AC request was accepted on the current ride: given the ride's start ('DRide.Ride' createdAt), the request
-- answered, and the booking's requests (id, change type, status, created at). A request made before the ride was
-- assigned was the earlier driver's: its fee was dropped with the reallocation, so it doesn't count.
otherAcAcceptedOnRide :: UTCTime -> Id DBUR.BookingUpdateRequest -> [(Id DBUR.BookingUpdateRequest, Maybe DBUR.BookingUpdateRequestChangeType, DBUR.BookingUpdateRequestStatus, UTCTime)] -> Bool
otherAcAcceptedOnRide rideCreatedAt answered = any other
  where
    other (requestId, changeType, status, createdAt) =
      requestId /= answered && changeType == Just DBUR.AC_UPGRADE && status == DBUR.DRIVER_ACCEPTED && createdAt >= rideCreatedAt

-- | This request's fee is on the booking already: an earlier accept of it stopped part way, or its callback was lost.
-- Only one AC request reaches the driver at a time, so a fee no other accepted request put there is this one's.
acceptApplied :: AcceptFacts -> Bool
acceptApplied f = f.bookingFareParamsId == f.requestFareParamsId || (f.bookingHasAcFee && not f.otherAcRequestAccepted)

-- | A ride that is over keeps the fare it was billed with.
rideOpenForAccept :: DRide.RideStatus -> Bool
rideOpenForAccept = (`elem` [DRide.NEW, DRide.INPROGRESS])

planAccept :: AcceptFacts -> DRide.RideStatus -> AcceptPlan
planAccept f rideStatus
  | not (rideOpenForAccept rideStatus) = RefuseAccept RIDE_STATUS_NOT_ALLOWED
  | f.bookingFareParamsId == f.requestFareParamsId = ResumeAccept
  | acceptApplied f = FinishAfterEdit
  | f.bookingHasAcFee || f.bookingIsAc = RefuseAccept ALREADY_UPGRADED
  | f.bookingFareParamsId == f.requestOldFareParamsId = ApplyPreviewFare
  | otherwise = RebaseOnEdit

-- | What to do before sending an accept again whose callback got no answer.
data ResendStep
  = ResendAccept
  | -- | A later answer of the driver got the accept through.
    StopDelivered
  | -- | The ride was cancelled or reallocated: the fee was dropped with it.
    StopRideCancelled
  | -- | The ride completed with the fee, and the rider side never got the accept.
    StopRideCompleted
  deriving (Show, Eq)

resendStep :: Maybe DRide.RideStatus -> Bool -> Bool -> ResendStep
resendStep mbRideStatus bookingHasAcFee delivered
  | delivered = StopDelivered
  | not bookingHasAcFee = StopRideCancelled
  | mbRideStatus == Just DRide.COMPLETED = StopRideCompleted
  | maybe False (`elem` [DRide.NEW, DRide.INPROGRESS]) mbRideStatus = ResendAccept
  | otherwise = StopRideCancelled
