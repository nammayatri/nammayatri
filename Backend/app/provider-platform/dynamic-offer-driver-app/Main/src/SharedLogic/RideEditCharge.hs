-- | The charge added to the fare when a rider edits a ride in progress and the route distance changes.
--
-- The distance changed is the new estimated distance minus the distance the driver accepted (the driver
-- quote's, or the booked quote's on an OTP ride, which has no driver quote), never the previous edit's, so a charged edit's amount replaces the earlier one instead of adding
-- to it. A slab on that change (by direction, SHORTER or LONGER) gives a percentage of the accepted ride fare:
-- the rate-card part of that quote's fare ('perRideKmFareParamsSum': base, distance, ride time, dead
-- km and night charge; no tolls, congestion, parking, taxes, platform fee, stop or waiting charges, add-ons,
-- tips, bids or discounts). The result is capped by maxCharge.
--
-- An edit the config doesn't cover (its change type isn't in changeTypes, the config is off or gone) keeps the
-- charge the booking has, so one more uncovered edit can't remove an earlier charge.
module SharedLogic.RideEditCharge
  ( getRideEditCharge,
    rideEditChargeAfterEdit,
    computeRideEditCharge,
    coversEdit,
    rideEditChargeConfigErrors,
  )
where

import Control.Applicative ((<|>))
import Data.List (sortOn)
import qualified Domain.Types.Booking as DBooking
import Domain.Types.BookingUpdateRequest (BookingUpdateRequestChangeType)
import qualified Domain.Types.DriverQuote as DDQ
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import Domain.Types.RideEditChargeConfig
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import SharedLogic.AcUpgrade (acUpgradeRuleErrors)
import SharedLogic.FareCalculator (perRideKmFareParamsSum)
import Storage.ConfigPilot.Config.RideEditChargeConfig (RideEditChargeConfigDimensions (..))
import qualified Storage.Queries.DriverQuote as QDQ
import qualified Storage.Queries.Quote as QQuote

-- | The charge for an edit priced now. Only an edit during the ride is worked out; any other edit, or one the
-- config doesn't cover, keeps the booking's current charge (none before the ride starts).
getRideEditCharge ::
  (CacheFlow m r, MonadFlow m, EsqDBFlow m r) =>
  DBooking.Booking ->
  Maybe DRide.Ride ->
  BookingUpdateRequestChangeType ->
  Meters ->
  m (Maybe HighPrecMoney)
getRideEditCharge booking mbRide changeType newDistance = case mbRide of
  Just ride | ride.status == DRide.INPROGRESS -> do
    -- Config Pilot: the row for the booking's tier, or else the city's row without a tier. A tier row added only for
    -- the AC rule (an AC rule and no edit rule) falls back to the city's row too, as the AC rule does the other way
    -- round. A tier row without an AC rule keeps its meaning, a switched-off one included.
    mbTierConfig <- listToMaybe <$> getConfig (RideEditChargeConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, vehicleServiceTier = Just booking.vehicleServiceTier}) Nothing
    mbConfig <-
      if maybe True (not . onlyForAcRule) mbTierConfig
        then pure mbTierConfig
        else do
          cityRows <- getConfig (RideEditChargeConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, vehicleServiceTier = Nothing}) Nothing
          pure $ find (isNothing . (.vehicleServiceTier)) cityRows <|> mbTierConfig
    mbAccepted <-
      if maybe False (`coversEdit` changeType) mbConfig
        then do
          accepted <- getAcceptedTrip booking
          when (isNothing accepted) $ logWarning $ "No accepted quote distance for booking " <> booking.id.getId <> ": the ride edit charge stays as it was"
          pure accepted
        else pure Nothing
    let charge = rideEditChargeAfterEdit mbConfig changeType earlierCharge mbAccepted newDistance
    logInfo $ "Ride edit charge for booking " <> booking.id.getId <> ": accepted " <> show (fst <$> mbAccepted) <> ", new " <> show newDistance <> ", earlier " <> show earlierCharge <> ", charge " <> show charge
    pure charge
  _ -> pure earlierCharge
  where
    earlierCharge = booking.fareParams.rideEditCharge

-- | A row made only for the AC rule: it has one, and leaves the edit rule switched off and empty.
onlyForAcRule :: RideEditChargeConfig -> Bool
onlyForAcRule config = isJust config.acUpgradeCharge && not config.enabled && null config.changeTypes && null config.slabs

-- | The distance and ride fare the trip was accepted at: from the driver's offer, or the booked quote on a ride
-- without one (an OTP ride). Not from the booking, whose own distance and fare an accepted edit replaces.
getAcceptedTrip :: (CacheFlow m r, MonadFlow m, EsqDBFlow m r) => DBooking.Booking -> m (Maybe (Meters, HighPrecMoney))
getAcceptedTrip booking =
  QDQ.findById (Id booking.quoteId) >>= \case
    Just driverQuote -> pure $ (,perRideKmFareParamsSum driverQuote.fareParams) <$> driverQuote.distance
    Nothing -> do
      mbQuote <- QQuote.findById (Id booking.quoteId)
      pure $ mbQuote >>= \quote -> (,perRideKmFareParamsSum quote.fareParams) <$> quote.distance

-- | Whether the config charges this kind of edit.
coversEdit :: RideEditChargeConfig -> BookingUpdateRequestChangeType -> Bool
coversEdit config changeType = config.enabled && changeType `elem` config.changeTypes

-- | The booking's charge after an edit during the ride: worked out afresh when the config covers the edit and
-- the accepted distance and ride fare are known, else the earlier charge.
rideEditChargeAfterEdit :: Maybe RideEditChargeConfig -> BookingUpdateRequestChangeType -> Maybe HighPrecMoney -> Maybe (Meters, HighPrecMoney) -> Meters -> Maybe HighPrecMoney
rideEditChargeAfterEdit mbConfig changeType earlierCharge mbAccepted newDistance = case (mbConfig, mbAccepted) of
  (Just config, Just (acceptedDistance, acceptedRideFare))
    | coversEdit config changeType -> computeRideEditCharge config changeType acceptedDistance newDistance acceptedRideFare
  _ -> earlierCharge

-- | Nothing when the config doesn't cover the change type, the distance didn't change, no slab matches, or
-- the charge comes to 0. A slab covers [minChangeMeters, maxChangeMeters); no maxChangeMeters means no end.
computeRideEditCharge :: RideEditChargeConfig -> BookingUpdateRequestChangeType -> Meters -> Meters -> HighPrecMoney -> Maybe HighPrecMoney
computeRideEditCharge config changeType acceptedDistance newDistance acceptedRideFare = do
  guard $ coversEdit config changeType
  let difference = newDistance.getMeters - acceptedDistance.getMeters
      direction = if difference < 0 then SHORTER else LONGER
      change = abs difference
      inSlab slab = slab.direction == direction && change >= slab.minChangeMeters && maybe True (change <) slab.maxChangeMeters
  guard $ difference /= 0
  slab <- find inSlab config.slabs
  let raw = acceptedRideFare * HighPrecMoney (toRational slab.percentage / 100)
      charge = maybe raw (min raw) config.maxCharge
  guard $ charge > 0
  pure charge

-- | What is wrong with a config row, checked when ops create one and when they verify a change to it, its AC
-- upgrade rule included ('acUpgradeRuleErrors'). Each
-- direction's slabs, in order, must follow on from each other (one's end is the next one's start) with only the
-- last open-ended, so every change falls in at most one slab; a percentage is between 0 and 100.
rideEditChargeConfigErrors :: RideEditChargeConfig -> [Text]
rideEditChargeConfigErrors config =
  ["maxCharge can't be negative" | maybe False (< 0) config.maxCharge]
    <> maybe [] acUpgradeRuleErrors config.acUpgradeCharge
    <> concatMap slabErrors config.slabs
    <> concatMap directionErrors [SHORTER, LONGER]
  where
    slabErrors slab =
      [slabName slab <> ": minChangeMeters can't be negative" | slab.minChangeMeters < 0]
        <> [slabName slab <> ": maxChangeMeters must be more than minChangeMeters" | maybe False (<= slab.minChangeMeters) slab.maxChangeMeters]
        <> [slabName slab <> ": percentage must be between 0 and 100" | slab.percentage < 0 || slab.percentage > 100]
    directionErrors direction =
      let slabs = sortOn (.minChangeMeters) (filter ((== direction) . (.direction)) config.slabs)
       in [ show direction <> " slabs " <> slabName a <> " and " <> slabName b <> " must follow on from each other (no gap or overlap)"
            | (a, b) <- zip slabs (drop 1 slabs),
              a.maxChangeMeters /= Just b.minChangeMeters
          ]
    slabName slab = show slab.direction <> " " <> show slab.minChangeMeters <> "-" <> maybe "" show slab.maxChangeMeters
