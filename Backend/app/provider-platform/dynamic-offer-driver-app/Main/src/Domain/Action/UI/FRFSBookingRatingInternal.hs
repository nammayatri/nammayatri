module Domain.Action.UI.FRFSBookingRatingInternal (postInternalFrfsBookingRating, getInternalFrfsBookingRating) where

import qualified API.Types.UI.FRFSBookingRatingInternal as API
import Data.List (nub, nubBy)
import qualified Domain.Action.Beckn.Rating as BecknRating
import qualified Domain.Action.Internal.FeedbackForm as DFeedbackForm
import qualified Domain.Types.DriverStats as Fields
import qualified Domain.Types.FRFSBookingRating as DFRFSBookingRating
import qualified Domain.Types.FRFSFleetBadge as DFRFSFleetBadge
import qualified Domain.Types.FRFSFleetStats as DFRFSFleetStats
import Domain.Types.Feedback.FeedbackForm (BadgeMetadata (..))
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (..))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Storage.CachedQueries.Merchant as CQM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.FRFSBookingRating as QFRFSBookingRating
import qualified Storage.Queries.FRFSFleetBadge as QFRFSFleetBadge
import qualified Storage.Queries.FRFSFleetStats as QFRFSFleetStats
import qualified Storage.Queries.Person as QPerson
import Tools.Error

-- | Internal endpoint: rider-app (BAP) delivers a shuttle rating here after the passenger
-- deboards. The rider may rate the driver, the bus/fleet, or both (each optional). We resolve
-- the GIMS driver Person via the badge token and update the two aggregates independently:
--   * driver -> DriverStats (reusing the ride-hailing calculateAverageRating)
--   * bus/fleet -> FRFSFleetStats keyed by (gtfsId, fleetNumber)
-- The per-booking FRFSBookingRating row stores both values so a re-rate of either dimension
-- applies only that dimension's (new - old) delta.
postInternalFrfsBookingRating :: Maybe Text -> API.FRFSBookingRatingReq -> Environment.Flow APISuccess
postInternalFrfsBookingRating mbApiKey req = do
  let merchantId = Id req.merchantId
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist req.merchantId)
  unless (Just merchant.internalApiKey == mbApiKey) $ throwError (InvalidRequest "Invalid internal api key for FRFS driver rating")
  validateRatingRange req.driverRating
  validateRatingRange req.fleetRating
  when (isJust req.fleetRating && (isNothing req.gtfsId || isNothing req.fleetNumber)) $
    throwError (InvalidRequest "gtfsId and fleetNumber are required when fleetRating is present")
  when (isJust req.driverRating && isNothing req.driverBadgeToken) $
    throwError (InvalidRequest "driverBadgeToken is required when driverRating is present")
  mbDriver <- case req.driverBadgeToken of
    Nothing -> pure Nothing
    Just badgeToken -> do
      mbPerson <- QPerson.findByOperatorBadgeTokenAndMerchantId (Just badgeToken) merchantId
      when (isNothing mbPerson) $
        if isJust req.driverRating
          then throwError (PersonNotFound badgeToken)
          else logWarning $ "FRFS rating: badge token " <> badgeToken <> " did not resolve for booking " <> req.bookingId <> "; continuing with the fleet rating only."
      pure mbPerson
  -- one submission per booking at a time, so each reads the chips and stars the previous one stored
  Redis.withWaitAndLockRedis (mkBookingRatingLockKey req.bookingId) 10 5000 $ do
    existing <- QFRFSBookingRating.findByBookingId req.bookingId
    -- chips already counted for this booking: grows with every counted submit, so no chip is counted twice
    let oldDriverBadges = existing >>= (.driverBadges)
        newDriverBadges = if isJust mbDriver then countedBadges oldDriverBadges (map (.badgeKey) <$> req.driverBadges) else oldDriverBadges
        oldFleetBadges = existing >>= (.fleetBadges)
        newFleetBadges = if isJust req.gtfsId && isJust req.fleetNumber then countedBadges oldFleetBadges req.fleetBadges else oldFleetBadges

    -- persist the per-booking record first (merge: keep a prior value if this submission omits it), so a failure
    -- part-way through the aggregates below can only miss a count; a retry never counts the same star or chip twice
    case existing of
      Nothing -> do
        row <- buildFRFSBookingRating merchantId mbDriver newDriverBadges newFleetBadges req
        QFRFSBookingRating.create row
      Just old -> QFRFSBookingRating.updateRating (req.driverRating <|> old.driverRatingValue) (req.fleetRating <|> old.fleetRatingValue) (req.feedbackDetails <|> old.feedbackDetails) newDriverBadges newFleetBadges old.id

    -- driver aggregates: stars when the rider rated the driver, chip counts when chips came (and a driver was resolved)
    whenJust mbDriver $ \driver ->
      when (isJust req.driverRating || isJust req.driverBadges) $
        Redis.withWaitAndLockRedis (mkDriverRatingLockKey driver.id) 10 5000 $ do
          whenJust req.driverRating $ \newDriver -> do
            transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = driver.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound driver.merchantOperatingCityId.getId)
            driverStats <- QDriverStats.findById driver.id >>= fromMaybeM DriverInfoNotFound
            let (delta, shouldIncrement) = ratingDelta (existing >>= (.driverRatingValue)) newDriver
            void $ BecknRating.calculateAverageRating driver.id merchant.minimumDriverRatesCount shouldIncrement delta driverStats.totalRatings driverStats.totalRatingScore transporterConfig req.bookingId
          updateDriverBadgeCounts driver (fromMaybe [] oldDriverBadges) (fromMaybe [] req.driverBadges)

    -- bus/fleet aggregates: stars when the rider rated the bus, chip counts when chips came, only when we know which bus was boarded
    whenJust ((,) <$> req.gtfsId <*> req.fleetNumber) $ \(gtfsId, fleetNumber) ->
      when (isJust req.fleetRating || isJust req.fleetBadges) $
        Redis.withWaitAndLockRedis (mkFleetRatingLockKey gtfsId fleetNumber) 10 5000 $ do
          whenJust req.fleetRating $ \newFleet -> do
            let (delta, shouldIncrement) = ratingDelta (existing >>= (.fleetRatingValue)) newFleet
            updateFleetRating merchantId (mbDriver <&> (.merchantOperatingCityId)) gtfsId fleetNumber delta shouldIncrement
          updateFleetBadgeCounts merchantId (mbDriver <&> (.merchantOperatingCityId)) gtfsId fleetNumber (fromMaybe [] oldFleetBadges) (fromMaybe [] newFleetBadges)

  pure Success

getInternalFrfsBookingRating ::
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Environment.Flow API.FRFSBookingRatingAggRes
getInternalFrfsBookingRating mbMerchantId mbDriverBadgeToken mbFleetNumber mbGtfsId mbApiKey = do
  merchantIdText <- mbMerchantId & fromMaybeM (InvalidRequest "merchantId is required")
  let merchantId = Id merchantIdText
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantIdText)
  unless (Just merchant.internalApiKey == mbApiKey) $ throwError (InvalidRequest "Invalid internal api key for FRFS driver rating")
  mbDriverStats <- case mbDriverBadgeToken of
    Nothing -> pure Nothing
    Just badgeToken -> do
      mbDriver <- QPerson.findByOperatorBadgeTokenAndMerchantId (Just badgeToken) merchantId
      maybe (pure Nothing) (QDriverStats.findById . (.id)) mbDriver
  -- The bus aggregate needs both halves of its key; without them there is simply no bus to report on.
  mbFleet <- case (,) <$> mbGtfsId <*> mbFleetNumber of
    Just (gtfsId, fleetNumber) -> QFRFSFleetStats.findByGtfsIdAndFleetNumber gtfsId fleetNumber
    Nothing -> pure Nothing
  pure
    API.FRFSBookingRatingAggRes
      { driverRating = mbDriverStats >>= (.rating),
        driverRatingCount = mbDriverStats >>= (.totalRatings),
        fleetRating = mbFleet >>= (.rating),
        fleetRatingCount = (.totalRatingCount) <$> mbFleet
      }

-- | Adds to the ride-hailing FeedbackBadge running count per (driver, badge key), with the English badge text the
-- rider app resolved. Like ride-hailing, counts only go up; a key this booking already sent is not counted again.
updateDriverBadgeCounts :: DP.Person -> [Text] -> [BadgeMetadata] -> Environment.Flow ()
updateDriverBadgeCounts driver oldKeys newBadges =
  DFeedbackForm.updateFeedbackBadgeWithKeys (nubBy (\badge otherBadge -> badge.badgeKey == otherBadge.badgeKey) (filter (\badge -> badge.badgeKey `notElem` oldKeys) newBadges)) driver.id (Just driver.merchantId) driver.merchantOperatingCityId

countedBadges :: Maybe [Text] -> Maybe [Text] -> Maybe [Text]
countedBadges mbOld mbNew = case nub (fromMaybe [] mbOld <> fromMaybe [] mbNew) of
  [] -> Nothing
  badgeKeys -> Just badgeKeys

-- | Delta and count-increment for a running (sum, count) aggregate: a first rating adds its
-- full value and bumps the count; a re-rating adds only (new - old) and leaves the count.
ratingDelta :: Maybe Int -> Int -> (Int, Bool)
ratingDelta mbOld new = case mbOld of
  Nothing -> (new, True)
  Just old -> (new - old, False)

validateRatingRange :: Maybe Int -> Environment.Flow ()
validateRatingRange = maybe (pure ()) $ \v -> unless (v >= 1 && v <= 5) $ throwError (InvalidRequest "Rating value should be between 1 and 5")

mkDriverRatingLockKey :: Id DP.Person -> Text
mkDriverRatingLockKey driverId = "FRFS:DriverRating:DriverId-" <> driverId.getId

mkBookingRatingLockKey :: Text -> Text
mkBookingRatingLockKey bookingId = "FRFS:BookingRating:BookingId-" <> bookingId

mkFleetRatingLockKey :: Text -> Text -> Text
mkFleetRatingLockKey gtfsId fleetNumber = "FRFS:FleetRating:" <> gtfsId <> ":" <> fleetNumber

buildFRFSBookingRating :: Id DM.Merchant -> Maybe DP.Person -> Maybe [Text] -> Maybe [Text] -> API.FRFSBookingRatingReq -> Environment.Flow DFRFSBookingRating.FRFSBookingRating
buildFRFSBookingRating merchantId mbDriver driverBadges fleetBadges req = do
  ratingId <- generateGUID
  now <- getCurrentTime
  pure
    DFRFSBookingRating.FRFSBookingRating
      { id = ratingId,
        bookingId = req.bookingId,
        driverId = mbDriver <&> (.id),
        fleetNumber = req.fleetNumber,
        gtfsId = req.gtfsId,
        driverRatingValue = req.driverRating,
        fleetRatingValue = req.fleetRating,
        feedbackDetails = req.feedbackDetails,
        driverBadges = driverBadges,
        fleetBadges = fleetBadges,
        merchantId = Just merchantId,
        merchantOperatingCityId = mbDriver <&> (.merchantOperatingCityId),
        createdAt = now,
        updatedAt = now
      }

updateFleetRating :: Id DM.Merchant -> Maybe (Id DMOC.MerchantOperatingCity) -> Text -> Text -> Int -> Bool -> Environment.Flow ()
updateFleetRating merchantId mbMerchantOperatingCityId gtfsId fleetNumber delta shouldIncrement = do
  mbFleet <- QFRFSFleetStats.findByGtfsIdAndFleetNumber gtfsId fleetNumber
  case mbFleet of
    Just fleet -> do
      let newScore = fleet.totalRatingScore + delta
          newCount = fleet.totalRatingCount + (if shouldIncrement then 1 else 0)
      QFRFSFleetStats.updateRatingAgg newScore newCount (mkFleetRating newScore newCount) fleet.id
    Nothing -> do
      fleetRatingId <- generateGUID
      now <- getCurrentTime
      let newScore = delta
          newCount = if shouldIncrement then 1 else 0
      QFRFSFleetStats.create
        DFRFSFleetStats.FRFSFleetStats
          { id = fleetRatingId,
            gtfsId = gtfsId,
            fleetNumber = fleetNumber,
            totalRatingScore = newScore,
            totalRatingCount = newCount,
            rating = mkFleetRating newScore newCount,
            merchantId = Just merchantId,
            merchantOperatingCityId = mbMerchantOperatingCityId,
            createdAt = now,
            updatedAt = now
          }

-- | The vehicle counterpart of updateDriverBadgeCounts, one FRFSFleetBadge row per (bus, badge key); counts only go up.
updateFleetBadgeCounts :: Id DM.Merchant -> Maybe (Id DMOC.MerchantOperatingCity) -> Text -> Text -> [Text] -> [Text] -> Environment.Flow ()
updateFleetBadgeCounts merchantId mbMerchantOperatingCityId gtfsId fleetNumber oldKeys newKeys = do
  forM_ (filter (`notElem` oldKeys) newKeys) $ \badgeKey -> do
    mbFleetBadge <- QFRFSFleetBadge.findByGtfsIdAndFleetNumberAndBadgeKey gtfsId fleetNumber badgeKey
    case mbFleetBadge of
      Just fleetBadge -> QFRFSFleetBadge.updateBadgeCount (fleetBadge.badgeCount + 1) fleetBadge.id
      Nothing -> do
        fleetBadgeId <- generateGUID
        now <- getCurrentTime
        QFRFSFleetBadge.create
          DFRFSFleetBadge.FRFSFleetBadge
            { id = fleetBadgeId,
              gtfsId = gtfsId,
              fleetNumber = fleetNumber,
              badgeKey = badgeKey,
              badgeCount = 1,
              merchantId = Just merchantId,
              merchantOperatingCityId = mbMerchantOperatingCityId,
              createdAt = now,
              updatedAt = now
            }

mkFleetRating :: Int -> Int -> Maybe Centesimal
mkFleetRating score count
  | count > 0 = Just (fromIntegral score / fromIntegral count)
  | otherwise = Just 0
