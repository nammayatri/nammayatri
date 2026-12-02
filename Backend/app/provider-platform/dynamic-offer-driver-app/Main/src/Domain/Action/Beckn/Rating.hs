{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.Rating where

import qualified AWS.S3 as S3
import Data.List.Extra ((!?))
import Data.Maybe
import qualified Data.Text as T
import qualified Data.Text as Text
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.DriverStats as DDriverStats
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPushNotification as Fields
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Rating as DRating
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RiderDriverCorrelation as RDCD
import Domain.Types.TranslationKeys (DriverPushKey (..))
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.VehicleRegistrationCertificate as DRC
import Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id)
import IssueManagement.Domain.Types.MediaFile as D
import qualified IssueManagement.Storage.Queries.MediaFile as QMF
import Kernel.Beam.Functions as B
import Kernel.External.Encryption (encrypt)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common hiding (id)
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.DriverCoins.Coins as DC
import qualified Lib.DriverCoins.Types as DCT
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.BehaviourManagement.LowRating as LowRating
import qualified SharedLogic.Ride as SRide
import SharedLogic.VehicleServiceTier (recomputeSelectedServiceTiers)
import Storage.Beam.IssueManagement ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.DriverStats as SQD
import Storage.Queries.Person as SQP
import qualified Storage.Queries.RCStatsExtra as QRCStats
import qualified Storage.Queries.Rating as QRating
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RiderDriverCorrelation as RDC
import Tools.Error
import Tools.Notifications

data DRatingReq = DRatingReq
  { bookingId :: Id DBooking.Booking,
    ratingValue :: Int,
    vehicleRating :: Maybe Int, -- the rider's 1..5 rating of the vehicle; the parsers drop anything outside that range
    feedbackDetails :: [Maybe Text],
    shouldFavDriver :: Maybe Bool,
    riderPhoneNum :: Maybe Text,
    filePath :: Maybe Text,
    riderName :: Maybe Text
  }

handler :: Id Merchant -> DRatingReq -> DRide.Ride -> Flow ()
handler merchantId req ride = do
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  let driverId = ride.driverId
  let ratingValue = req.ratingValue
      feedbackDetails = fromMaybe Nothing (listToMaybe req.feedbackDetails)
      wasOfferedAssistance = case fromMaybe Nothing (req.feedbackDetails !? 1) of
        Just "True" -> Just True
        Just "False" -> Just False
        _ -> Nothing
      issueId = fromMaybe Nothing (req.feedbackDetails !? 2)
      isSafe = Just $ isNothing issueId
  mbBooking <- QRB.findById req.bookingId
  driver <- SQP.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  case mbBooking of
    Just booking -> do
      whenJust (liftA3 (,,) req.shouldFavDriver (getId <$> booking.riderId) req.riderPhoneNum) $ \(shouldFavDriver', riderId, riderPhoneNum) -> do
        when shouldFavDriver' $ do
          mbCorrelationRes <- RDC.findByRiderIdAndDriverId (Id riderId) ride.driverId
          case mbCorrelationRes of
            Just correlationRes -> do
              when (not correlationRes.favourite) $ do
                mbMerchantPN_ <- CPN.findMatchingMerchantPNInRideFlowByKey ride.merchantOperatingCityId DriverPush_Driver_MarkedFavourite Nothing Nothing driver.language booking.configInExperimentVersions
                whenJust mbMerchantPN_ $ \merchantPN_ -> do
                  let entityData = mkNotifReq driverId.getId (pushContentOfRow merchantPN_ [("riderName", fromMaybe "" req.riderName)])
                  notifyDriverOnEvents ride.merchantOperatingCityId driver.id driver.deviceToken entityData merchantPN_.fcmNotificationType
                RDC.updateFavouriteDriverForRider True (Id riderId) ride.driverId
                SQD.incFavouriteRiderCount ride.driverId
            Nothing -> do
              mbMerchantPN_ <- CPN.findMatchingMerchantPNInRideFlowByKey ride.merchantOperatingCityId DriverPush_Driver_MarkedFavourite Nothing Nothing driver.language booking.configInExperimentVersions
              whenJust mbMerchantPN_ $ \merchantPN_ -> do
                let entityData = mkNotifReq driverId.getId (pushContentOfRow merchantPN_ [("riderName", fromMaybe "" req.riderName)])
                notifyDriverOnEvents ride.merchantOperatingCityId driver.id driver.deviceToken entityData merchantPN_.fcmNotificationType
              now <- getCurrentTime
              encPhoneNumber <- encrypt riderPhoneNum
              let riderDriverCorr =
                    RDCD.RiderDriverCorrelation
                      { riderDetailId = Id riderId,
                        driverId = ride.driverId,
                        merchantId = merchantId,
                        merchantOperatingCityId = booking.merchantOperatingCityId,
                        createdAt = now,
                        updatedAt = now,
                        favourite = True,
                        blackListed = Nothing,
                        mobileNumber = encPhoneNumber
                      }
              RDC.create riderDriverCorr
              SQD.incFavouriteRiderCount ride.driverId
      logDebug "Driver Rating Coin Event"
      fork "DriverCoinRating Event" $ do
        DC.driverCoinsEvent driverId Nothing merchantId ride.merchantOperatingCityId (DCT.Rating ratingValue ride) (Just ride.id.getId) ride.vehicleVariant (Just booking.vehicleServiceTier) (Just booking.configInExperimentVersions) Nothing
    Nothing -> do
      logError $ "Booking not found for bookingId : " <> req.bookingId.getId
      pure ()

  rating' <- B.runInReplica $ QRating.checkIfRatingExistsForDriver ride.driverId
  driverStats <- runInReplica $ QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound ride.merchantOperatingCityId.getId)
  -- backfilling rating for the old driver entries
  (ratingCount, ratingsSum) <- do
    if ((not $ null rating') && (isNothing driverStats.totalRatings) && (isNothing driverStats.totalRatingScore) && (isNothing driverStats.isValidRating))
      then do
        allRatings <- QRating.findAllRatingsForPerson driverId
        let ratingsSum = sum (allRatings <&> (.ratingValue))
        let ratingCount = length allRatings
        let isValidRating = ratingCount >= merchant.minimumDriverRatesCount
        QDriverStats.updateAverageRating driverId (Just ratingCount) (Just ratingsSum) (Just isValidRating)
        return (Just ratingCount, Just ratingsSum)
      else return (driverStats.totalRatings, driverStats.totalRatingScore)

  mediaId <- audioFeedbackUpload mbBooking req.filePath transporterConfig
  -- Serialize create/update for one ride so two overlapping ratings do not both
  -- read the same old value and publish wrong deltas. Primary read under the lock;
  -- driver_stats is re-read so a waiter sees the score the previous holder wrote.
  (newRating, shouldIncrementCount, ratingCountForBehaviour) <-
    Redis.withWaitAndLockRedis (ratingRideLockKey ride.id) 10 5000 $ do
      rating <- QRating.findRatingForRide ride.id
      (netRatingValue, shouldIncrementCount, mbRcId, mbVehicleRatingChange) <- case rating of
        Nothing -> do
          logTagInfo "FeedbackAPI" $
            "Creating a new record for " +|| ride.id ||+ " with rating " +|| ratingValue ||+ "."
          mbRcId <- rcIdForVehicleRating Nothing
          newRatingRow <- buildRating ride.merchantId (Just ride.merchantOperatingCityId) ride.id driverId ratingValue feedbackDetails issueId isSafe wasOfferedAssistance req.shouldFavDriver mediaId req.vehicleRating mbRcId
          QRating.create newRatingRow
          pure (ratingValue, True, mbRcId, vehicleRatingChange Nothing req.vehicleRating)
        Just rideRating -> do
          logTagInfo "FeedbackAPI" $
            "Updating existing rating for " +|| ride.id ||+ " with new rating " +|| ratingValue ||+ "."
          let oldRatingValue = rideRating.ratingValue
              newRatingValue = ratingValue
          mbRcId <- rcIdForVehicleRating rideRating.rcId
          -- a re-rating without a vehicle rating keeps the one already stored
          QRating.updateRating newRatingValue feedbackDetails isSafe issueId wasOfferedAssistance req.shouldFavDriver mediaId (req.vehicleRating <|> rideRating.vehicleRating) mbRcId rideRating.id driverId
          -- the stored vehicle rating is in the RC's totals only if the row has the RC it went to
          pure (newRatingValue - oldRatingValue, False, mbRcId, vehicleRatingChange (rideRating.rcId *> rideRating.vehicleRating) req.vehicleRating)
      whenJust ((,) <$> mbRcId <*> mbVehicleRatingChange) $ \(rcId, (countDelta, sumDelta)) ->
        recordRiderVehicleRating ride rcId countDelta sumDelta
      freshDriverStats <- QDriverStats.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
      -- Prefer the locked re-read. Fall back to the values computed before the lock when
      -- this request just backfilled an empty driver_stats row and the re-read is still empty.
      let freshRatingCount = freshDriverStats.totalRatings <|> ratingCount
          freshRatingsSum = freshDriverStats.totalRatingScore <|> ratingsSum
      avgRating <-
        calculateAverageRating
          driverId
          merchant.minimumDriverRatesCount
          shouldIncrementCount
          netRatingValue
          freshRatingCount
          freshRatingsSum
          transporterConfig
          ride.id.getId
      pure (avgRating, shouldIncrementCount, fromMaybe 0 freshRatingCount)
  syncServiceTiersOnRatingChange driverStats newRating driverId ride.merchantOperatingCityId
  fork "driver rating behaviour" $ do
    let newRatingCount = ratingCountForBehaviour + (if shouldIncrementCount then 1 else 0)
    LowRating.recordDriverRating transporterConfig driverId ride.merchantOperatingCityId ride.id ratingValue shouldIncrementCount newRating newRatingCount
  where
    -- The RC is looked up only for a vehicle rating, and only once per ride: a re-rating goes to the RC already on the row.
    rcIdForVehicleRating :: Maybe (Id DRC.VehicleRegistrationCertificate) -> Flow (Maybe (Id DRC.VehicleRegistrationCertificate))
    rcIdForVehicleRating = \case
      Just rcId -> pure (Just rcId)
      Nothing
        | isJust req.vehicleRating ->
          withTryCatch "getRcIdForRide:vehicleRating" (SRide.getRcIdForRide ride.id) >>= \case
            Right mbRcId -> pure (Id <$> mbRcId)
            Left err -> do
              logError $ "Vehicle rating: RC lookup failed for ride " <> ride.id.getId <> ": " <> show err
              pure Nothing
        | otherwise -> pure Nothing

-- | What a vehicle rating adds to its RC's totals, as (count, sum): Nothing when there is nothing to add.
-- The first argument is the rating already in the totals, if any.
vehicleRatingChange :: Maybe Int -> Maybe Int -> Maybe (Int, Int)
vehicleRatingChange mbCounted mbNew = case (mbNew, mbCounted) of
  (Nothing, _) -> Nothing
  (Just new, Nothing) -> Just (1, new)
  (Just new, Just old)
    | new == old -> Nothing
    | otherwise -> Just (0, new - old)

-- | Updates the RC's rider-rating totals under a per-RC lock: the per-ride lock does not stop two rides of the
-- same RC from being rated at the same moment. A failure here is logged and must not fail the driver's rating;
-- the totals can be rebuilt from rating.vehicleRating and rating.rcId.
recordRiderVehicleRating :: DRide.Ride -> Id DRC.VehicleRegistrationCertificate -> Int -> Int -> Flow ()
recordRiderVehicleRating ride rcId countDelta sumDelta =
  withTryCatch "recordRiderVehicleRating" (Redis.withWaitAndLockRedis (ratingRcLockKey rcId) 10 5000 $ QRCStats.addRiderVehicleRating ride.merchantId (Just ride.merchantOperatingCityId) rcId countDelta sumDelta) >>= \case
    Right () -> pure ()
    Left err -> logError $ "Vehicle rating: rc_stats update failed for RC " <> rcId.getId <> ", ride " <> ride.id.getId <> ": " <> show err

ratingRcLockKey :: Id DRC.VehicleRegistrationCertificate -> Text
ratingRcLockKey rcId = "rating:rc:" <> rcId.getId

syncServiceTiersOnRatingChange ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  DDriverStats.DriverStats ->
  Maybe Centesimal ->
  Id DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  m ()
syncServiceTiersOnRatingChange driverStats newRating personId merchantOpCityId = do
  let updatedDriverStats = driverStats {DDriverStats.rating = newRating}
  try (recomputeSelectedServiceTiers Nothing Nothing (Just updatedDriverStats) Nothing personId merchantOpCityId) >>= \case
    Left (VehicleNotFound _) ->
      logWarning $ "Vehicle not found for driver " <> personId.getId <> ". Skipping service tier sync on rating change."
    Left err -> throwError err
    Right () -> pure ()

calculateAverageRating ::
  (CacheFlow m r, EsqDBFlow m r, EncFlow m r, Redis.HedisFlow m r, Analytics.PublishesFleetAnalytics m) =>
  Id DP.Person ->
  Int ->
  Bool ->
  Int ->
  Maybe Int ->
  Maybe Int ->
  DTC.TransporterConfig ->
  Text ->
  m (Maybe Centesimal)
calculateAverageRating personId minimumDriverRatesCount shouldIncrementCount ratingValue mbtotalRatings mbtotalRatingScore transporterConfig rideId = do
  logTagInfo "PersonAPI" $ "Recalculating average rating for driver " +|| personId ||+ ""
  let totalRatings = fromMaybe 0 mbtotalRatings
  let totalRatingScore = fromMaybe 0 mbtotalRatingScore
  let newRatingsCount = totalRatings + if shouldIncrementCount then 1 else 0
  let newTotalRatingScore = totalRatingScore + ratingValue -- old + (new - old) = new (This type of calculation only executes when rating will be updated)
  when (newTotalRatingScore < 0) $
    logTagError "PersonAPI" $
      "Negative total rating score detected; person="
        +|| personId
        ||+ ", ratingValue="
        +|| ratingValue
        ||+ ", previousTotal="
        +|| totalRatingScore
        ||+ ", newTotal="
        +|| newTotalRatingScore
        ||+ ", ratingCount="
        +|| newRatingsCount
        ||+ ". Investigate rating accumulation logic."
  when (totalRatings == 0) $
    logTagInfo "PersonAPI" "No rating found to calculate"
  let isValidRating = newRatingsCount >= minimumDriverRatesCount
  logTagInfo "PersonAPI" $ "New average rating for person " +|| personId ||+ ""
  submissionId <- generateGUID
  Analytics.recordFleetOperatorAnalytics transporterConfig (Analytics.RatingSubmitted personId ratingValue shouldIncrementCount rideId newRatingsCount submissionId)
  void $ QDriverStats.updateAverageRating personId (Just newRatingsCount) (Just newTotalRatingScore) (Just isValidRating)
  let newRating =
        if newRatingsCount > 0
          then Just $ fromIntegral newTotalRatingScore / fromIntegral newRatingsCount
          else Just 0
  pure newRating

ratingRideLockKey :: Id DRide.Ride -> Text
ratingRideLockKey rideId = "rating:ride:" <> rideId.getId

buildRating ::
  MonadFlow m =>
  Maybe (Id Merchant) ->
  Maybe (Id DMOC.MerchantOperatingCity) ->
  Id DRide.Ride ->
  Id DP.Person ->
  Int ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe (Id D.MediaFile) ->
  Maybe Int ->
  Maybe (Id DRC.VehicleRegistrationCertificate) ->
  m DRating.Rating
buildRating merchantId merchantOperatingCityId rideId driverId ratingValue feedbackDetails issueId isSafe wasOfferedAssistance isFavourite mediaId vehicleRating rcId = do
  id <- Id <$> L.generateGUID
  now <- getCurrentTime
  let createdAt = now
  let updatedAt = now
  pure $ DRating.Rating {..}

-- | mbPrefetchedBooking is reused only when it is the booking the request resolved to; otherwise the booking is read here.
validateRequest :: DRatingReq -> Maybe DBooking.Booking -> Flow DRide.Ride
validateRequest req mbPrefetchedBooking = do
  booking <- case mbPrefetchedBooking of
    Just prefetched | prefetched.id == req.bookingId -> pure prefetched
    _ -> B.runInReplica $ QRB.findById req.bookingId >>= fromMaybeM (BookingDoesNotExist req.bookingId.getId)
  ride <-
    QRide.findActiveByRBId booking.id
      >>= fromMaybeM (RideNotFound booking.id.getId)
  unless (ride.status == DRide.COMPLETED) $
    throwError $ RideInvalidStatus ("Ride is not ready for rating." <> Text.pack (show ride.status))
  return ride

audioFeedbackUpload :: Maybe DBooking.Booking -> Maybe Text -> DTC.TransporterConfig -> Flow (Maybe (Id D.MediaFile))
audioFeedbackUpload mbBooking mbFilePath transporterConfig = do
  case (mbBooking, mbFilePath) of
    (Just _booking, Just filePath) -> do
      let fileType = S3.Audio
      let fileUrl =
            transporterConfig.mediaFileUrlPattern
              & T.replace "<DOMAIN>" "feedback"
              & T.replace "<FILE_PATH>" filePath
      mediaId <- createMediaEntry fileUrl fileType filePath
      return $ Just mediaId
    (_, _) -> return Nothing

createMediaEntry :: Text -> S3.FileType -> Text -> Flow (Id D.MediaFile)
createMediaEntry url fileType filePath = do
  fileEntity <- mkFile url
  _ <- QMF.create fileEntity
  return fileEntity.id
  where
    mkFile fileUrl = do
      id <- generateGUID
      now <- getCurrentTime
      return $
        D.MediaFile
          { id,
            _type = fileType,
            url = fileUrl,
            s3FilePath = Just filePath,
            status = Just D.COMPLETED,
            fileHash = Nothing,
            name = Nothing,
            size = Nothing,
            createdAt = now,
            updatedAt = Just now
          }
