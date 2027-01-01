module Tools.Utils where

import Control.Applicative ((<|>))
import qualified Data.ByteString.Lazy as BSL
import Data.Digest.Pure.MD5 (md5)
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Image as Image
import Domain.Types.Location
import qualified Domain.Types.Person as Person
import qualified Domain.Types.Ride as DR
import qualified Domain.Types.SearchRequest as SR
import qualified Domain.Types.TransporterConfig as DTConf
import EulerHS.Language
import Kernel.External.Maps.HasCoordinates (getCoordinates)
import Kernel.External.Maps.Types
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config
import Kernel.Types.CacheFlow
import Kernel.Types.Distance (metersToHighPrecMeters)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Logging
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Error.Throwing (throwError)
import qualified Storage.Queries.BookingExtra as QBookingE
import qualified Storage.Queries.Image as QImage
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.RideExtra as QRideE
import Tools.Constants
import Tools.Error

isDropInsideThreshold :: DB.Booking -> DTConf.TransporterConfig -> LatLong -> Bool
isDropInsideThreshold booking thresholdConfig currLoation = do
  let dropLocThreshold = metersToHighPrecMeters thresholdConfig.dropLocThreshold
      locationDiff = maybe 0 (\toLocation -> abs $ distanceBetweenInMeters (getCoordinates toLocation) currLoation) booking.toLocation
   in locationDiff <= dropLocThreshold

isValidRide :: DR.Ride -> Bool
isValidRide ride = maybe True (elem validRideTag) ride.rideTags -- TODO: How to remove hardcode string

isRiderEligibleForCabUpgrade :: SR.SearchRequest -> Bool
isRiderEligibleForCabUpgrade searchReq = maybe False (elem riderEligibleForCabUpgradeTag) searchReq.searchTags

fetchRideLocationData ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  [Id DR.Ride] ->
  m (M.Map (Id DR.Ride) (Id DB.Booking), M.Map (Id DB.Booking) (Location, Maybe Location))
fetchRideLocationData rideIds = do
  rides <- QRideE.findByIds rideIds
  let bookingIds = map (.bookingId) rides
  bookings <- QBookingE.findByIds bookingIds
  let rideMap = M.fromList $ map (\r -> (r.id, r.bookingId)) rides
      bookingMap = M.fromList $ map (\b -> (b.id, (b.fromLocation, b.toLocation))) bookings
  pure (rideMap, bookingMap)

extractLocationFromMaps ::
  (MonadFlow m, Log m) =>
  Maybe (Id DR.Ride) ->
  M.Map (Id DR.Ride) (Id DB.Booking) ->
  M.Map (Id DB.Booking) (Location, Maybe Location) ->
  m (Maybe Location, Maybe Location)
extractLocationFromMaps mbRideId rideMap bookingMap = case mbRideId of
  Just rideId -> do
    let mbBookingId = M.lookup rideId rideMap
    case mbBookingId of
      Just bookingId -> do
        let mbLocations = M.lookup bookingId bookingMap
        case mbLocations of
          Just (from, to) -> pure (Just from, to)
          Nothing -> throwError $ BookingDoesNotExist bookingId.getId
      Nothing -> throwError $ RideDoesNotExist rideId.getId
  _ -> pure (Nothing, Nothing)

cleanupUploadedImages :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Id Image.Image] -> Id Person.Person -> m ()
cleanupUploadedImages imageIds personId = mapM_ (\imageId -> QImage.deleteByIdAndPerson imageId personId) imageIds

emailBasedonEmailVerificationMandate :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Text -> Person.Person -> Bool -> m (Maybe Text)
emailBasedonEmailVerificationMandate reqEmail person mandateEmailVerification = do
  if mandateEmailVerification
    then do
      when (isNothing person.email) $
        throwError (InvalidRequest "Email verification is required before registration")
      when (isJust reqEmail && person.email /= reqEmail) $
        throwError (InvalidRequest "Email is already verified !!")
      pure person.email
    else do
      whenJust reqEmail $ \reqEmail' ->
        unless (reqEmail == person.email) $ do
          mbLinked <- foldM (\acc role_ -> maybe (QP.findByEmailAndMerchantIdAndRole (Just reqEmail') person.merchantId role_) (pure . Just) acc) Nothing [Person.FLEET_OWNER, Person.FLEET_BUSINESS]
          whenJust mbLinked $ \_ -> throwError (EmailAlreadyLinked reqEmail')
      pure $ reqEmail <|> person.email

-- | Twilio identity for a person's in-app calls: MD5 of the key, as 32 lowercase hex characters.
generateTwillioCallerIdentity :: Text -> Text
generateTwillioCallerIdentity key = T.pack (show (md5 (BSL.fromStrict (TE.encodeUtf8 key))))

-- | The identity to dial for a person now: the phone they use, or the person id until a phone has registered.
currentCallIdentity :: Person.Person -> Text
currentCallIdentity person = fromMaybe (generateTwillioCallerIdentity person.id.getId) person.callIdentity
