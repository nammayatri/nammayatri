{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.QueriesExtra.RideLite where

import qualified Domain.Types.Booking
import qualified Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Ride
import qualified Domain.Types.RideStatus
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import qualified Kernel.External.Maps
import qualified Kernel.External.Payment.Interface.Types
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import Lib.ConfigPilot.Interface.Getter (OwnershipCheckEnabledKey (..), PersonIdKey (..), ValidatedEntityKey (..))
import qualified Sequelize as Se
import SharedLogic.Ownership (isOwnershipCheckEnabled)
import qualified Storage.Beam.Ride as Beam
import qualified Storage.Queries.Booking as QB
import qualified Storage.Queries.Extra.Transformers.Ride

---------------- use this function if you need the data which are here as per your domain requirement ----------------

findByIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m (Maybe RideLite))
findByIdLite id = findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByRBIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m (Maybe RideLite))
findByRBIdLite bookingId = findOneWithKV [Se.Is Beam.bookingId $ Se.Eq (Kernel.Types.Id.getId bookingId)]

findActiveByRBIdLite :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m (Maybe RideLite)
findActiveByRBIdLite (Kernel.Types.Id.Id rbId) = findOneWithKV [Se.And [Se.Is Beam.bookingId $ Se.Eq rbId, Se.Is Beam.status $ Se.Not $ Se.Eq Domain.Types.RideStatus.CANCELLED]]

findRideByRideShortIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Types.Id.ShortId RideLite -> m (Maybe RideLite))
findRideByRideShortIdLite shortId = findOneWithKV [Se.Is Beam.shortId $ Se.Eq (Kernel.Types.Id.getShortId shortId)]

findByBPPRideIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Ride.BPPRide -> m (Maybe RideLite)
findByBPPRideIdLite bppRideId = findOneWithKV [Se.Is Beam.bppRideId $ Se.Eq (Kernel.Types.Id.getId bppRideId)]

data RideLite = RideLite
  { bookingId :: Kernel.Types.Id.Id Domain.Types.Booking.Booking,
    driverName :: Kernel.Prelude.Text,
    driverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    estimatedEndTimeRange :: Kernel.Prelude.Maybe Domain.Types.Ride.EstimatedEndTimeRange,
    id :: Kernel.Types.Id.Id Domain.Types.Ride.Ride,
    merchantId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant),
    merchantOperatingCityId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity),
    rideRating :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    shortId :: Kernel.Types.Id.ShortId Domain.Types.Ride.Ride,
    talkedWithDriver :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    status :: Domain.Types.RideStatus.RideStatus,
    driverArrivalTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    destinationReachedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    returnStartedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    driversPreviousRideDropLoc :: Kernel.Prelude.Maybe Kernel.External.Maps.LatLong,
    showDriversPreviousRideDropLoc :: Kernel.Prelude.Bool,
    isSafetyPlus :: Kernel.Prelude.Bool,
    bppRideId :: Kernel.Types.Id.Id Domain.Types.Ride.BPPRide,
    driverAccountId :: Kernel.Prelude.Maybe Kernel.External.Payment.Interface.Types.AccountId,
    driverArrivalStatus :: Kernel.Prelude.Maybe Domain.Types.Ride.DriverArrivalStatus,
    enrouteToPickupAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    tipAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.Price
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type RideLiteTable = Beam.RideT Identity

instance IsOwner RideLite where
  isOwner ride = do
    checkEnabled <- isOwnershipCheckEnabled
    if not checkEnabled
      then pure True
      else do
        mbCached <- L.getOptionLocal (ValidatedEntityKey ride.id.getId)
        case mbCached of
          Just cached -> pure cached
          Nothing -> do
            mbUserId <- L.getOptionLocal PersonIdKey
            result <- case mbUserId of
              Nothing -> pure True
              Just userId -> do
                L.setOptionLocal OwnershipCheckEnabledKey False
                mbBooking <- QB.findById ride.bookingId
                L.setOptionLocal OwnershipCheckEnabledKey True
                pure $ maybe False (\booking -> booking.riderId.getId == userId) mbBooking
            L.setOptionLocal (ValidatedEntityKey ride.id.getId) result
            pure result

instance FromTType' RideLiteTable RideLite where
  fromTType' (Beam.RideT {..}) = do
    pure $
      Just
        RideLite
          { bookingId = Kernel.Types.Id.Id bookingId,
            estimatedEndTimeRange = Storage.Queries.Extra.Transformers.Ride.mkEstimatedEndTimeRange <$> estimatedEndTimeRangeStart <*> estimatedEndTimeRangeEnd,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id <$> merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id <$> merchantOperatingCityId,
            shortId = Kernel.Types.Id.ShortId shortId,
            driversPreviousRideDropLoc = Storage.Queries.Extra.Transformers.Ride.mkLatLong driversPreviousRideDropLat driversPreviousRideDropLon,
            showDriversPreviousRideDropLoc = Kernel.Prelude.fromMaybe False showDriversPreviousRideDropLoc,
            isSafetyPlus = Kernel.Prelude.fromMaybe False isSafetyPlus,
            bppRideId = Kernel.Types.Id.Id bppRideId,
            -- the rider can add / change / remove a tip while the ride is running, so the polling
            -- endpoint has to be able to read it back. Built the same way as the full Ride's
            -- fromTType' (Storage/Queries/OrphanInstances/Ride.hs) so the two never disagree.
            tipAmount = Kernel.Prelude.fmap (Kernel.Types.Common.mkPrice currency) tipAmount,
            ..
          }
