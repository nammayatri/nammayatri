{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.QueriesExtra.BookingLite where

import Control.Applicative ((<|>))
import qualified Domain.Types.Booking
import qualified Domain.Types.BookingStatus
import qualified Domain.Types.Common
import qualified Domain.Types.Extra.MerchantPaymentMethod
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.Quote
import qualified Domain.Types.ServiceTierType
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, mkDistanceWithDefault)
import Lib.ConfigPilot.Interface.Getter (PersonIdKey (..), ValidatedEntityKey (..))
import qualified Sequelize as Se
import SharedLogic.Ownership (isOwnershipCheckEnabled)
import qualified Storage.Beam.Booking as Beam
import qualified Storage.Queries.Transformers.Booking

---------------- Lightweight Booking read: single KV read, only scalar columns + cheap pure ----------------
---------------- transforms. NO LocationMapping / Location / bookingDetails hydration. Read-only. ----------------
---------------- Add scalar fields below as flows need them.                                     ----------------

findByIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m (Maybe BookingLite))
findByIdLite id = findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

-- | The booking on a BPP booking: a shared-route run is one BPP booking with a booking per seat here, so the rows are
-- read as a list (a single-row read finds nothing when two match) and a live one is preferred, as in
-- Storage.Queries.BookingExtra.findByBPPBookingId.
findByBPPBookingIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Booking.BPPBooking -> m (Maybe BookingLite)
findByBPPBookingIdLite bppBookingId = do
  bookings <- findAllByBPPBookingIdLite bppBookingId
  let live = [b | b <- bookings, b.status `elem` [Domain.Types.BookingStatus.NEW, Domain.Types.BookingStatus.CONFIRMED, Domain.Types.BookingStatus.TRIP_ASSIGNED, Domain.Types.BookingStatus.AWAITING_REASSIGNMENT]]
  pure (listToMaybe live <|> listToMaybe bookings)

findAllByBPPBookingIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Booking.BPPBooking -> m [BookingLite]
findAllByBPPBookingIdLite (Kernel.Types.Id.Id bppRbId) = findAllWithKV [Se.Is Beam.bppBookingId $ Se.Eq $ Just bppRbId]

data BookingLite = BookingLite
  { id :: Kernel.Types.Id.Id Domain.Types.Booking.Booking,
    status :: Domain.Types.BookingStatus.BookingStatus,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    providerId :: Kernel.Prelude.Text,
    providerUrl :: Kernel.Prelude.BaseUrl,
    bppBookingId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Booking.BPPBooking),
    transactionId :: Kernel.Prelude.Text,
    vehicleServiceTierType :: Domain.Types.ServiceTierType.ServiceTierType,
    riderId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    quoteId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Quote.Quote),
    tripCategory :: Kernel.Prelude.Maybe Domain.Types.Common.TripCategory,
    isAirConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    paymentMode :: Kernel.Prelude.Maybe Domain.Types.Extra.MerchantPaymentMethod.PaymentMode,
    createdAt :: Kernel.Prelude.UTCTime,
    estimatedDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    estimatedDuration :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type BookingLiteTable = Beam.BookingT Identity

instance IsOwner BookingLite where
  isOwner booking = do
    checkEnabled <- isOwnershipCheckEnabled
    if not checkEnabled
      then pure True
      else do
        mbCached <- L.getOptionLocal (ValidatedEntityKey (Kernel.Types.Id.getId booking.id))
        case mbCached of
          Just cached -> pure cached
          Nothing -> do
            mbUserId <- L.getOptionLocal PersonIdKey
            result <- case mbUserId of
              Nothing -> pure True
              Just userId -> pure (Kernel.Types.Id.getId booking.riderId == userId)
            L.setOptionLocal (ValidatedEntityKey (Kernel.Types.Id.getId booking.id)) result
            pure result

instance FromTType' BookingLiteTable BookingLite where
  fromTType' (Beam.BookingT {..}) = do
    merchantOperatingCityId' <- Storage.Queries.Transformers.Booking.backfillMOCId merchantOperatingCityId merchantId
    providerUrl' <- parseBaseUrl providerUrl
    pure $
      Just
        BookingLite
          { id = Kernel.Types.Id.Id id,
            status = status,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = merchantOperatingCityId',
            providerId = providerId,
            providerUrl = providerUrl',
            bppBookingId = Kernel.Types.Id.Id <$> bppBookingId,
            transactionId = riderTransactionId,
            vehicleServiceTierType = vehicleVariant,
            riderId = Kernel.Types.Id.Id riderId,
            quoteId = Kernel.Types.Id.Id <$> quoteId,
            tripCategory = tripCategory,
            isAirConditioned = isAirConditioned,
            paymentMode = paymentMode,
            createdAt = createdAt,
            estimatedDistance = mkDistanceWithDefault distanceUnit estimatedDistanceValue <$> estimatedDistance,
            estimatedDuration = estimatedDuration
          }
