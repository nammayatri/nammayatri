{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.QueriesExtra.RideLite where

import qualified Domain.Types
import qualified Domain.Types.Booking
import qualified Domain.Types.FareParameters
import qualified Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import qualified IssueManagement.Domain.Types.MediaFile
import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.Ride as Beam

---------------- Use this function if you need the data which are here as per your domain requirement ----------------
---------------- Add items in the below domain according to your use                                  ----------------

findByIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Types.Id.Id Domain.Types.Ride.Ride -> m (Maybe RideLite))
findByIdLite id = findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByRBIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m (Maybe RideLite))
findByRBIdLite bookingId = findOneWithKV [Se.Is Beam.bookingId $ Se.Eq (Kernel.Types.Id.getId bookingId)]

findActiveByRBIdLite :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Kernel.Types.Id.Id Domain.Types.Booking.Booking -> m (Maybe RideLite)
findActiveByRBIdLite (Kernel.Types.Id.Id rbId) = findOneWithKV [Se.And [Se.Is Beam.bookingId $ Se.Eq rbId, Se.Is Beam.status $ Se.Not $ Se.Eq Domain.Types.Ride.CANCELLED]]

-- Batched form of 'findActiveByRBIdLite': one read for a whole page of bookings.
findAllActiveByRBIdsLite :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [Kernel.Types.Id.Id Domain.Types.Booking.Booking] -> m [RideLite]
findAllActiveByRBIdsLite [] = pure []
findAllActiveByRBIdsLite bookingIds =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.bookingId $ Se.In (Kernel.Types.Id.getId <$> bookingIds),
          Se.Is Beam.status $ Se.Not $ Se.Eq Domain.Types.Ride.CANCELLED
        ]
    ]

findAllByRBIdsLite :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [Kernel.Types.Id.Id Domain.Types.Booking.Booking] -> m [RideLite]
findAllByRBIdsLite [] = pure []
findAllByRBIdsLite bookingIds = findAllWithKV [Se.Is Beam.bookingId $ Se.In (Kernel.Types.Id.getId <$> bookingIds)]

findAllActiveByDriverIdLite :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m [RideLite]
findAllActiveByDriverIdLite (Kernel.Types.Id.Id driverId) =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.driverId $ Se.Eq driverId,
          Se.Is Beam.status $ Se.In [Domain.Types.Ride.UPCOMING, Domain.Types.Ride.NEW, Domain.Types.Ride.INPROGRESS]
        ]
    ]

findInProgressByDriverId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m (Maybe RideLite)
findInProgressByDriverId (Kernel.Types.Id.Id driverId) = findOneWithKV [Se.And [Se.Is Beam.driverId $ Se.Eq driverId, Se.Is Beam.status $ Se.Eq Domain.Types.Ride.INPROGRESS]]

getLatestActiveByDriverIdLite :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m (Maybe RideLite)
getLatestActiveByDriverIdLite (Kernel.Types.Id.Id personId) = findAllWithOptionsKV [Se.And [Se.Is Beam.driverId $ Se.Eq personId, Se.Is Beam.status $ Se.In [Domain.Types.Ride.INPROGRESS, Domain.Types.Ride.NEW]]] (Se.Desc Beam.createdAt) Nothing Nothing <&> listToMaybe

getCurrentActiveByDriverIdLite :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m (Maybe RideLite)
getCurrentActiveByDriverIdLite (Kernel.Types.Id.Id personId) = findAllWithOptionsKV [Se.And [Se.Is Beam.driverId $ Se.Eq personId, Se.Is Beam.status $ Se.In [Domain.Types.Ride.INPROGRESS, Domain.Types.Ride.NEW]]] (Se.Asc Beam.createdAt) Nothing Nothing <&> listToMaybe

findRideByRideShortIdLite :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => (Kernel.Types.Id.ShortId RideLite -> m (Maybe RideLite))
findRideByRideShortIdLite shortId = findOneWithKV [Se.Is Beam.shortId $ Se.Eq (Kernel.Types.Id.getShortId shortId)]

findRidesFromDBLite :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Kernel.Types.Id.Id RideLite] -> m [RideLite]
findRidesFromDBLite rideIds = findAllWithDb [Se.Is Beam.id $ Se.In (Kernel.Types.Id.getId <$> rideIds)]

data RideLite = RideLite
  { bookingId :: Kernel.Types.Id.Id Domain.Types.Booking.Booking,
    id :: Kernel.Types.Id.Id Domain.Types.Ride.Ride,
    driverId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    merchantId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant),
    merchantOperatingCityId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity),
    shortId :: Kernel.Types.Id.ShortId Domain.Types.Ride.Ride,
    status :: Domain.Types.Ride.RideStatus,
    driverArrivalTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    tripCategory :: Maybe Domain.Types.TripCategory,
    deliveryFileIds :: Kernel.Prelude.Maybe [Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile],
    fare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tripStartTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    cancellationFeeIfCancelled :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    driverCancellationPenaltyAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    driverCancellationPenaltyFeeId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverCancellationPenaltyWaivedReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetOwnerId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    tripEndTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    fareParametersId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.FareParameters.FareParameters),
    cancellationChargesOnCancel :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

type RideLiteTable = Beam.RideT Identity

instance FromTType' RideLiteTable RideLite where
  fromTType' (Beam.RideT {..}) = do
    pure $
      Just
        RideLite
          { bookingId = Kernel.Types.Id.Id bookingId,
            id = Kernel.Types.Id.Id id,
            driverId = Kernel.Types.Id.Id driverId,
            merchantId = Kernel.Types.Id.Id <$> merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id <$> merchantOperatingCityId,
            shortId = Kernel.Types.Id.ShortId shortId,
            status = status,
            driverArrivalTime = driverArrivalTime,
            tripCategory = tripCategory,
            deliveryFileIds = (Kernel.Types.Id.Id <$>) <$> deliveryFileIds,
            fare = fmap (Kernel.Types.Common.mkAmountWithDefault fareAmount) fare,
            tripStartTime = tripStartTime,
            cancellationFeeIfCancelled = cancellationFeeIfCancelled,
            driverCancellationPenaltyAmount = driverCancellationPenaltyAmount,
            driverCancellationPenaltyFeeId = driverCancellationPenaltyFeeId,
            driverCancellationPenaltyWaivedReason = driverCancellationPenaltyWaivedReason,
            fleetOwnerId = Kernel.Types.Id.Id <$> fleetOwnerId,
            tripEndTime = tripEndTime,
            fareParametersId = Kernel.Types.Id.Id <$> fareParametersId,
            cancellationChargesOnCancel = cancellationChargesOnCancel
          }
