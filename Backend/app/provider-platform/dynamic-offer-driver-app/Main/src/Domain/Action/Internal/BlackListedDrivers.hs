module Domain.Action.Internal.BlackListedDrivers where

import qualified Data.HashMap.Strict as HM
import Domain.Action.Internal.FavouriteDrivers (GetFavouriteDriverInfoReq (..))
import Domain.Types.DriverStats
import Domain.Types.Merchant (Merchant)
import qualified Domain.Types.Person as Person
import qualified Domain.Types.Ride as Ride
import qualified Domain.Types.RiderDriverCorrelation as RDCD
import EulerHS.Prelude hiding (id, map)
import qualified Kernel.Beam.Functions as B
import Kernel.External.Encryption (encrypt, getDbHash)
import Kernel.Prelude hiding (whenJust)
import Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.Queries.DriverStats as QDS
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RiderDetails as QRD
import qualified Storage.Queries.RiderDriverCorrelation as RDC
import Tools.Error
import qualified Tools.Fields as Fields

data BlackListDriverReq = BlackListDriverReq
  { customerMobileNumber :: Text,
    customerMobileCountryCode :: Text,
    blackListed :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data BlackListedDriverResp = BlackListedDriverResp
  { id :: Text,
    driverName :: Text,
    driverRating :: Maybe Centesimal
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

blackListDriver :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Id Merchant -> Id Ride.Ride -> Maybe Text -> BlackListDriverReq -> m APISuccess
blackListDriver merchantId rideId apiKey BlackListDriverReq {..} = do
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  unless (ride.merchantId == Just merchantId) $ throwError (RideDoesNotExist rideId.getId)
  let driverId = ride.driverId
  numberHash <- getDbHash customerMobileNumber
  rider <- B.runInReplica $ QRD.findByMobileNumberHashAndMerchant numberHash merchant.id >>= fromMaybeM (InternalError "Rider does not exist")
  mbCorrelation <- RDC.findByRiderIdAndDriverId rider.id driverId
  case mbCorrelation of
    Just correlation -> do
      -- A blocked driver can't stay in the rider's favourites.
      when (blackListed && correlation.favourite) $ do
        RDC.updateFavouriteDriverForRider False rider.id driverId
        QDS.decFavouriteRiderCount driverId
      RDC.updateBlackListedDriverForRider (Just blackListed) rider.id driverId
    Nothing ->
      when blackListed $ do
        now <- getCurrentTime
        encPhone <- encrypt customerMobileNumber
        mocId <- rider.merchantOperatingCityId & fromMaybeM (InternalError "No merchant operating city found for rider")
        let corr =
              RDCD.RiderDriverCorrelation
                { riderDetailId = rider.id,
                  driverId = driverId,
                  merchantId = merchant.id,
                  merchantOperatingCityId = mocId,
                  createdAt = now,
                  updatedAt = now,
                  favourite = False,
                  blackListed = Just True,
                  mobileNumber = encPhone
                }
        RDC.create corr
  pure APISuccess.Success

getBlackListedDrivers :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Id Merchant -> Maybe Text -> GetFavouriteDriverInfoReq -> m [BlackListedDriverResp]
getBlackListedDrivers merchantId apiKey GetFavouriteDriverInfoReq {..} = do
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  numberHash <- getDbHash customerMobileNumber
  mbRider <- B.runInReplica $ QRD.findByMobileNumberHashAndMerchant numberHash merchant.id
  case mbRider of
    Just rider -> do
      correlationRes <- RDC.findBlackListedDriversForRider rider.id (Just True)
      let blackListedDriverIds = map (getId . (.driverId)) correlationRes
      -- Drivers that no longer exist are left out of the list.
      persons <- B.runInReplica $ QP.findAllByPersonIdsAndMerchantId merchant.id blackListedDriverIds
      personStats <- B.runInReplica $ QDS.findAllByDriverIds persons
      let statsByDriverId = HM.fromList $ map (\stat -> (cast stat.driverId :: Id Person.Person, stat)) personStats
      pure $ map (\person -> mkBlackListedDriverResp person (HM.lookup person.id statsByDriverId)) persons
    Nothing -> pure []
  where
    mkBlackListedDriverResp :: Person.Person -> Maybe DriverStats -> BlackListedDriverResp
    mkBlackListedDriverResp person personStat =
      BlackListedDriverResp
        { id = person.id.getId,
          driverName = person.firstName,
          driverRating = personStat >>= (.rating)
        }

unblockDriver :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => Id Merchant -> Id Person.Person -> Maybe Text -> GetFavouriteDriverInfoReq -> m APISuccess
unblockDriver merchantId driverId apiKey GetFavouriteDriverInfoReq {..} = do
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  numberHash <- getDbHash customerMobileNumber
  rider <- B.runInReplica $ QRD.findByMobileNumberHashAndMerchant numberHash merchant.id >>= fromMaybeM (InternalError "Rider does not exist")
  mbCorrelation <- RDC.findByRiderIdAndDriverId rider.id driverId
  whenJust mbCorrelation $ \correlation ->
    when (correlation.blackListed == Just True) $
      RDC.updateBlackListedDriverForRider (Just False) rider.id driverId
  pure APISuccess.Success
