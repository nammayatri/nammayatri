{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.RideSummary where

import Data.Time (Day)
import Domain.Types.DailyStats as DDS
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DailyStats as SQDS

data DriverRideSummaryResp = DriverRideSummaryResp
  { earnings :: Money,
    earningsWithCurrency :: PriceAPIEntity,
    rideDistance :: Meters,
    rideDistanceWithUnit :: Distance,
    rideDate :: Day,
    noOfRides :: Int,
    tipAmount :: PriceAPIEntity,
    cancellationCharges :: PriceAPIEntity,
    rideDuration :: Seconds
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

newtype DriverRideSummaryListResp = DriverRideSummaryListResp
  { list :: [DriverRideSummaryResp]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

listDailyRidesSummary :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DP.Person -> Id Merchant.Merchant -> Id DM.MerchantOperatingCity -> [Day] -> m DriverRideSummaryListResp
listDailyRidesSummary driverId _ merchantOpCityId req = do
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
  dailyStatsList <- mapM (SQDS.findByDriverIdAndDate driverId) req
  let list = mkRideSummaryList (fromMaybe False (mbTransporterConfig >>= (.showGrossFares))) (catMaybes dailyStatsList)
  return $ DriverRideSummaryListResp {..}

mkRideSummaryList :: Bool -> [DDS.DailyStats] -> [DriverRideSummaryResp]
mkRideSummaryList showGrossFares =
  map
    ( \x ->
        let shownEarnings = (if showGrossFares then x.totalGrossEarnings else x.totalEarnings) + x.tipAmount
         in DriverRideSummaryResp
              { earnings = roundToIntegral shownEarnings,
                earningsWithCurrency = PriceAPIEntity (roundAmountByCurrency' x.currency shownEarnings) x.currency,
                rideDistance = x.totalDistance,
                rideDistanceWithUnit = convertMetersToDistance x.distanceUnit x.totalDistance,
                rideDate = x.merchantLocalDate,
                noOfRides = x.numRides,
                tipAmount = PriceAPIEntity x.tipAmount x.currency,
                cancellationCharges = PriceAPIEntity (roundAmountByCurrency' x.currency x.cancellationCharges) x.currency,
                rideDuration = x.totalRideTime
              }
    )
