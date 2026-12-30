module Domain.Action.Dashboard.Management.FareCalculation
  ( postFareCalculationCalculateFare,
  )
where

import qualified "this" API.Types.ProviderPlatform.Management.FareCalculation as Common
import qualified API.Types.UI.FareCalculator as UI
import qualified Domain.Action.UI.FareCalculator as FC
import qualified Domain.Types.Merchant as DM
import Environment
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.Merchant as SLM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Tools.Error

postFareCalculationCalculateFare :: ShortId DM.Merchant -> Context.City -> Common.FareCalculationReq -> Flow Common.FareCalculationRes
postFareCalculationCalculateFare merchantShortId opCity Common.FareCalculationReq {..} = do
  merchant <- SLM.findMerchantByShortId merchantShortId
  merchantOperatingCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-ShortId-" <> merchantShortId.getShortId <> "-city-" <> show opCity)
  -- False: not priced like a search, so exactly as before (no spikes, version or ATC)
  UI.FareResponse {estimatedFares} <-
    FC.runFareCalculation merchant merchantOperatingCity pickupLatLong dropLatLong distance duration tripCategory False
  pure Common.FareCalculationRes {fares = map toCommonEstimate estimatedFares}

toCommonEstimate :: UI.EstimateApi -> Common.FareCalculationEstimate
toCommonEstimate est =
  Common.FareCalculationEstimate
    { vehicleServiceTier = est.vehicleServiceTier,
      vehicleServiceTierName = est.vehicleServiceTierName,
      tripCategory = est.tripCategory,
      minFare = est.minFare,
      maxFare = est.maxFare,
      estimatedDistance = est.estimatedDistance,
      tollNames = est.tollNames
    }
