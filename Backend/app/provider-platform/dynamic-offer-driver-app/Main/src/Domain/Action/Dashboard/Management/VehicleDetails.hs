module Domain.Action.Dashboard.Management.VehicleDetails
  ( getVehicleDetailsVehicleModels,
  )
where

import qualified API.Types.ProviderPlatform.Management.VehicleDetails
import qualified Domain.Action.Common.VehicleDetails as CVehicleDetails
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.Merchant
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (fromMaybeM)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.VehicleDetails as QVehicleDetails
import qualified Tools.Fields as Fields

getVehicleDetailsVehicleModels :: (Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Maybe Domain.Types.FleetOwnership.VehicleType -> Environment.Flow [API.Types.ProviderPlatform.Management.VehicleDetails.VehicleMakeModelsItem])
getVehicleDetailsVehicleModels merchantShortId opCity mbVehicleType = do
  merchantOpCity <- resolveMerchantOpCity opCity
  vehicleDetails <- CVehicleDetails.forVehicleType mbVehicleType <$> QVehicleDetails.findAllByCountryAndMerchantOperatingCityIdWithFallback merchantOpCity.country merchantOpCity.id
  pure $
    CVehicleDetails.toMakeModelTuples vehicleDetails
      <&> \(make, models) ->
        API.Types.ProviderPlatform.Management.VehicleDetails.VehicleMakeModelsItem {make, models}
  where
    resolveMerchantOpCity city' =
      CQMOC.findByMerchantShortIdAndCity merchantShortId city'
        >>= fromMaybeM
          (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show city')
