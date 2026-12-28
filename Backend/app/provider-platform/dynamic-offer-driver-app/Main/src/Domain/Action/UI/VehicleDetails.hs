module Domain.Action.UI.VehicleDetails where

import qualified API.Types.UI.VehicleDetails
import Data.List (nub)
import qualified Domain.Action.Common.VehicleDetails as CVehicleDetails
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.VehicleDetails
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.Common (fromMaybeM)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.VehicleDetails as QCVehicleDetails
import qualified Storage.Queries.VehicleDetails as QVehicleDetails
import Tools.Error

getVehicleMakes ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Domain.Types.FleetOwnership.VehicleType ->
    Environment.Flow API.Types.UI.VehicleDetails.VehicleMakesResp
  )
getVehicleMakes (_, _, _) mbVehicleType = do
  vehicleDetails <- CVehicleDetails.forVehicleType mbVehicleType <$> QCVehicleDetails.findAllVehicleDetails
  let makes = map Domain.Types.VehicleDetails.make vehicleDetails
  let makesWithoutDuplicates = nub makes
  pure $ API.Types.UI.VehicleDetails.VehicleMakesResp makesWithoutDuplicates

postVehicleModels ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Domain.Types.FleetOwnership.VehicleType ->
    API.Types.UI.VehicleDetails.VehicleModelsReq ->
    Environment.Flow API.Types.UI.VehicleDetails.VehicleModelsResp
  )
postVehicleModels (_, _, _) mbVehicleType (API.Types.UI.VehicleDetails.VehicleModelsReq make) = do
  vehicleDetails <- CVehicleDetails.forVehicleType mbVehicleType <$> QCVehicleDetails.findByMakeAndYear make Nothing
  let models = map Domain.Types.VehicleDetails.model vehicleDetails
  pure $ API.Types.UI.VehicleDetails.VehicleModelsResp models

getVehicleModelsV2 ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Domain.Types.FleetOwnership.VehicleType ->
    Environment.Flow [API.Types.UI.VehicleDetails.VehicleMakeModelsItem]
  )
getVehicleModelsV2 (_, _, merchantOperatingCityId) mbVehicleType = do
  merchantOpCity <-
    CQMOC.findById merchantOperatingCityId
      >>= fromMaybeM
        (MerchantOperatingCityNotFound $ "merchantOperatingCityId: " <> merchantOperatingCityId.getId)
  vehicleDetails <- CVehicleDetails.forVehicleType mbVehicleType <$> QVehicleDetails.findAllByCountryAndMerchantOperatingCityIdWithFallback merchantOpCity.country merchantOpCity.id
  pure $
    CVehicleDetails.toMakeModelTuples vehicleDetails
      <&> \(make, models) ->
        API.Types.UI.VehicleDetails.VehicleMakeModelsItem {make, models}

postVehicleDetails ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe Domain.Types.FleetOwnership.VehicleType ->
    API.Types.UI.VehicleDetails.VehicleDetailsReq ->
    Environment.Flow Domain.Types.VehicleDetails.VehicleDetails
  )
postVehicleDetails (_, _, _) mbVehicleType (API.Types.UI.VehicleDetails.VehicleDetailsReq make model) = do
  mbTypedDetails <- if isJust mbVehicleType then QCVehicleDetails.findByMakeAndModelAndYear make model Nothing mbVehicleType else pure Nothing
  case mbTypedDetails of
    Just typedDetails -> pure typedDetails
    Nothing -> QCVehicleDetails.findByMakeAndModelAndYear make model Nothing Nothing >>= fromMaybeM (InvalidRequest "vehicle detail not found")
