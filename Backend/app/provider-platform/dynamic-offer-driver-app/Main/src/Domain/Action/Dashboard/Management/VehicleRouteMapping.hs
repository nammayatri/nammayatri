module Domain.Action.Dashboard.Management.VehicleRouteMapping (postVehicleRouteMappingAssign) where

import qualified API.Types.ProviderPlatform.Management.VehicleRouteMapping as Common
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.Common as DCommon
import Domain.Types.FleetDriverAssociation (FleetDriverAssociation (..))
import qualified Domain.Types.Merchant as DM
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity (..))
import qualified Domain.Types.Person as DP
import Domain.Types.Vehicle (Vehicle (..))
import qualified Domain.Types.VehicleRouteMapping as DVRM
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Encryption (encrypt, getDbHash)
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.FleetDriverAssociation as QFDA
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleRouteMapping as VRM
import Tools.Error

-- | Binds the vehicle of the driver with this number to the route: a shared run of the route with no driver named is
-- then handed to them (SharedLogic.SharedRoute.Run.boundVehicleDrivers). Binding it again refreshes the row.
postVehicleRouteMappingAssign :: ShortId DM.Merchant -> Context.City -> Common.VehicleRouteMappingAssignReq -> Environment.Flow APISuccess
postVehicleRouteMappingAssign merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let routeCode = T.strip req.routeCode
      mobileNumber = T.strip req.driverMobileNumber
      mobileCountryCode = fromMaybe "+91" (DCommon.appendPlusInMobileCountryCode req.driverMobileCountryCode)
  when (T.null routeCode) $ throwError (InvalidRequest "routeCode is required")
  mobileNumberHash <- getDbHash mobileNumber
  driver <-
    QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode mobileNumberHash merchant.id DP.DRIVER
      >>= fromMaybeM (PersonDoesNotExist $ mobileCountryCode <> mobileNumber)
  unless (driver.merchantOperatingCityId == merchantOpCity.id) $ throwError (PersonDoesNotExist $ mobileCountryCode <> mobileNumber)
  vehicle <- QVehicle.findById driver.id >>= fromMaybeM (VehicleNotFound driver.id.getId)
  -- the column is required; the shuttle never reads it, the bus flow (WMB) reads it as the vehicle's fleet
  fleetOwnerId <- maybe driver.id (Id . (.fleetOwnerId)) <$> QFDA.findByDriverId driver.id True
  now <- getCurrentTime
  vehicleNumber <- encrypt vehicle.registrationNo
  vehicleNumberHash <- getDbHash vehicle.registrationNo
  VRM.upsert
    DVRM.VehicleRouteMapping
      { blocked = False,
        fleetOwnerId,
        merchantId = merchant.id,
        merchantOperatingCityId = merchantOpCity.id,
        routeCode,
        vehicleNumber,
        createdAt = now,
        updatedAt = now
      }
    vehicleNumberHash
  logInfo $ "vehicle route mapping: driver " <> driver.id.getId <> "'s vehicle bound to route " <> routeCode
  pure Success
