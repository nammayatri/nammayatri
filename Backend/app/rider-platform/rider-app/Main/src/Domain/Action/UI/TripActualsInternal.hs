module Domain.Action.UI.TripActualsInternal
  ( getInternalTripActuals,
  )
where

import qualified "beckn-spec" BecknV2.FRFS.Enums as Spec
import qualified "beckn-spec" BecknV2.OnDemand.Enums as Enums
import qualified Domain.Action.UI.RoutePolylinesInternal as RoutePolylinesInternal
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Utils.Common
import SharedLogic.External.Nandi.Types (TripActualsPage)
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.Queries.IntegratedBPPConfigExtra as QIBC
import Tools.Error

-- Scheduled vs actual trips of one duty day, read from GIMS for control-center's trip monitoring.
getInternalTripActuals ::
  Maybe Text ->
  Maybe Bool ->
  Maybe Int ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Text ->
  Text ->
  Enums.VehicleCategory ->
  Maybe Text ->
  Environment.Flow TripActualsPage
getInternalTripActuals depotId lateOnly onTimeWithinMinutes order page pageSize routeId sortKey status gtfsId serviceDate vehicleCategory mbApiKey = do
  RoutePolylinesInternal.checkApiKey mbApiKey
  bppConfig <-
    QIBC.findByFeedKeyAndPlatformAndVehicleCategory gtfsId (show Spec.FRFS) vehicleCategory DIBC.MULTIMODAL
      >>= fromMaybeM IntegratedBPPConfigNotFound
  OTPRest.getTripActuals serviceDate depotId routeId status onTimeWithinMinutes lateOnly sortKey order page pageSize bppConfig
