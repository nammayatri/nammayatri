module Domain.Action.UI.RoutePolylinesInternal
  ( getInternalRoutePolylines,
    checkApiKey,
  )
where

import qualified API.Types.UI.RoutePolylinesInternal as API
import qualified "beckn-spec" BecknV2.FRFS.Enums as Spec
import qualified "beckn-spec" BecknV2.OnDemand.Enums as Enums
import Data.ByteArray (constEq)
import qualified Data.ByteString as BS
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Route as Fields
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.Error
import Kernel.Utils.Common
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.Queries.IntegratedBPPConfigExtra as QIBC
import Tools.Error

getInternalRoutePolylines ::
  Text ->
  Enums.VehicleCategory ->
  Maybe Text ->
  Environment.Flow [API.RoutePolyline]
getInternalRoutePolylines gtfsId vehicleCategory mbApiKey = do
  checkApiKey mbApiKey
  bppConfig <-
    QIBC.findByFeedKeyAndPlatformAndVehicleCategory gtfsId (show Spec.FRFS) vehicleCategory DIBC.MULTIMODAL
      >>= fromMaybeM IntegratedBPPConfigNotFound
  routes <- OTPRest.getRoutesByGtfsIdWithPolyline bppConfig
  pure [API.RoutePolyline {routeCode = route.code, polyline} | route <- routes, Just polyline <- [route.polyline]]

-- Closed until the key is configured. Constant-time compare.
checkApiKey :: Maybe Text -> Environment.Flow ()
checkApiKey mbApiKey = do
  mbExpected <- asks (.routePolylinesAPIKey)
  case (mbExpected, mbApiKey) of
    (Just expected, Just given)
      | expected /= "" && constEq (encodeUtf8 given :: BS.ByteString) (encodeUtf8 expected :: BS.ByteString) -> pure ()
    _ -> throwError (AuthBlocked "Invalid internal API key")
