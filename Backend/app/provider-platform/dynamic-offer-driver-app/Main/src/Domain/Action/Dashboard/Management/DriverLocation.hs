module Domain.Action.Dashboard.Management.DriverLocation (postDriverLocationList) where

import qualified API.Types.ProviderPlatform.Management.Endpoints.Driver as Common
import qualified Dashboard.Common.Driver as DCommon
import qualified Domain.Action.Dashboard.Management.Driver as DDriver
import qualified Domain.Types.Merchant as DM
import qualified Environment
import EulerHS.Prelude hiding (id)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id

postDriverLocationList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  DCommon.DriverIds ->
  Environment.Flow Common.DriverLocationRes
postDriverLocationList = DDriver.getDriverLocation
