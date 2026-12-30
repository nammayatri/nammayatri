{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.DriverRideRequestStats
  ( API,
    handler,
  )
where

import qualified API.Types.UI.DriverRideRequestStats
import qualified Control.Lens
import qualified Data.Time
import qualified Domain.Action.UI.DriverRideRequestStats
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API = TokenAuth :> "driver" :> "stats" :> "rideRequests" :> QueryParam "date" Data.Time.Day :> Get '[JSON] API.Types.UI.DriverRideRequestStats.DriverRideRequestStatsResp

handler :: Environment.FlowServer API
handler = getDriverStatsRideRequests

getDriverStatsRideRequests ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Data.Time.Day ->
  Environment.FlowHandler API.Types.UI.DriverRideRequestStats.DriverRideRequestStatsResp
getDriverStatsRideRequests auth date = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.DriverRideRequestStats.getDriverStatsRideRequests (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) date
