{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.DriverRideRequestList
  ( API,
    handler,
  )
where

import qualified API.Types.UI.DriverRideRequestList
import qualified Control.Lens
import qualified Domain.Action.UI.DriverRideRequestList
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

type API =
  TokenAuth :> "driver" :> "rideRequests" :> "list" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int
    :> MandatoryQueryParam
         "from"
         Kernel.Prelude.UTCTime
    :> MandatoryQueryParam "to" Kernel.Prelude.UTCTime
    :> Get
         '[JSON]
         API.Types.UI.DriverRideRequestList.DriverRideRequestListResp

handler :: Environment.FlowServer API
handler = getDriverRideRequestsList

getDriverRideRequestsList ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.UTCTime ->
  Kernel.Prelude.UTCTime ->
  Environment.FlowHandler API.Types.UI.DriverRideRequestList.DriverRideRequestListResp
getDriverRideRequestsList auth limit offset from to = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.DriverRideRequestList.getDriverRideRequestsList (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) limit offset from to
