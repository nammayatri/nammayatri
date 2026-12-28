{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.DriverGovtScheme
  ( API,
    handler,
  )
where

import qualified API.Types.UI.DriverGovtScheme
import qualified Control.Lens
import qualified Domain.Action.UI.DriverGovtScheme
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  (TokenAuth :> "driver" :> "nps" :> "consent" :> Get '[JSON] API.Types.UI.DriverGovtScheme.NpsConsentRes) :<|> TokenAuth :> "driver" :> "nps" :> "consent"
    :> ReqBody
         '[JSON]
         API.Types.UI.DriverGovtScheme.NpsConsentReq
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

handler :: Environment.FlowServer API
handler = getDriverNpsConsent :<|> postDriverNpsConsent

getDriverNpsConsent ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler API.Types.UI.DriverGovtScheme.NpsConsentRes
getDriverNpsConsent auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.DriverGovtScheme.getDriverNpsConsent (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)

postDriverNpsConsent ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.DriverGovtScheme.NpsConsentReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postDriverNpsConsent auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.DriverGovtScheme.postDriverNpsConsent (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req
