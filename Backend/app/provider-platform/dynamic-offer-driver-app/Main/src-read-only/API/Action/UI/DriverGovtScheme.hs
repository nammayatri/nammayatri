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
import qualified Domain.Types.DriverGovtScheme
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
  ( TokenAuth :> "driver" :> "govtScheme" :> "consent" :> MandatoryQueryParam "scheme" Domain.Types.DriverGovtScheme.GovtScheme
      :> Get
           '[JSON]
           API.Types.UI.DriverGovtScheme.GovtSchemeConsentRes
  )
    :<|> TokenAuth
    :> "driver"
    :> "govtScheme"
    :> "consent"
    :> ReqBody
         '[JSON]
         API.Types.UI.DriverGovtScheme.GovtSchemeConsentReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

handler :: Environment.FlowServer API
handler = getDriverGovtSchemeConsent :<|> postDriverGovtSchemeConsent

getDriverGovtSchemeConsent ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Domain.Types.DriverGovtScheme.GovtScheme ->
  Environment.FlowHandler API.Types.UI.DriverGovtScheme.GovtSchemeConsentRes
getDriverGovtSchemeConsent auth scheme = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.DriverGovtScheme.getDriverGovtSchemeConsent (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) scheme

postDriverGovtSchemeConsent ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.DriverGovtScheme.GovtSchemeConsentReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postDriverGovtSchemeConsent auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.DriverGovtScheme.postDriverGovtSchemeConsent (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req
