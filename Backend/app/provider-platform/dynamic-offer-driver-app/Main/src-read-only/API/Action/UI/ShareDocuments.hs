{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.ShareDocuments
  ( API,
    handler,
  )
where

import qualified API.Types.UI.ShareDocuments
import qualified Control.Lens
import qualified Domain.Action.UI.ShareDocuments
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
  ( TokenAuth :> "driver" :> "shareDocuments"
      :> Get
           ('[JSON])
           API.Types.UI.ShareDocuments.ShareDocumentsRes
  )
    :<|> TokenAuth
    :> "driver"
    :> "shareDocuments"
    :> "message"
    :> ReqBody
         ('[JSON])
         API.Types.UI.ShareDocuments.ShareDocumentsMessageReq
    :> Post
         ('[JSON])
         API.Types.UI.ShareDocuments.ShareDocumentsMessageRes

handler :: Environment.FlowServer API
handler = getDriverShareDocuments :<|> postDriverShareDocumentsMessage

getDriverShareDocuments ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler API.Types.UI.ShareDocuments.ShareDocumentsRes
getDriverShareDocuments auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.ShareDocuments.getDriverShareDocuments (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)

postDriverShareDocumentsMessage ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.ShareDocuments.ShareDocumentsMessageReq ->
  Environment.FlowHandler API.Types.UI.ShareDocuments.ShareDocumentsMessageRes
postDriverShareDocumentsMessage auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.ShareDocuments.postDriverShareDocumentsMessage (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req
