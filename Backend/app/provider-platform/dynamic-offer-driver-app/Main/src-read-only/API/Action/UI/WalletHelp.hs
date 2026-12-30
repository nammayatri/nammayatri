{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.WalletHelp
  ( API,
    handler,
  )
where

import qualified API.Types.UI.WalletHelp
import qualified Control.Lens
import qualified Domain.Action.UI.WalletHelp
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
  ( TokenAuth :> "wallet" :> "help" :> "line" :> MandatoryQueryParam "lineRef" Kernel.Prelude.Text
      :> Get
           ('[JSON])
           API.Types.UI.WalletHelp.WalletHelpLineRes
  )
    :<|> TokenAuth
    :> "wallet"
    :> "help"
    :> "general"
    :> Get
         ('[JSON])
         API.Types.UI.WalletHelp.WalletHelpGeneralRes
    :<|> TokenAuth
    :> "wallet"
    :> "help"
    :> "answer"
    :> QueryParam
         "lineRef"
         Kernel.Prelude.Text
    :> MandatoryQueryParam
         "question"
         API.Types.UI.WalletHelp.WalletHelpQuestion
    :> Get
         ('[JSON])
         API.Types.UI.WalletHelp.WalletHelpAnswerRes
    :<|> TokenAuth
    :> "wallet"
    :> "help"
    :> "support"
    :> ReqBody
         ('[JSON])
         API.Types.UI.WalletHelp.WalletHelpSupportReq
    :> Post
         ('[JSON])
         API.Types.UI.WalletHelp.WalletHelpSupportRes
    :<|> TokenAuth
    :> "wallet"
    :> "help"
    :> "requests"
    :> Get
         ('[JSON])
         API.Types.UI.WalletHelp.WalletHelpRequestsRes

handler :: Environment.FlowServer API
handler = getWalletHelpLine :<|> getWalletHelpGeneral :<|> getWalletHelpAnswer :<|> postWalletHelpSupport :<|> getWalletHelpRequests

getWalletHelpLine ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Text ->
  Environment.FlowHandler API.Types.UI.WalletHelp.WalletHelpLineRes
getWalletHelpLine auth lineRef = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.WalletHelp.getWalletHelpLine (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) lineRef

getWalletHelpGeneral ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler API.Types.UI.WalletHelp.WalletHelpGeneralRes
getWalletHelpGeneral auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.WalletHelp.getWalletHelpGeneral (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)

getWalletHelpAnswer ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  API.Types.UI.WalletHelp.WalletHelpQuestion ->
  Environment.FlowHandler API.Types.UI.WalletHelp.WalletHelpAnswerRes
getWalletHelpAnswer auth lineRef question = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.WalletHelp.getWalletHelpAnswer (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) lineRef question

postWalletHelpSupport ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.WalletHelp.WalletHelpSupportReq ->
  Environment.FlowHandler API.Types.UI.WalletHelp.WalletHelpSupportRes
postWalletHelpSupport auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.WalletHelp.postWalletHelpSupport (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

getWalletHelpRequests ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler API.Types.UI.WalletHelp.WalletHelpRequestsRes
getWalletHelpRequests auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.WalletHelp.getWalletHelpRequests (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)
