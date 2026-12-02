{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.SharedCabInternal
  ( API,
    handler,
  )
where

import qualified API.Types.UI.SharedCabInternal
import qualified Data.Time
import qualified Domain.Action.UI.SharedCabInternal
import qualified Domain.Types.Merchant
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
  ( "sharedCab"
      :> ( Capture "merchantId" (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant)
             :> ( "demandNudge"
                    :> ( Header "token" Kernel.Prelude.Text
                           :> ( ReqBody
                                  '[JSON]
                                  API.Types.UI.SharedCabInternal.SharedCabDemandNudgeReq
                                  :> Post
                                       '[JSON]
                                       Kernel.Types.APISuccess.APISuccess
                              )
                       )
                )
         )
  )
    :<|> ( "sharedCabCheckInFCM"
             :> ( Header
                    "token"
                    Kernel.Prelude.Text
                    :> ( ReqBody
                           '[JSON]
                           API.Types.UI.SharedCabInternal.SharedCabCheckInReq
                           :> Post
                                '[JSON]
                                Kernel.Types.APISuccess.APISuccess
                       )
                )
         )

handler :: Environment.FlowServer API
handler = postSharedCabDemandNudge :<|> postSharedCabCheckInFCM

postSharedCabDemandNudge :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.UI.SharedCabInternal.SharedCabDemandNudgeReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))
postSharedCabDemandNudge a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.SharedCabInternal.postSharedCabDemandNudge a3 a2 a1

postSharedCabCheckInFCM :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (API.Types.UI.SharedCabInternal.SharedCabCheckInReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postSharedCabCheckInFCM a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.SharedCabInternal.postSharedCabCheckInFCM a2 a1
