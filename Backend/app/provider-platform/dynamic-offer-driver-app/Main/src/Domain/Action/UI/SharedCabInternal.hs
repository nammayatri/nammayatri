module Domain.Action.UI.SharedCabInternal
  ( postSharedCabDemandNudge,
    postSharedCabCheckInFCM,
  )
where

import API.Types.UI.SharedCabInternal (SharedCabCheckInReq, SharedCabDemandNudgeReq)
import qualified Domain.Action.Internal.SharedCabAllocation as DAllocation
import qualified Domain.Action.Internal.SharedCabDemandNudge as DDemandNudge
import Domain.Types.Merchant (Merchant)
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.APISuccess (APISuccess)
import Kernel.Types.Id (Id)

postSharedCabDemandNudge :: Id Merchant -> Maybe Text -> SharedCabDemandNudgeReq -> Flow APISuccess
postSharedCabDemandNudge = DDemandNudge.sharedCabDemandNudge

postSharedCabCheckInFCM :: Maybe Text -> SharedCabCheckInReq -> Flow APISuccess
postSharedCabCheckInFCM mbToken req = DAllocation.sharedCabCheckInFCM req mbToken
