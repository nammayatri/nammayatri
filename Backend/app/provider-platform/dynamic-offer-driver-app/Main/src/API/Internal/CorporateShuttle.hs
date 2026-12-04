module API.Internal.CorporateShuttle (API, handler) where

import qualified Domain.Action.Internal.CorporateShuttle as Domain
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified SharedLogic.SharedRun.Materialise as Materialise
import Storage.Beam.SystemConfigs ()

-- | The corporate shuttle (BAP -> BPP): a session's confirmed trips, with their stops and times, become runs.
type API =
  "corporateShuttle"
    :> Capture "merchantId" (Id DM.Merchant)
    :> Capture "merchantOperatingCityId" (Id DMOC.MerchantOperatingCity)
    :> "plannedRuns"
    :> Header "token" Text
    :> ReqBody '[JSON] Materialise.PlannedRunsReq
    :> Post '[JSON] Materialise.PlannedRunsRes

handler :: FlowServer API
handler = plannedRuns

plannedRuns :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe Text -> Materialise.PlannedRunsReq -> FlowHandler Materialise.PlannedRunsRes
plannedRuns merchantId cityId apiKey = withFlowHandlerAPI . Domain.plannedRuns merchantId cityId apiKey
