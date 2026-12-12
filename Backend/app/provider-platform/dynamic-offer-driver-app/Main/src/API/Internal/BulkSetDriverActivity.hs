module API.Internal.BulkSetDriverActivity
  ( API,
    handler,
  )
where

import qualified Domain.Action.Internal.BulkSetDriverActivity as Domain
import Environment
import EulerHS.Prelude
import Kernel.Utils.Common
import Servant

-- | Called by Plasma; the token is the merchant's internal api key, as for @/internal/notification/send@.
type API =
  "bulkSetDriverActivity"
    :> Header "token" Text
    :> ReqBody '[JSON] Domain.BulkSetDriverActivityReq
    :> Post '[JSON] Domain.BulkSetDriverActivityRes

handler :: FlowServer API
handler mbToken = withFlowHandlerAPI . Domain.bulkSetDriverActivity mbToken
