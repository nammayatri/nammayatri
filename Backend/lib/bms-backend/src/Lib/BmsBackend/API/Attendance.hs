module Lib.BmsBackend.API.Attendance where

import qualified EulerHS.Types as ET
import Kernel.Prelude
import Lib.BmsBackend.Types
import Servant

-- | Same shared-secret posture as Inspections' `/inspections` -- see that
-- module's doc comment for why these two routes are the only ones with
-- any auth at all.
type MarkAttendanceAPI =
  Header "x-tms-ingest-key" Text
    :> "attendance"
    :> ReqBody '[JSON] MarkAttendanceReq
    :> Post '[JSON] MarkAttendanceResp

markAttendanceAPI :: Proxy MarkAttendanceAPI
markAttendanceAPI = Proxy

markAttendance :: Maybe Text -> MarkAttendanceReq -> ET.EulerClient MarkAttendanceResp
markAttendance = ET.client markAttendanceAPI
