module Lib.BmsBackend.API.Attendance where

import qualified EulerHS.Types as ET
import Kernel.Prelude
import Lib.BmsBackend.Types
import Servant

type MarkAttendanceAPI =
  "attendance"
    :> ReqBody '[JSON] MarkAttendanceReq
    :> Post '[JSON] MarkAttendanceResp

markAttendanceAPI :: Proxy MarkAttendanceAPI
markAttendanceAPI = Proxy

markAttendance :: MarkAttendanceReq -> ET.EulerClient MarkAttendanceResp
markAttendance = ET.client markAttendanceAPI
