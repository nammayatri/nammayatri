module Lib.BmsBackend.Flow where

import EulerHS.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Utils.Common
import qualified Lib.BmsBackend.API.Attendance as AttendanceAPI
import qualified Lib.BmsBackend.API.Events as EventsAPI
import qualified Lib.BmsBackend.API.Inspections as InspectionsAPI
import Lib.BmsBackend.Types
import TransactionLogs.ONDC.Flow ()

-- orphan ToJSON NoContent, required by callAPI's response logging

-- | Throws on any bms failure so the caller can refuse the driver's report rather than
-- recording one bms never received.
reportEvent ::
  ( CoreMetrics m,
    MonadFlow m,
    HasShortDurationRetryCfg r c,
    HasRequestId r,
    MonadReader r m
  ) =>
  BmsBackendConfig ->
  ReportEventReq ->
  m ()
reportEvent cfg req = do
  let url = cfg.url
  void $
    withShortRetry $
      callAPI url (EventsAPI.reportEvent req) "bmsReportEvent" EventsAPI.reportEventAPI
        >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_BMS_REPORT_EVENT_API") url)

submitInspection ::
  ( CoreMetrics m,
    MonadFlow m,
    HasShortDurationRetryCfg r c,
    HasRequestId r,
    MonadReader r m
  ) =>
  BmsBackendConfig ->
  SubmitInspectionReq ->
  m SubmitInspectionResp
submitInspection cfg req = do
  let url = cfg.url
  withShortRetry $
    callAPI url (InspectionsAPI.submitInspection req) "bmsSubmitInspection" InspectionsAPI.submitInspectionAPI
      >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_BMS_SUBMIT_INSPECTION_API") url)

-- | Nammayatri persists nothing of its own here either -- bms-backend's
-- `attendance` table is the only copy, same design as 'submitInspection'.
markAttendance ::
  ( CoreMetrics m,
    MonadFlow m,
    HasShortDurationRetryCfg r c,
    HasRequestId r,
    MonadReader r m
  ) =>
  BmsBackendConfig ->
  MarkAttendanceReq ->
  m MarkAttendanceResp
markAttendance cfg req = do
  let url = cfg.url
  withShortRetry $
    callAPI url (AttendanceAPI.markAttendance req) "bmsMarkAttendance" AttendanceAPI.markAttendanceAPI
      >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_BMS_MARK_ATTENDANCE_API") url)

-- | Scoped to one employee's own history -- bms-backend's /attendance already supports this
-- filter (it's the same endpoint control-center's dashboard reads, unfiltered by employee).
listAttendance ::
  ( CoreMetrics m,
    MonadFlow m,
    HasShortDurationRetryCfg r c,
    HasRequestId r,
    MonadReader r m
  ) =>
  BmsBackendConfig ->
  Text ->
  Int ->
  m [AttendanceRecord]
listAttendance cfg employeeToken limit = do
  let url = cfg.url
  withShortRetry $
    callAPI url (AttendanceAPI.listAttendance (Just employeeToken) (Just limit)) "bmsListAttendance" AttendanceAPI.listAttendanceAPI
      >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_BMS_LIST_ATTENDANCE_API") url)
