module Lib.BmsBackend.Types where

import Data.Aeson
import Data.OpenApi ()
import Kernel.Prelude
import Kernel.Utils.Dhall (FromDhall)

newtype BmsBackendConfig = BmsBackendConfig {url :: BaseUrl}
  deriving (Generic, FromJSON, ToJSON, Show, Eq, FromDhall)

data ReportEventReq = ReportEventReq
  { idempotencyKey :: Text,
    alertType :: Text,
    busId :: Text,
    depotId :: Maybe Text,
    description :: Maybe Text,
    reportedByEmployeeToken :: Maybe Text,
    reportedByName :: Maybe Text,
    -- | Which city/feed this bus belongs to (bms-backend TelemetryEvent/Incident gtfs_id).
    -- Resolved by the caller from IntegratedBPPConfig.feedKey.
    gtfsId :: Maybe Text,
    -- | The bus's current route, if known, from the caller's GIMS current-trip lookup.
    routeId :: Maybe Text
  }
  deriving (Generic, Show)

instance ToJSON ReportEventReq where
  toJSON ReportEventReq {..} =
    object
      [ "idempotency_key" .= idempotencyKey,
        "alert_type" .= alertType,
        "bus_id" .= busId,
        "depot_id" .= depotId,
        "description" .= description,
        "reported_by_employee_token" .= reportedByEmployeeToken,
        "reported_by_name" .= reportedByName,
        "gtfs_id" .= gtfsId,
        "route_id" .= routeId
      ]

instance FromJSON ReportEventReq where
  parseJSON = withObject "ReportEventReq" $ \o ->
    ReportEventReq
      <$> o .: "idempotency_key"
      <*> o .: "alert_type"
      <*> o .: "bus_id"
      <*> o .:? "depot_id"
      <*> o .:? "description"
      <*> o .:? "reported_by_employee_token"
      <*> o .:? "reported_by_name"
      <*> o .:? "gtfs_id"
      <*> o .:? "route_id"

-- | The one checklist-item shape, used on both sides of the relay:
-- nammayatri's own API spec imports this directly (see
-- FRFSFleetOperator.yaml's `imports:`) instead of redeclaring an
-- identical record, so there is exactly one Haskell type for "a checklist
-- item" rather than two kept in sync by hand. Standard camelCase deriving
-- (no manual instance) matches the mobile app's own wire shape, since
-- that's the only direction this type is ever *decoded* in — nammayatri
-- never receives one back from bms. The one place this needs to become
-- bms's snake_case is encoding the outbound call, handled by
-- `checklistItemToBmsJson` below rather than a second record.
data InspectionChecklistItem = InspectionChecklistItem
  { itemKey :: Text,
    label :: Text,
    hasIssue :: Bool,
    note :: Maybe Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

checklistItemToBmsJson :: InspectionChecklistItem -> Value
checklistItemToBmsJson InspectionChecklistItem {..} =
  object
    [ "item_key" .= itemKey,
      "label" .= label,
      "has_issue" .= hasIssue,
      "note" .= note
    ]

data SubmitInspectionReq = SubmitInspectionReq
  { idempotencyKey :: Text,
    busId :: Text,
    gtfsId :: Maybe Text,
    routeId :: Maybe Text,
    depotId :: Maybe Text,
    checklistItems :: [InspectionChecklistItem],
    overallNote :: Maybe Text,
    reportedByEmployeeToken :: Maybe Text,
    reportedByName :: Maybe Text,
    tripNumber :: Maybe Int
  }
  deriving (Generic, Show)

instance ToJSON SubmitInspectionReq where
  toJSON SubmitInspectionReq {..} =
    object
      [ "idempotency_key" .= idempotencyKey,
        "bus_id" .= busId,
        "gtfs_id" .= gtfsId,
        "route_id" .= routeId,
        "depot_id" .= depotId,
        "checklist_items" .= map checklistItemToBmsJson checklistItems,
        "overall_note" .= overallNote,
        "reported_by_employee_token" .= reportedByEmployeeToken,
        "reported_by_name" .= reportedByName,
        "trip_number" .= tripNumber
      ]

instance FromJSON SubmitInspectionReq where
  parseJSON = withObject "SubmitInspectionReq" $ \o ->
    SubmitInspectionReq
      <$> o .: "idempotency_key"
      <*> o .: "bus_id"
      <*> o .:? "gtfs_id"
      <*> o .:? "route_id"
      <*> o .:? "depot_id"
      -- Mirrors checklistItemToBmsJson's snake_case shape -- the derived
      -- InspectionChecklistItem decoder expects camelCase (the mobile wire
      -- format), which would mismatch what our own ToJSON instance writes here.
      <*> (o .: "checklist_items" >>= traverse (withObject "InspectionChecklistItem" (\c -> InspectionChecklistItem <$> c .: "item_key" <*> c .: "label" <*> c .: "has_issue" <*> c .:? "note")))
      <*> o .:? "overall_note"
      <*> o .:? "reported_by_employee_token"
      <*> o .:? "reported_by_name"
      <*> o .:? "trip_number"

data SubmitInspectionResp = SubmitInspectionResp
  { inspectionId :: Text,
    hasIssues :: Bool
  }
  deriving (Generic, Show)

instance FromJSON SubmitInspectionResp where
  parseJSON = withObject "SubmitInspectionResp" $ \o ->
    SubmitInspectionResp
      <$> o .: "id"
      <*> o .: "has_issues"

instance ToJSON SubmitInspectionResp where
  toJSON SubmitInspectionResp {..} =
    object
      [ "id" .= inspectionId,
        "has_issues" .= hasIssues
      ]

-- | `dutyDate` and `role` are resolved by the caller from GIMS's own
-- waybill record (via gimsCurrentOperation/gimsCurrentTripDetails), never
-- from the client -- same trust boundary as everything else on this path.
data MarkAttendanceReq = MarkAttendanceReq
  { idempotencyKey :: Text,
    employeeToken :: Text,
    role :: Text,
    dutyDate :: Text,
    waybillNo :: Text,
    busId :: Text,
    gtfsId :: Maybe Text,
    routeId :: Maybe Text,
    depotId :: Maybe Text,
    reportedByName :: Maybe Text
  }
  deriving (Generic, Show)

instance ToJSON MarkAttendanceReq where
  toJSON MarkAttendanceReq {..} =
    object
      [ "idempotency_key" .= idempotencyKey,
        "employee_token" .= employeeToken,
        "role" .= role,
        "duty_date" .= dutyDate,
        "waybill_no" .= waybillNo,
        "bus_id" .= busId,
        "gtfs_id" .= gtfsId,
        "route_id" .= routeId,
        "depot_id" .= depotId,
        "reported_by_name" .= reportedByName
      ]

instance FromJSON MarkAttendanceReq where
  parseJSON = withObject "MarkAttendanceReq" $ \o ->
    MarkAttendanceReq
      <$> o .: "idempotency_key"
      <*> o .: "employee_token"
      <*> o .: "role"
      <*> o .: "duty_date"
      <*> o .: "waybill_no"
      <*> o .: "bus_id"
      <*> o .:? "gtfs_id"
      <*> o .:? "route_id"
      <*> o .:? "depot_id"
      <*> o .:? "reported_by_name"

data MarkAttendanceResp = MarkAttendanceResp
  { attendanceId :: Text,
    attendanceDutyDate :: Text
  }
  deriving (Generic, Show)

instance FromJSON MarkAttendanceResp where
  parseJSON = withObject "MarkAttendanceResp" $ \o ->
    MarkAttendanceResp
      <$> o .: "id"
      <*> o .: "duty_date"

instance ToJSON MarkAttendanceResp where
  toJSON MarkAttendanceResp {..} =
    object
      [ "id" .= attendanceId,
        "duty_date" .= attendanceDutyDate
      ]

data AttendanceRecord = AttendanceRecord
  { dutyDate :: Text,
    waybillNo :: Text,
    markedAt :: UTCTime
  }
  deriving (Generic, Show)

instance FromJSON AttendanceRecord where
  parseJSON = withObject "AttendanceRecord" $ \o ->
    AttendanceRecord
      <$> o .: "duty_date"
      <*> o .: "waybill_no"
      <*> o .: "marked_at"

instance ToJSON AttendanceRecord where
  toJSON AttendanceRecord {..} =
    object
      [ "duty_date" .= dutyDate,
        "waybill_no" .= waybillNo,
        "marked_at" .= markedAt
      ]
