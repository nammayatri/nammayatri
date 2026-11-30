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
    reportedByName :: Maybe Text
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
        "reported_by_name" .= reportedByName
      ]

instance FromJSON SubmitInspectionReq where
  parseJSON = withObject "SubmitInspectionReq" $ \o ->
    SubmitInspectionReq
      <$> o .: "idempotency_key"
      <*> o .: "bus_id"
      <*> o .:? "gtfs_id"
      <*> o .:? "route_id"
      <*> o .:? "depot_id"
      <*> o .: "checklist_items"
      <*> o .:? "overall_note"
      <*> o .:? "reported_by_employee_token"
      <*> o .:? "reported_by_name"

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
