{-
  Finance.Audit.Service

  Concrete audit trail operations for domain use.
  Implements LAW 2: Immutability of History (append-only).
  Uses generated Beam queries internally.
-}

module Lib.Finance.Audit.Service
  ( -- * Audit operations
    logAudit,
    logAuditMany,
    getAuditLog,
    getAuditByAction,
    getAuditByActor,

    -- * Input types (re-export from Interface)
    module Lib.Finance.Audit.Interface,
  )
where

import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import Lib.Finance.Audit.Interface
import Lib.Finance.Domain.Types.AuditEntry
import Lib.Finance.Error.Types
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Queries.AuditEntry as QAudit

-- | Shared builder: an 'AuditInput' plus a fresh id and timestamp becomes a
--   complete 'AuditEntry'. Both the single-row 'logAudit' and the bulk
--   'logAuditMany' go through this so field mapping / defaults / UNKNOWN-actor
--   warning stay in exactly one place.
mkAuditEntry :: (MonadFlow m) => AuditInput -> m AuditEntry
mkAuditEntry input = do
  now <- getCurrentTime
  auditId <- generateGUID
  when (input.actorType == UNKNOWN) $
    logWarning $ "Finance audit: UNKNOWN actor type was applied for auditId: " <> auditId <> "; requestId: " <> fromMaybe "none" input.actorId
  pure
    AuditEntry
      { id = Id auditId,
        entityType = input.entityType,
        entityId = input.entityId,
        action = input.action,
        actorType = input.actorType,
        actorId = input.actorId,
        previousState = input.beforeState,
        newState = input.afterState,
        metadata = Nothing,
        ipAddress = Nothing,
        merchantId = input.merchantId,
        merchantOperatingCityId = input.merchantOperatingCityId,
        createdAt = now,
        updatedAt = now
      }

logAudit ::
  (BeamFlow.BeamFlow m r) =>
  AuditInput ->
  m (Either FinanceError AuditEntry)
logAudit input = do
  entry <- mkAuditEntry input
  QAudit.create entry
  pure $ Right entry

logAuditMany ::
  (BeamFlow.BeamFlow m r) =>
  [AuditInput] ->
  m ()
logAuditMany [] = pure ()
logAuditMany inputs = do
  entries <- traverse mkAuditEntry inputs
  QAudit.createManyAtomic entries

-- | Get audit log for an entity
getAuditLog ::
  (BeamFlow.BeamFlow m r) =>
  AuditEntityType ->
  Text -> -- Entity ID
  m [AuditEntry]
getAuditLog = QAudit.findByEntity

-- | Get audit entries by action type
getAuditByAction ::
  (BeamFlow.BeamFlow m r) =>
  AuditEntityType ->
  AuditAction ->
  m [AuditEntry]
getAuditByAction = QAudit.findByAction

-- | Get audit entries by actor
getAuditByActor ::
  (BeamFlow.BeamFlow m r) =>
  ActorType -> -- Actor type (e.g., "DRIVER", "SYSTEM", "ADMIN")
  Maybe Text -> -- Actor ID (optional)
  m [AuditEntry]
getAuditByActor = QAudit.findByActor
