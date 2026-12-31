{-
  Copyright 2022-23, Juspay India Pvt Ltd
  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Safety.Domain.Action.UI.Sos where

import Control.Applicative ((<|>))
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified Kernel.Beam.Functions as B
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Tools.Metrics.CoreMetrics
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Safety.Domain.Types.Common as Common
import qualified Safety.Domain.Types.SafetySettings as DSafetySettings
import qualified Safety.Domain.Types.Sos as DSos
import Safety.Storage.BeamFlow
import qualified Safety.Storage.CachedQueries.Sos as CQSos
import qualified Safety.Storage.Queries.SafetySettings as QSafetySettings
import qualified Safety.Storage.Queries.Sos as QSos
import Safety.Tools.Error

-- | Update SOS entityType from NonRide to Ride and update rideId
-- Validates that the SOS exists and has entityType "NonRide" before updating
updateSosFromNonRideToRide ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  DSos.Sos ->
  Id Common.Ride ->
  m ()
updateSosFromNonRideToRide sos newRideId = do
  unless (sos.entityType == Just DSos.NonRide) $
    throwError $ InvalidRequest $ "SOS entityType is not NonRide. Current entityType: " <> show sos.entityType

  let updatedSos =
        sos{DSos.entityType = Just DSos.Ride,
            DSos.rideId = Just newRideId,
            DSos.sosState = Just DSos.SosActive
           }

  CQSos.withSosWriteLock sos.id $ QSos.updateRideAndState updatedSos.entityType updatedSos.rideId updatedSos.sosState sos.id
  CQSos.cacheSosIdByRideId newRideId updatedSos

-- | Update ticketId on an existing SOS (e.g. after creating Kapture ticket when converting non-ride SOS to ride).
-- Updates DB and cache when SOS has a rideId.
-- Like the other updates here it writes only its own columns: the secondary
-- ticket id is saved in the background, and writing the whole row could undo it.
updateSosTicketId ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  DSos.Sos ->
  Maybe Text ->
  m ()
updateSosTicketId sos mbTicketId = do
  let updatedSos = sos {DSos.ticketId = mbTicketId}
  CQSos.withSosWriteLock sos.id $ QSos.updateTicketId mbTicketId sos.id
  whenJust sos.rideId $ \rid -> CQSos.cacheSosIdByRideId rid updatedSos

-- | Create a new SOS record
createSos ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  DSos.Sos ->
  m (Id DSos.Sos)
createSos sos = do
  logDebug $ "createSos: before QSos.create, sosId=" <> sos.id.getId <> ", personId=" <> sos.personId.getId <> ", rideId=" <> maybe "nothing" (.getId) sos.rideId
  QSos.create sos
  logDebug $ "createSos: after QSos.create, sosId=" <> sos.id.getId
  return sos.id

-- | Update SOS status
updateSosStatus ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  DSos.SosStatus ->
  Id DSos.Sos ->
  m ()
updateSosStatus status sosId = CQSos.withSosWriteLock sosId $ QSos.updateStatus status sosId

-- | Update SOS state
updateSosState ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  Maybe DSos.SosState ->
  Id DSos.Sos ->
  m ()
updateSosState sosState sosId = CQSos.withSosWriteLock sosId $ QSos.updateState sosState sosId

-- | Update SOS media files
updateSosMediaFiles ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  [Id DMF.MediaFile] ->
  Id DSos.Sos ->
  m ()
updateSosMediaFiles mediaFiles sosId = CQSos.withSosWriteLock sosId $ QSos.updateMediaFiles mediaFiles sosId

-- | Update SOS tracking expiration time
updateSosTrackingExpiresAt ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  Maybe UTCTime ->
  Id DSos.Sos ->
  m ()
updateSosTrackingExpiresAt trackingExpiresAt sosId = CQSos.withSosWriteLock sosId $ QSos.updateTrackingExpiresAt trackingExpiresAt sosId

-- | Find SOS by ID
findSosById ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  Id DSos.Sos ->
  m (Maybe DSos.Sos)
findSosById sosId = QSos.findById sosId

-- | Find SOS by the ticket ID of its primary or its secondary ticket service
findSosByAnyTicketId ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  Text ->
  m (Maybe DSos.Sos)
findSosByAnyTicketId ticketId =
  QSos.findByTicketId (Just ticketId)
    >>= maybe (QSos.findByAdditionalTicketId $ Just ticketId) (pure . Just)

-- | Find SOS by person ID
findSosByPersonId ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  Id Common.Person ->
  m [DSos.Sos]
findSosByPersonId personId = QSos.findByPersonId personId

-- | Find active SOS for a person (status is Pending).
-- Returns the most recent one by createdAt if multiple exist.
findActiveSosByPersonId ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    CoreMetrics m
  ) =>
  Id Common.Person ->
  m (Maybe DSos.Sos)
findActiveSosByPersonId personId = do
  listToMaybe <$> QSos.findActiveByPersonId (Just 1) Nothing personId [DSos.Pending]

findSosByRideId ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    CoreMetrics m
  ) =>
  Id Common.Ride ->
  m (Maybe DSos.Sos)
findSosByRideId rideId = QSos.findByRideId (Just rideId)

-- | Update mock safety drill status
updateMockSafetyDrillStatus ::
  ( BeamFlow m r,
    CoreMetrics m
  ) =>
  Maybe Bool ->
  Id Common.Person ->
  m ()
updateMockSafetyDrillStatus hasCompletedMockSafetyDrill personId = QSafetySettings.updateMockSafetyDrillStatus hasCompletedMockSafetyDrill personId

-- | What the emergency contacts hear once an SOS is marked safe; each app maps it to its push key.
data SosResolvedNotification = SosResolvedSafe | LiveTrackingStopped

-- | Result type for markSosAsSafe operation
data MarkSosAsSafeResult = MarkSosAsSafeResult
  { updatedSos :: DSos.Sos,
    safetySettings :: DSafetySettings.SafetySettings,
    wasLiveTracking :: Bool,
    shouldStopTracking :: Bool,
    shouldMarkAsResolved :: Bool,
    shouldNotifyContacts :: Bool,
    notificationKey :: SosResolvedNotification,
    isRideBased :: Bool,
    rideId :: Maybe (Id Common.Ride)
  }
  deriving (Generic)

-- | Result type for createRideBasedSos operation
data CreateSosResult = CreateSosResult
  { sosId :: Id DSos.Sos,
    wasReactivated :: Bool,
    sosDetails :: DSos.Sos
  }
  deriving (Generic, Show)

-- | Helper function to check if SOS is ride-based
isRideBasedSos :: Maybe DSos.SosEntityType -> Bool
isRideBasedSos (Just DSos.Ride) = True
isRideBasedSos Nothing = True
isRideBasedSos _ = False

-- | Core logic for marking SOS as safe
-- Handles SOS DB operations, safetySettings DB operations, and Redis caching
markSosAsSafe ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    CoreMetrics m
  ) =>
  Id DSos.Sos ->
  Id Common.Person ->
  Maybe Bool -> -- isEndLiveTracking
  Maybe Bool -> -- isRideEnded
  m MarkSosAsSafeResult
markSosAsSafe sosId personId mbIsEndLiveTracking mbIsRideEnded = do
  -- Fetch SOS details (shared-services DB)
  sosDetails <- B.runInReplica $ QSos.findById sosId >>= fromMaybeM (SosNotFound sosId.getId)
  unless (sosDetails.personId == personId) $
    throwError $ SosNotAuthorized sosId.getId
  -- Validate SOS status
  when (sosDetails.status == DSos.Resolved) $
    throwError $ SosAlreadyResolved sosId.getId

  -- Fetch safetySettings (shared-services DB)
  mbSafetySettings <- QSafetySettings.findByPersonId personId
  safetySettings <- case mbSafetySettings of
    Just ss -> return ss
    Nothing -> throwError $ SosSafetySettingsNotFound personId.getId

  let wasLiveTracking = sosDetails.sosState == Just DSos.LiveTracking
      shouldStopTracking = fromMaybe True mbIsEndLiveTracking
      isRideBased = isRideBasedSos sosDetails.entityType
      shouldMarkAsResolved = isRideBased || (mbIsEndLiveTracking == Just True)
      shouldTransitionToLiveTracking = sosDetails.entityType == Just DSos.NonRide && sosDetails.sosState == Just DSos.SosActive && mbIsEndLiveTracking == Just False

  when (not shouldMarkAsResolved && not shouldTransitionToLiveTracking) $
    throwError $ SosNoActionRequired sosId.getId

  now <- getCurrentTime
  let updatedSosDetails =
        sosDetails
          { DSos.status = if shouldMarkAsResolved then DSos.Resolved else sosDetails.status,
            DSos.sosState = if shouldTransitionToLiveTracking then Just DSos.LiveTracking else sosDetails.sosState,
            DSos.updatedAt = now
          }
  CQSos.withSosWriteLock sosId $ QSos.updateStatusAndState updatedSosDetails.status updatedSosDetails.sosState sosId

  -- Cache SOS by rideId if ride-based and resolved (Redis - shared-services)
  when (isRideBased && shouldMarkAsResolved) $ do
    -- Legacy safety_sos rows may have entityType = Nothing but rideId = Nothing.
    -- Don't fail on caching in that case.
    whenJust updatedSosDetails.rideId $ \rideId ->
      CQSos.cacheSosIdByRideId rideId updatedSosDetails

  -- Determine notification logic
  let shouldNotifyContacts =
        if isRideBased
          then safetySettings.notifySosWithEmergencyContacts && mbIsRideEnded /= Just True
          else True
      notificationKey =
        if isRideBased
          then SosResolvedSafe
          else
            if shouldStopTracking && wasLiveTracking
              then LiveTrackingStopped
              else SosResolvedSafe

  return $
    MarkSosAsSafeResult
      { updatedSos = updatedSosDetails,
        safetySettings = safetySettings,
        wasLiveTracking = wasLiveTracking,
        shouldStopTracking = shouldStopTracking,
        shouldMarkAsResolved = shouldMarkAsResolved,
        shouldNotifyContacts = shouldNotifyContacts,
        notificationKey = notificationKey,
        isRideBased = isRideBased,
        rideId = updatedSosDetails.rideId
      }

-- | Core logic for creating/updating ride-based SOS
-- Handles SOS DB operations and Redis caching
createRideBasedSos ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    CoreMetrics m
  ) =>
  Id Common.Person ->
  Id Common.Ride ->
  Id Common.MerchantOperatingCity ->
  Id Common.Merchant ->
  DSos.SosType ->
  Maybe DSos.Sos ->
  Maybe Text -> -- ticketId
  Maybe Text -> -- externalReferenceId
  m CreateSosResult
createRideBasedSos personId rideId merchantOperatingCityId merchantId flow mbExistingSos ticketId mbExternalReferenceId = do
  -- Reuse active SOS only if it belongs to the same ride; resolve stale ones from other rides
  mbActive <- findActiveSosByPersonId personId
  mbReuse <- case mbActive of
    Just active
      | active.rideId == Just rideId -> pure $ Just active
    Just stale -> do
      void $ updateSosStatus DSos.Resolved stale.id
      whenJust stale.rideId CQSos.clearCache
      pure Nothing
    Nothing -> pure Nothing
  case mbReuse of
    Just active ->
      return $
        CreateSosResult
          { sosId = active.id,
            wasReactivated = True,
            sosDetails = active
          }
    Nothing -> case mbExistingSos of
      Just existingSos -> do
        now <- getCurrentTime
        let updatedSos = existingSos {DSos.status = DSos.Pending, DSos.updatedAt = now}
        CQSos.withSosWriteLock existingSos.id $ QSos.updateStatus DSos.Pending existingSos.id

        -- Cache updated SOS
        CQSos.cacheSosIdByRideId rideId updatedSos

        return $
          CreateSosResult
            { sosId = existingSos.id,
              wasReactivated = True,
              sosDetails = updatedSos
            }
      Nothing -> do
        -- Create new SOS
        now <- getCurrentTime
        pid <- generateGUID
        let eightHoursInSeconds :: Int = 8 * 60 * 60
        let trackingExpiresAt = addUTCTime (fromIntegral eightHoursInSeconds) now
        let newSos =
              DSos.Sos
                { id = pid,
                  personId = personId,
                  status = DSos.Pending,
                  flow = flow,
                  rideId = Just rideId,
                  ticketId = ticketId,
                  additionalTicketId = Nothing,
                  requesterId = Nothing,
                  mediaFiles = [],
                  merchantId = Just merchantId,
                  merchantOperatingCityId = Just merchantOperatingCityId,
                  trackingExpiresAt = Just trackingExpiresAt,
                  entityType = Just DSos.Ride,
                  sosState = Just DSos.SosActive,
                  createdAt = now,
                  updatedAt = now,
                  externalReferenceId = mbExternalReferenceId,
                  externalReferenceStatus = Nothing,
                  externalStatusHistory = Nothing
                }

        logDebug $ "createRideBasedSos: about to createSos, sosId=" <> getId pid <> ", rideId=" <> rideId.getId
        void $ createSos newSos
        logDebug $ "createRideBasedSos: createSos returned, sosId=" <> getId pid

        -- Cache new SOS
        CQSos.cacheSosIdByRideId rideId newSos

        return $
          CreateSosResult
            { sosId = newSos.id,
              wasReactivated = False,
              sosDetails = newSos
            }

-- | Core logic for creating non-ride SOS
-- Handles SOS DB operations
createNonRideSos ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    CoreMetrics m
  ) =>
  Id Common.Person ->
  Maybe (Id Common.Merchant) ->
  Maybe (Id Common.MerchantOperatingCity) ->
  Maybe UTCTime -> -- trackingExpiresAt
  Maybe Text -> -- externalReferenceId
  DSos.SosType ->
  DSos.SosState ->
  m DSos.Sos
createNonRideSos personId mbMerchantId mbMerchantOperatingCityId mbTrackingExpiresAt mbExternalReferenceId flow state = do
  -- Only one active SOS per person: reuse existing active if any
  mbActive <- findActiveSosByPersonId personId
  case mbActive of
    Just active ->
      if active.sosState /= Just state
        then do
          now <- getCurrentTime
          let updated = active {DSos.sosState = Just state, DSos.updatedAt = now}
          CQSos.withSosWriteLock active.id $ QSos.updateState (Just state) active.id
          return updated
        else return active
    Nothing -> do
      now <- getCurrentTime
      pid <- generateGUID
      let newSos =
            DSos.Sos
              { id = pid,
                personId = personId,
                status = DSos.Pending,
                flow = flow,
                rideId = Nothing,
                ticketId = Nothing,
                additionalTicketId = Nothing,
                requesterId = Nothing,
                mediaFiles = [],
                merchantId = mbMerchantId,
                merchantOperatingCityId = mbMerchantOperatingCityId,
                trackingExpiresAt = mbTrackingExpiresAt,
                entityType = Just DSos.NonRide,
                sosState = Just state,
                createdAt = now,
                updatedAt = now,
                externalReferenceId = mbExternalReferenceId,
                externalReferenceStatus = Nothing,
                externalStatusHistory = Nothing
              }

      void $ createSos newSos
      return newSos

-- | Update SOS status and handle caching for ride-based SOS
updateSosStatusWithCache ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    CoreMetrics m
  ) =>
  Id DSos.Sos ->
  DSos.SosStatus ->
  Id Common.Person -> -- for validation
  m DSos.Sos
updateSosStatusWithCache sosId status personId = do
  -- Fetch SOS (validate personId)
  sos <- B.runInReplica $ QSos.findById sosId >>= fromMaybeM (InvalidRequest $ "SOS not found: " <> sosId.getId)

  unless (sos.personId == personId) $
    throwError $ InvalidRequest "SOS does not belong to the specified person"

  now <- getCurrentTime
  let updatedSos = sos {DSos.status = status, DSos.updatedAt = now}
  CQSos.withSosWriteLock sosId $ QSos.updateStatus status sosId

  -- If ride-based: cache updated SOS
  when (isRideBasedSos updatedSos.entityType) $
    whenJust updatedSos.rideId $ \rideId ->
      CQSos.cacheSosIdByRideId rideId updatedSos

  return updatedSos

-- | Core logic for starting SOS tracking (non-ride)
-- Handles SOS DB operations
startSosTracking ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    CoreMetrics m
  ) =>
  Maybe (Id DSos.Sos) ->
  Id Common.Person ->
  Maybe (Id Common.Merchant) ->
  Maybe (Id Common.MerchantOperatingCity) ->
  UTCTime -> -- trackingExpiresAt
  Maybe Text -> -- externalReferenceId
  DSos.SosType ->
  m (Id DSos.Sos)
startSosTracking mbSosId personId mbMerchantId mbMerchantOperatingCityId trackingExpiresAt mbExternalReferenceId flow = do
  case mbSosId of
    Just sosId -> do
      -- Update existing SOS tracking expiration
      sos <- QSos.findById sosId >>= fromMaybeM (InvalidRequest $ "SOS not found: " <> sosId.getId)
      unless (sos.personId == personId) $
        throwError $ InvalidRequest "SOS does not belong to the specified person"
      void $ updateSosTrackingExpiresAt (Just trackingExpiresAt) sosId
      return sosId
    Nothing -> do
      -- Create new SOS for tracking
      newSos <- createNonRideSos personId mbMerchantId mbMerchantOperatingCityId (Just trackingExpiresAt) mbExternalReferenceId flow DSos.LiveTracking
      return newSos.id

-- | Update SOS state and tracking expiration
-- Handles SOS DB operations and validation
updateSosStateWithTracking ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    CoreMetrics m
  ) =>
  DSos.Sos ->
  Id Common.Person ->
  DSos.SosState ->
  Maybe UTCTime -> -- mbTrackingExpiresAt
  Maybe Text -> -- mbTicketId
  m DSos.Sos
updateSosStateWithTracking sos personId newState mbTrackingExpiresAt mbTicketId = do
  -- Validate personId, entityType, and status

  unless (sos.personId == personId) $
    throwError $ InvalidRequest "SOS does not belong to the specified person"

  unless (sos.entityType == Just DSos.NonRide) $
    throwError $ InvalidRequest "This function is only for non-ride SOS"

  unless (sos.status == DSos.Pending) $
    throwError $ InvalidRequest "Can only update state for pending SOS"

  now <- getCurrentTime
  let updatedSos =
        sos{DSos.sosState = Just newState,
            DSos.trackingExpiresAt = mbTrackingExpiresAt <|> sos.trackingExpiresAt,
            DSos.ticketId = mbTicketId <|> sos.ticketId,
            DSos.updatedAt = now
           }
  CQSos.withSosWriteLock sos.id $ QSos.updateTracking updatedSos.sosState updatedSos.trackingExpiresAt updatedSos.ticketId sos.id

  return updatedSos

-- | Update SOS state with automatic expiry calculation based on state transition
-- Handles SOS DB operations, validation, and expiry time calculation
updateSosStateWithAutoExpiry ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    CoreMetrics m,
    MonadTime m
  ) =>
  Id Common.Person ->
  DSos.Sos ->
  DSos.SosState ->
  Maybe Text -> -- mbTicketId
  m DSos.Sos
updateSosStateWithAutoExpiry personId sosData newState mbTicketId = do
  -- Calculate expiry time based on state transition
  let oldState = sosData.sosState
  mbExpiryTime <- case (oldState, newState) of
    (Just DSos.LiveTracking, DSos.SosActive) -> do
      -- When transitioning from LiveTracking to SosActive, extend expiry by 8 hours
      now <- getCurrentTime
      let eightHoursInSeconds :: Int = 8 * 60 * 60
      pure $ Just $ addUTCTime (fromIntegral eightHoursInSeconds) now
    _ ->
      -- For other transitions, don't set expiry (use existing or None)
      pure Nothing

  -- Call the base function with calculated expiry and ticketId
  updateSosStateWithTracking sosData personId newState mbExpiryTime mbTicketId
