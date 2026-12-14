module SharedLogic.InternalAuth
  ( checkInternalKey,
    checkLtsKey,
    isValidKey,
    isValidLtsKey,
    isValidInternalAuthKey,
    requireInternalKey,
  )
where

import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Utils.Common

checkInternalKey ::
  (MonadFlow m, HasFlowEnv m r '["enforcingInternalAuth" ::: Bool]) =>
  Text ->
  [Text] ->
  Maybe Text ->
  m ()
checkInternalKey route acceptedKeys mbKey =
  unless (maybe False (`elem` acceptedKeys) mbKey) $
    rejectInvalidKey route

checkLtsKey ::
  (MonadFlow m, HasFlowEnv m r '["enforcingInternalAuth" ::: Bool, "locationTrackingServiceKey" ::: Text, "locationTrackingServiceOldKeys" ::: [Text]]) =>
  Text ->
  Maybe Text ->
  m ()
checkLtsKey route mbKey = do
  valid <- isValidLtsKey route mbKey
  unless valid $ rejectInvalidKey route

isValidLtsKey ::
  (MonadFlow m, HasFlowEnv m r '["locationTrackingServiceKey" ::: Text, "locationTrackingServiceOldKeys" ::: [Text]]) =>
  Text ->
  Maybe Text ->
  m Bool
isValidLtsKey route mbKey = do
  currentKey <- asks (.locationTrackingServiceKey)
  oldKeys <- asks (.locationTrackingServiceOldKeys)
  isValidKey route currentKey oldKeys mbKey

-- | Keys /internal/auth accepts: location-tracking-service's, and the voice assistant service's
-- when one is configured (it checks the app's login token the same way).
isValidInternalAuthKey ::
  (MonadFlow m, HasFlowEnv m r '["locationTrackingServiceKey" ::: Text, "locationTrackingServiceOldKeys" ::: [Text], "voiceAssistantServiceKey" ::: Maybe Text]) =>
  Maybe Text ->
  m Bool
isValidInternalAuthKey mbKey = do
  voiceAssistantKey <- asks (.voiceAssistantServiceKey)
  if isJust mbKey && mbKey == voiceAssistantKey
    then pure True
    else isValidLtsKey "internalAuth" mbKey

isValidKey :: (MonadFlow m) => Text -> Text -> [Text] -> Maybe Text -> m Bool
isValidKey route currentKey oldKeys mbKey =
  case mbKey of
    Just key
      | key == currentKey -> pure True
      | key `elem` oldKeys -> do
        logError $ "InternalAuth: old key used on " <> route
        pure True
    _ -> pure False

rejectInvalidKey ::
  (MonadFlow m, HasFlowEnv m r '["enforcingInternalAuth" ::: Bool]) =>
  Text ->
  m ()
rejectInvalidKey route = do
  enforcing <- asks (.enforcingInternalAuth)
  if enforcing
    then throwError $ AuthBlocked "Invalid internal api key"
    else logWarning $ "InternalAuth: missing or invalid key on " <> route

requireInternalKey :: (MonadFlow m) => [Text] -> Maybe Text -> m ()
requireInternalKey acceptedKeys mbKey =
  unless (maybe False (`elem` acceptedKeys) mbKey) $
    throwError $ AuthBlocked "Invalid internal api key"
