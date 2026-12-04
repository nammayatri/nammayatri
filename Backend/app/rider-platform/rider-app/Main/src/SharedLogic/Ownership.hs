{-# OPTIONS_GHC -Wno-orphans #-}

module SharedLogic.Ownership where

import Data.Char (isSpace, toLower)
import Data.List (dropWhileEnd)
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified EulerHS.Language as L
import Kernel.Beam.Functions (IsOwner (..))
import Kernel.Prelude
import Kernel.Types.Id
import Lib.ConfigPilot.Interface.Getter (OwnershipCheckEnabledKey (..), PersonIdKey (..), ValidatedEntityKey (..))
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | Kill switch: env OWNERSHIP_CHECK_ENABLED=false/0/off/no turns the check off.
-- Unset or any other value keeps it on. Read once at startup.
ownershipCheckGloballyEnabled :: Bool
ownershipCheckGloballyEnabled = unsafePerformIO $ do
  mbVal <- lookupEnv "OWNERSHIP_CHECK_ENABLED"
  pure $ case map toLower . dropWhileEnd isSpace . dropWhile isSpace <$> mbVal of
    Just v | v `elem` ["false", "0", "off", "no"] -> False
    _ -> True
{-# NOINLINE ownershipCheckGloballyEnabled #-}

-- | The check runs only if the global switch is on and this request hasn't opted out.
isOwnershipCheckEnabled :: L.MonadFlow m => m Bool
isOwnershipCheckEnabled
  | not ownershipCheckGloballyEnabled = pure False
  | otherwise = fromMaybe True <$> L.getOptionLocal OwnershipCheckEnabledKey

instance IsOwner DBooking.Booking where
  isOwner booking = do
    checkEnabled <- isOwnershipCheckEnabled
    if not checkEnabled
      then pure True
      else do
        mbCached <- L.getOptionLocal (ValidatedEntityKey booking.id.getId)
        case mbCached of
          Just cached -> pure cached
          Nothing -> do
            mbUserId <- L.getOptionLocal PersonIdKey
            result <- case mbUserId of
              Nothing -> pure True
              Just userId -> pure (booking.riderId.getId == userId)
            L.setOptionLocal (ValidatedEntityKey booking.id.getId) result
            pure result

instance IsOwner DFRFSTicketBooking.FRFSTicketBooking where
  isOwner booking = do
    checkEnabled <- isOwnershipCheckEnabled
    if not checkEnabled
      then pure True
      else do
        mbCached <- L.getOptionLocal (ValidatedEntityKey booking.id.getId)
        case mbCached of
          Just cached -> pure cached
          Nothing -> do
            mbUserId <- L.getOptionLocal PersonIdKey
            result <- case mbUserId of
              Nothing -> pure True
              Just userId -> pure (booking.riderId.getId == userId)
            L.setOptionLocal (ValidatedEntityKey booking.id.getId) result
            pure result
