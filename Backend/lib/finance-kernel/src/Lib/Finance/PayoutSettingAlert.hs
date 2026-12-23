-- | Counts reads of a payout setting that is missing or switched off, so an alert that says
--   "payouts stopped in this city" can also name the likely reason.
--
--   The count goes to the shared @generic_counter@ as
--   @payout_setting|<source>|<missing or switched_off>|<merchantOperatingCityId>|<scope>@.
--   Many cities have no payouts on purpose, and app screens read the same settings, so this count
--   must never raise an alert alone.
module Lib.Finance.PayoutSettingAlert
  ( SettingState (..),
    settingState,
    reportPayoutSetting,
  )
where

import qualified Data.Text as T
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics, incrementGenericMetrics)

data SettingState = SettingMissing | SettingSwitchedOff
  deriving (Show, Eq)

-- | From the enabled flag of each matching row. Nothing when at least one row is enabled.
settingState :: [Bool] -> Maybe SettingState
settingState enabledFlags
  | null enabledFlags = Just SettingMissing
  | or enabledFlags = Nothing
  | otherwise = Just SettingSwitchedOff

reportPayoutSetting ::
  (Applicative m, CoreMetrics m) =>
  Text -> -- the table the setting lives in
  Text -> -- merchantOperatingCityId
  Text -> -- who or what the setting is for
  [Bool] -> -- the enabled flag of each matching row
  m ()
reportPayoutSetting source cityId scope enabledFlags =
  whenJust (settingState enabledFlags) $ \state ->
    incrementGenericMetrics $ T.intercalate "|" ["payout_setting", source, stateText state, cityId, scope]
  where
    stateText = \case
      SettingMissing -> "missing"
      SettingSwitchedOff -> "switched_off"
