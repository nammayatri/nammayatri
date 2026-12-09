-- | The city's corporate shuttle config (rider_config.corporateShuttleConfig): the ride card's timings and the seats on
-- one shuttle. There are no defaults in code: a city without it, or with it set wrong, gets a clear error.
module SharedLogic.CorporateShuttle.Config
  ( getShuttleConfig,
    findShuttleConfig,
    allowsAnyLocation,
    isPlannable,
    cityTimeDiff,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ShuttleInterest as DShuttleInterest
import qualified Environment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.CorporateShuttle.TripRules as Rules
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import Tools.Error (GenericError (InvalidRequest))

getShuttleConfig :: Id DMOC.MerchantOperatingCity -> Environment.Flow DRC.CorporateShuttleConfig
getShuttleConfig cityId =
  findShuttleConfig cityId
    >>= fromMaybeM (InvalidRequest "The corporate shuttle is not configured for this city: set rider_config.corporate_shuttle_config")

-- | Nothing for a city without the corporate shuttle (e.g. the home screen banner, asked in every city); a config set
-- wrong is still an error.
findShuttleConfig :: Id DMOC.MerchantOperatingCity -> Environment.Flow (Maybe DRC.CorporateShuttleConfig)
findShuttleConfig cityId = do
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  forM (riderConfig >>= (.corporateShuttleConfig)) $ \cfg -> case Rules.configProblems cfg of
    [] -> pure cfg
    problems -> throwError (InvalidRequest ("rider_config.corporate_shuttle_config: " <> T.intercalate "; " problems))

-- | The company's stop mode, set by ops: True: its employees pick any location; False: one of its GIMS stops. A company
-- without its own mode follows the city's allowNewStops (no city config: GIMS stops).
allowsAnyLocation :: Maybe DRC.CorporateShuttleConfig -> DPassOrganization.PassOrganization -> Bool
allowsAnyLocation mbCfg company = fromMaybe (maybe False (.allowNewStops) mbCfg) company.shuttleAllowAnyLocation

-- | Whether the planner plans the rider: ops approved their stop request. A form saved before stop requests existed
-- (no status) is planned as before; one waiting for ops or rejected is not.
isPlannable :: DShuttleInterest.ShuttleInterest -> Bool
isPlannable i = case i.stopStatus of
  Nothing -> True
  Just DShuttleInterest.APPROVED -> True
  Just DShuttleInterest.PENDING_APPROVAL -> False
  Just DShuttleInterest.REJECTED -> False

-- | The city's offset from UTC (rider_config.timeDiffFromUtc), which the shuttle's local-time rules run on; IST when the
-- city has no rider config.
cityTimeDiff :: Id DMOC.MerchantOperatingCity -> Environment.Flow Seconds
cityTimeDiff cityId = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  pure $ maybe (Seconds 19800) (\(config :: DRC.RiderConfig) -> config.timeDiffFromUtc) mbRiderConfig
