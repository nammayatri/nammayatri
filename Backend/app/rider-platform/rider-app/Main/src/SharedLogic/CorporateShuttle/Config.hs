-- | The city's corporate shuttle config (rider_config.corporateShuttleConfig): the ride card's timings and the seats on
-- one shuttle. There are no defaults in code: a city without it, or with it set wrong, gets a clear error.
module SharedLogic.CorporateShuttle.Config
  ( getShuttleConfig,
    findShuttleConfig,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as DRC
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
