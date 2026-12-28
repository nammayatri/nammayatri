module Domain.Action.UI.SharedCabInternal
  ( getSharedCabRidePassengers,
  )
where

import qualified API.Types.UI.SharedCabInternal as API
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.SharedRoute.Passengers as Passengers
import Tools.Error

checkToken :: Maybe Text -> Environment.Flow ()
checkToken mbToken = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == mbToken) $
    throwError $ AuthBlocked "Invalid BPP internal api key"

-- | The seats of a shared-route run, for the driver platform's ride screen and its verbs on them: every rider booking
-- on the run's ride (SharedLogic.SharedRoute.Passengers), with where each one boards and alights (the stop codes of
-- their pickup and drop), where they stand and their fare. Cancelled seats are off the list.
getSharedCabRidePassengers :: Text -> Maybe Text -> Environment.Flow [API.SharedRunPassenger]
getSharedCabRidePassengers rideId mbToken = do
  checkToken mbToken
  Passengers.runPassengers (Id rideId)
