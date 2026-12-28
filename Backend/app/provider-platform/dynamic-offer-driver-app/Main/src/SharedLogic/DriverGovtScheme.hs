module SharedLogic.DriverGovtScheme
  ( withDriverGovtSchemeLock,
    withLockedDriver,
  )
where

import qualified Domain.Types.Person as DP
import Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.Queries.Person as QPerson

withDriverGovtSchemeLock :: Id DP.Person -> Flow a -> Flow a
withDriverGovtSchemeLock driverId = Redis.withWaitAndLockRedis ("driver_govt_scheme:" <> driverId.getId) 10 50000

-- The driver is read inside the lock, so a write that waited for a permanent deletion finds no driver.
withLockedDriver :: Id DP.Person -> (DP.Person -> Flow a) -> Flow a
withLockedDriver driverId action =
  withDriverGovtSchemeLock driverId $ do
    driver <- QPerson.findById driverId >>= fromMaybeM (PersonDoesNotExist driverId.getId)
    unless (driver.role == DP.DRIVER) $ throwError (InvalidRequest "Government scheme details can be saved only for drivers")
    action driver
