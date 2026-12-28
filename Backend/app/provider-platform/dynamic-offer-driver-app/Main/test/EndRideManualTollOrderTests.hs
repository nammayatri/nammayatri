{-# LANGUAGE PackageImports #-}
{-# OPTIONS_GHC -Wno-missing-fields #-}

-- | End ride must refuse a driver-declared manual toll before it tells the location service the ride is over:
-- that call takes the ride's GPS points, and a refusal after it left the retry nothing to bill (#17870).
--
-- The handler runs here with no database, Redis or location service. The records and the environment carry only
-- the fields end ride reads up to the refusal (hence -Wno-missing-fields), so if the refusal is moved after
-- anything that needs the rest, the handler fails on a missing field instead of the expected error.
module EndRideManualTollOrderTests (tests) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified "dynamic-offer-driver-app" Domain.Action.UI.Ride.EndRide as EndRide
import qualified "beckn-spec" Domain.Types as DTC
import qualified "dynamic-offer-driver-app" Domain.Types.Booking as SRB
import qualified "dynamic-offer-driver-app" Domain.Types.Person as DP
import qualified "dynamic-offer-driver-app" Domain.Types.Ride as DRide
import qualified "dynamic-offer-driver-app" Domain.Types.TransporterConfig as DTConf
import "dynamic-offer-driver-app" Environment (AppEnv (..), Flow)
import qualified EulerHS.Runtime as R
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Flow (runFlowR)
import Kernel.Types.Id
import Kernel.Types.Logging (LogLevel (..), LoggerConfig (..))
import Kernel.Utils.IOLogging (prepareLoggerEnv)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import "dynamic-offer-driver-app" Tools.Error (ManualTollChargeError (..))

tests :: TestTree
tests =
  testGroup
    "End ride: a refused manual toll leaves the ride untouched"
    [ testCase "declared toll above the limit -> refused, location service never told the ride ended" $ do
        calls <- newCalls
        result <- runEndRide calls (Just 500)
        case result of
          Left err
            | fromException err == Just (ManualTollChargeAboveLimit maxAmount) -> pure ()
            | otherwise -> assertFailure $ "end ride did not refuse the declared toll before its other steps, it failed with: " <> show err
          Right _ -> assertFailure "end ride went through with a declared toll above the limit"
        readIORef calls.locationServiceRideEnd >>= (@?= 0)
        readIORef calls.finalDistanceCalculation >>= (@?= 0)
    ]

maxAmount :: HighPrecMoney
maxAmount = 200

-- | How many times end ride reached each step that uses up the ride's GPS points.
data Calls = Calls
  { locationServiceRideEnd :: IORef Int,
    finalDistanceCalculation :: IORef Int
  }

newCalls :: IO Calls
newCalls = Calls <$> newIORef 0 <*> newIORef 0

runEndRide :: Calls -> Maybe HighPrecMoney -> IO (Either SomeException EndRide.EndRideResp)
runEndRide calls manualTollCharge = do
  loggerEnv <- prepareLoggerEnv LoggerConfig {level = ERROR, logToFile = False, logFilePath = "", logToConsole = False, logRawSql = False, prettyPrinting = False} Nothing
  let env = AppEnv {loggerEnv, requestId = Nothing, sessionId = Nothing, shouldLogRequestId = False}
      req = EndRide.DriverReq EndRide.DriverEndRideReq {endRideOtp = Nothing, point = LatLong 12.9352 77.6245, requestor = driver, uiDistanceCalculationWithAccuracy = Nothing, uiDistanceCalculationWithoutAccuracy = Nothing, odometer = Nothing, driverGpsTurnedOff = Nothing, manualTollCharge, noShowBookingIds = Nothing}
  try . R.withFlowRuntime Nothing $ \flowRt -> runFlowR flowRt env (EndRide.endRideHandler (stubHandle calls) ride.id req)

stubHandle :: Calls -> EndRide.ServiceHandle Flow
stubHandle calls =
  EndRide.ServiceHandle
    { findRideById = \_ -> pure (Just ride),
      findBookingById = \_ -> pure (Just booking),
      uiDistanceCalculation = \_ _ _ -> pure (),
      findConfig = pure (Just transporterConfig),
      locationServiceRideEnd = \_ _ _ _ _ _ -> liftIO (modifyIORef' calls.locationServiceRideEnd (+ 1)) >> error "the location service was told the ride ended",
      finalDistanceCalculation = \_ _ _ _ _ _ _ _ _ _ _ _ _ _ -> liftIO (modifyIORef' calls.finalDistanceCalculation (+ 1))
    }

driver :: DP.Person
driver = DP.Person {id = "driver-1", role = DP.DRIVER}

ride :: DRide.Ride
ride = DRide.Ride {id = "ride-1", driverId = cast driver.id, bookingId = booking.id, status = DRide.INPROGRESS, endOtp = Nothing, driverGpsTurnedOff = Nothing}

booking :: SRB.Booking
booking = SRB.Booking {id = "booking-1", transactionId = "txn-1", tripCategory = DTC.OneWay DTC.OneWayOnDemandDynamicOffer, vehicleServiceTier = DTC.SEDAN}

-- | Manual toll charge on for one-way trips, up to 'maxAmount'.
transporterConfig :: DTConf.TransporterConfig
transporterConfig =
  DTConf.TransporterConfig
    { manualTollChargeConfig = Just DTConf.ManualTollChargeConfig {tripCategories = Just ["OneWay"], maxAmountWithoutEstimate = maxAmount, approvalTimeoutSeconds = Nothing, maxApprovalAttempts = Nothing}
    }
