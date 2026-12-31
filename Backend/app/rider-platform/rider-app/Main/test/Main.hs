{-# LANGUAGE PackageImports #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

import App
import qualified CollectedFarePayableTests
import qualified CorporateShuttleLocalTimeTests
import qualified CorporateShuttleTripRulesTests
import qualified Data.Text as T
import qualified DisplayTagTests
import "rider-app" Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude
import EulerHS.Runtime (withFlowRuntime)
import qualified FRFS.DirectQR as DirectQR
import qualified FRFSSellerSigningKeyTests
import qualified FavouriteBusTierTests
import Kernel.Beam.Types (KafkaConn (..))
import Kernel.Exit
import Kernel.Tools.Metrics.CoreMetrics.Types
import Kernel.Types.Flow
import Kernel.Utils.App
import Kernel.Utils.Common
import Kernel.Utils.Dhall
import Kernel.Utils.FlowLogging
import OpenMeter.TransitionsSpec (openMeterTransitionsTests)
import qualified ParkingDutyTests
import qualified ParkingPushTests
import qualified PartnerOfferEnrollmentConfigTests
import qualified PickupEtaNotificationTests
import qualified RiderPaymentTests
import qualified SpecialRideTests
import qualified SupportRefundPolicyTests
import System.Environment (lookupEnv)
import System.Environment as Env (setEnv)
import Test.Tasty (defaultMain, testGroup)
import qualified TimeWindowBookingTests

main :: IO ()
main = do
  -- setEnv "RIDER_APP_CONFIG_PATH" "../../../../dhall-configs/dev/rider-app.dhall"
  -- appCfg <- readDhallConfigDefault "rider-app"
  -- hostname <- (T.pack <$>) <$> lookupEnv "POD_NAME"
  -- let loggerRt = getEulerLoggerRuntime hostname $ appCfg.loggerConfig
  -- appEnv <- try (buildAppEnv appCfg) >>= handleLeftIO @SomeException exitBuildingAppEnvFailure "Couldn't build AppEnv: "

  -- withFlowRuntime (Just loggerRt) $ \flowRt -> do
  --   runFlowR flowRt appEnv $ do
  --     logInfo "Starting Direct QR tests..."
  --     DirectQR.tests flowRt appEnv
  --     logInfo "Finished Direct QR tests"

  -- -- Let the Logs be flushed
  -- threadDelaySec (Seconds 10)
  defaultMain $ testGroup "rider-app" [CorporateShuttleLocalTimeTests.tests, CorporateShuttleTripRulesTests.tests, FRFSSellerSigningKeyTests.tests, TimeWindowBookingTests.tests, CollectedFarePayableTests.tests, openMeterTransitionsTests, PartnerOfferEnrollmentConfigTests.tests, RiderPaymentTests.tests, SpecialRideTests.tests, SupportRefundPolicyTests.tests, PickupEtaNotificationTests.tests, FavouriteBusTierTests.tests, DisplayTagTests.tests, ParkingDutyTests.tests, ParkingPushTests.tests]
