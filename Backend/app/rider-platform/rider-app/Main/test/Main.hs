{-# LANGUAGE PackageImports #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

import App
import qualified Data.Text as T
import "rider-app" Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude
import EulerHS.Runtime (withFlowRuntime)
import qualified FRFS.DirectQR as DirectQR
import qualified FRFSSellerSigningKeyTests
import Kernel.Beam.Types (KafkaConn (..))
import Kernel.Exit
import Kernel.Tools.Metrics.CoreMetrics.Types
import Kernel.Types.Flow
import Kernel.Utils.App
import Kernel.Utils.Common
import Kernel.Utils.Dhall
import Kernel.Utils.FlowLogging
import OpenMeter.TransitionsSpec (openMeterTransitionsTests)
import qualified PartnerOfferEnrollmentConfigTests
import qualified SharedCabAllocationTests
import qualified SharedCabBoardingTests
import qualified SharedCabCallTests
import qualified SharedCabCheckInTests
import qualified SharedCabCheckedInStatusTests
import qualified SharedCabConfigTests
import qualified SharedCabDegradedSweepTests
import qualified SharedCabDegradedTests
import qualified SharedCabDemandTests
import qualified SharedCabDriverActionTests
import qualified SharedCabExpiryTests
import qualified SharedCabLegStateTests
import qualified SharedCabLockTests
import qualified SharedCabNoShowTests
import qualified SharedCabNotifyTests
import qualified SharedCabRefundPolicyTests
import qualified SharedCabRefundRetryTests
import qualified SharedCabSeatTests
import qualified SharedCabSessionTests
import qualified SharedCabStopProgressTests
import qualified SharedCabWalkUpTests
import System.Environment (lookupEnv)
import System.Environment as Env (setEnv)
import Test.Tasty (defaultMain, testGroup)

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
  defaultMain $ testGroup "rider-app" [FRFSSellerSigningKeyTests.tests, SharedCabSessionTests.tests, SharedCabLegStateTests.tests, SharedCabNotifyTests.tests, SharedCabDemandTests.tests, SharedCabConfigTests.tests, SharedCabAllocationTests.tests, SharedCabDriverActionTests.tests, SharedCabExpiryTests.tests, SharedCabStopProgressTests.tests, SharedCabCheckInTests.tests, SharedCabBoardingTests.tests, SharedCabDegradedTests.tests, SharedCabNoShowTests.tests, SharedCabDegradedSweepTests.tests, SharedCabRefundPolicyTests.tests, SharedCabCheckedInStatusTests.tests, SharedCabRefundRetryTests.tests, SharedCabSeatTests.tests, SharedCabLockTests.tests, SharedCabWalkUpTests.tests, SharedCabCallTests.tests, openMeterTransitionsTests, PartnerOfferEnrollmentConfigTests.tests]
