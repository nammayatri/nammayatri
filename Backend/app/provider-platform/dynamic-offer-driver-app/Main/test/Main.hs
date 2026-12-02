module Main (main) where

import qualified DriverPreferencePolicyTests
import qualified MgMetricsTimeWindowTests
import qualified SharedCabProxyTests
import Test.Tasty (defaultMain, testGroup)
import Prelude

main :: IO ()
main = defaultMain $ testGroup "driver-app" [DriverPreferencePolicyTests.tests, MgMetricsTimeWindowTests.tests, SharedCabProxyTests.tests]
