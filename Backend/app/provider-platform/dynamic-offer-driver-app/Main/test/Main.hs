module Main (main) where

import qualified ClientFeaturesTests
import qualified CollectPaymentTests
import qualified FareProductSnapshotTests
import qualified MgMetricsTimeWindowTests
import qualified NavigationRouteChecksTests
import qualified NavigationTilesTests
import qualified RideEditChargeTests
import qualified StopChangeTests
import Test.Tasty (defaultMain, testGroup)
import qualified UniqueFieldsTests
import Prelude

main :: IO ()
main = defaultMain $ testGroup "driver-app" [NavigationRouteChecksTests.tests, NavigationTilesTests.tests, RideEditChargeTests.tests, ClientFeaturesTests.tests, StopChangeTests.tests, MgMetricsTimeWindowTests.tests, CollectPaymentTests.tests, UniqueFieldsTests.tests, FareProductSnapshotTests.tests]
