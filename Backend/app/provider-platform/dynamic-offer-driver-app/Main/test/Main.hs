module Main (main) where

import qualified ClientFeaturesTests
import qualified MgMetricsTimeWindowTests
import qualified NavigationGuidePointsTests
import qualified NavigationTilesTests
import qualified RideEditChargeTests
import qualified SharedRunAssignTests
import qualified StopChangeTests
import Test.Tasty (defaultMain, testGroup)
import Prelude

main :: IO ()
main = defaultMain $ testGroup "driver-app" [NavigationGuidePointsTests.tests, NavigationTilesTests.tests, RideEditChargeTests.tests, ClientFeaturesTests.tests, StopChangeTests.tests, MgMetricsTimeWindowTests.tests, SharedRunAssignTests.tests]
