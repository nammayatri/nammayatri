module Main (main) where

import qualified ClientFeaturesTests
import qualified NavigationGuidePointsTests
import qualified NavigationTilesTests
import qualified RideEditChargeTests
import qualified SharedCabProxyTests
import qualified StopChangeTests
import Test.Tasty (defaultMain, testGroup)
import Prelude

main :: IO ()
main = defaultMain $ testGroup "driver-app" [SharedCabProxyTests.tests, NavigationGuidePointsTests.tests, NavigationTilesTests.tests, RideEditChargeTests.tests, ClientFeaturesTests.tests, StopChangeTests.tests]
