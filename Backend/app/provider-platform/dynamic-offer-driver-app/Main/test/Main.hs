module Main (main) where

import qualified NavigationGuidePointsTests
import qualified NavigationTilesTests
import qualified SharedCabProxyTests
import qualified StopChangeTests
import Test.Tasty (defaultMain, testGroup)
import Prelude

main :: IO ()
main = defaultMain $ testGroup "driver-app" [SharedCabProxyTests.tests, NavigationGuidePointsTests.tests, NavigationTilesTests.tests, StopChangeTests.tests]
