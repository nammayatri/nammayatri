module Main (main) where

import qualified ClientFeaturesTests
import qualified CollectPaymentTests
import qualified EmergencyContactAddedTests
import qualified MgMetricsTimeWindowTests
import qualified NavigationGuidePointsTests
import qualified NavigationTilesTests
import qualified RideEditChargeTests
import qualified StopChangeTests
import Test.Tasty (defaultMain, testGroup)
import qualified UniqueFieldsTests
import Prelude

main :: IO ()
main = defaultMain $ testGroup "driver-app" [NavigationGuidePointsTests.tests, NavigationTilesTests.tests, RideEditChargeTests.tests, ClientFeaturesTests.tests, StopChangeTests.tests, MgMetricsTimeWindowTests.tests, CollectPaymentTests.tests, UniqueFieldsTests.tests, EmergencyContactAddedTests.tests]
