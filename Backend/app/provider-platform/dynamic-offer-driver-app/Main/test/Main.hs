module Main (main) where

import qualified ClientFeaturesTests
import qualified CollectPaymentTests
import qualified EmergencyContactAddedTests
import qualified FinanceAccountConfigRulesTests
import qualified GstBreakdownTests
import qualified LtsExpectedEndTests
import qualified MgMetricsTimeWindowTests
import qualified NavigationRouteChecksTests
import qualified NavigationTilesTests
import qualified OnlineHoursTests
import qualified RideEditChargeTests
import qualified StopChangeTests
import Test.Tasty (defaultMain, testGroup)
import qualified UniqueFieldsTests
import qualified WalletLedgerGroupingTests
import Prelude

main :: IO ()
main = defaultMain $ testGroup "driver-app" [NavigationRouteChecksTests.tests, NavigationTilesTests.tests, RideEditChargeTests.tests, ClientFeaturesTests.tests, StopChangeTests.tests, MgMetricsTimeWindowTests.tests, CollectPaymentTests.tests, UniqueFieldsTests.tests, GstBreakdownTests.tests, WalletLedgerGroupingTests.tests, OnlineHoursTests.tests, FinanceAccountConfigRulesTests.tests, EmergencyContactAddedTests.tests, LtsExpectedEndTests.tests]
