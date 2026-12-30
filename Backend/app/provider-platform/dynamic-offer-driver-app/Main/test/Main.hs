module Main (main) where

import qualified AcUpgradeTests
import qualified CampaignAutoAssignHoursTests
import qualified ClientFeaturesTests
import qualified CollectPaymentTests
import qualified EmergencyContactAddedTests
import qualified FinanceAccountConfigRulesTests
import qualified GstBreakdownTests
import qualified MgMetricsTimeWindowTests
import qualified NavigationIssueTests
import qualified NavigationRouteChecksTests
import qualified NavigationTilesTests
import qualified OnlineHoursTests
import qualified RideEditChargeTests
import qualified ServedTiersLockTests
import qualified StopChangeTests
import Test.Tasty (defaultMain, testGroup)
import qualified UniqueFieldsTests
import qualified WalletHelpTests
import qualified WalletLedgerGroupingTests
import qualified WalletLineStatusTests
import qualified WalletScheduledAutopayLineTests
import Prelude

main :: IO ()
main = defaultMain $ testGroup "driver-app" [NavigationIssueTests.tests, NavigationRouteChecksTests.tests, NavigationTilesTests.tests, RideEditChargeTests.tests, ServedTiersLockTests.tests, ClientFeaturesTests.tests, StopChangeTests.tests, MgMetricsTimeWindowTests.tests, CollectPaymentTests.tests, UniqueFieldsTests.tests, GstBreakdownTests.tests, WalletLedgerGroupingTests.tests, OnlineHoursTests.tests, FinanceAccountConfigRulesTests.tests, EmergencyContactAddedTests.tests, CampaignAutoAssignHoursTests.tests, AcUpgradeTests.tests, WalletLineStatusTests.tests, WalletScheduledAutopayLineTests.tests, WalletHelpTests.tests]
