module Main (main) where

import BulkPayoutTests (bulkPayoutTests)
import Kernel.Prelude
import OfferCountersTests (offerCountersTests)
import OfferFrequencyTests (offerFrequencyTests)
import OfferMinAppVersionTests (offerMinAppVersionTests)
import PayoutAlertTests (payoutAlertTests)
import PayoutItemsTests (payoutItemsTests)
import PayoutRejectionTests (payoutRejectionTests)
import Test.Tasty

main :: IO ()
main = defaultMain $ testGroup "Tests" [testGroup "Unit tests" [offerFrequencyTests, offerCountersTests, offerMinAppVersionTests, bulkPayoutTests, payoutItemsTests, payoutRejectionTests, payoutAlertTests]]
