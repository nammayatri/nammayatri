{-# LANGUAGE OverloadedStrings #-}

-- | A refund deducted from the driver lowers their net earnings by what the wallet loses: every wallet leg
--   it posts is a counted reference, and it counts only once the refund is settled.
module WalletRefundTests (tests) where

import Data.Time (UTCTime (..), fromGregorian)
import Domain.Action.Internal.RefundLedger
import Kernel.Prelude
import Kernel.Types.Common (Currency (..), HighPrecMoney)
import Kernel.Types.Id (Id (..))
import Lib.Finance (AccountRole (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import SharedLogic.Finance.Wallet (isUnsettledRefund, walletRefundRefs)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "wallet refunds"
    [ testCase "full VAT fare refund: fare, VAT and discount go back, commission returns" $
        countedDriverNet True [ride 18 2.52 1] @?= -18.13,
      testCase "half VAT fare refund takes half of each part" $
        countedDriverNet True [ride 9 1.26 0.5] @?= -9.065,
      testCase "in a GST market the tax is not the driver's to return" $
        countedDriverNet False [ride 18 2.52 1] @?= -15.61,
      testCase "toll, parking and cancellation fee refunds count too" $
        countedDriverNet True [part TOLL 4 0.4, part PARKING 2 0.2, part CANCELLATION_FEE 5 1.2] @?= -11.87,
      testCase "a refund the platform bears leaves the driver's earnings alone" $
        sum (map driverAmount (legsOf False True [ride 18 2.52 1])) @?= 0,
      testCase "the earnings saved at ride end come down by what the wallet loses" $
        driverNetDeduction (legsOf True True [ride 18 2.52 1]) @?= 18.13,
      testCase "a refund counts only once it is settled" $
        map (isUnsettledRefund . entry "RideFareRefundVAT") [LE.PENDING, LE.VOIDED, LE.SETTLED] @?= [True, True, False],
      testCase "a pending leg of anything else is not a refund" $
        isUnsettledRefund (entry "BaseRide" LE.PENDING) @?= False
    ]
  where
    ride = refunded RIDE_FARE
    part kind fare tax = refunded kind fare tax 1
    refunded kind fareAmount taxAmount refundShare = RefundLedgerComponent {component = kind, fareAmount, taxAmount, refundShare}

-- | What the driver's net earnings lose, from the legs whose reference the earnings count.
countedDriverNet :: Bool -> [RefundLedgerComponent] -> HighPrecMoney
countedDriverNet isVat comps = sum [driverAmount leg | leg@(_, _, _, ref) <- legsOf True isVat comps, ref `elem` walletRefundRefs]

driverAmount :: (AccountRole, AccountRole, HighPrecMoney, Text) -> HighPrecMoney
driverAmount (from, to, amount, _) = (if to == OwnerLiability then amount else 0) - (if from == OwnerLiability then amount else 0)

-- | The legs of a refund on a ride with commission 2.70 + 0.69 VAT, a platform-funded discount of 1.00 and a
--   cancellation fee of 5.00 + 1.20 VAT that carried a commission of 0.93, VAT 0.18 included.
legsOf :: Bool -> Bool -> [RefundLedgerComponent] -> [(AccountRole, AccountRole, HighPrecMoney, Text)]
legsOf deductFromDriver isVat comps =
  refundLegs deductFromDriver (2.7, 0.69) (0.93, 0.18) isVat RefundTotals {discountSubsidy = 1, cancellationCredit = (5, 1.2)} $
    RefundLedgerReq
      { refundRequestId = "refund-request-1",
        refundsAmount = sum (map (\c -> c.fareAmount + c.taxAmount) comps),
        deductFromDriver = Just deductFromDriver,
        refundRequestStatus = APPROVED,
        refundComponents = Just comps
      }

entry :: Text -> LE.EntryStatus -> LE.LedgerEntry
entry referenceType status =
  LE.LedgerEntry
    { amount = 2.52,
      concernedIndividualId = Nothing,
      createdAt = now,
      createdBy = Nothing,
      createdById = Nothing,
      currency = EUR,
      entityReferenceId = Just "refund-request-1",
      entityReferenceType = Just LE.RefundRequest,
      entryType = LE.LiabilitySettled,
      fromAccountId = Id "driver-wallet",
      fromEndingBalance = Nothing,
      fromStartingBalance = Nothing,
      id = Id "entry-1",
      isOnline = Nothing,
      merchantId = "merchant-1",
      merchantOperatingCityId = "city-1",
      metadataV2 = Nothing,
      reconciliationStatus = Nothing,
      referenceId = "booking-1",
      referenceType,
      reversalOf = Nothing,
      reversedBy = Nothing,
      settledAt = Nothing,
      settlementId = Nothing,
      settlementStatus = Nothing,
      settlementTimestamp = Nothing,
      status,
      timestamp = now,
      toAccountId = Id "buyer",
      toEndingBalance = Nothing,
      toStartingBalance = Nothing,
      updatedBy = Nothing,
      updatedById = Nothing,
      voidReason = Nothing,
      updatedAt = now
    }
  where
    now = UTCTime (fromGregorian 2026 12 28) 0
