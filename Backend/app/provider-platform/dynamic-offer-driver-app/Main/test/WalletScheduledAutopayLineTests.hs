{-# LANGUAGE OverloadedStrings #-}

-- | A scheduled AutoPay recharge has no ledger entry until it is charged, so the wallet history shows
--   it from its driver fee: a waiting credit of the recharge amount, dated when it was scheduled, with
--   the time it will be charged once its notice has gone out.
module WalletScheduledAutopayLineTests (tests) where

import qualified API.Types.UI.DriverWallet as DriverWallet
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Domain.Action.UI.DriverWallet (scheduledAutopayLine)
import qualified Domain.Types.DriverFee as DDF
import qualified Domain.Types.Plan as DPlan
import Domain.Types.TranslationKey (textAsReceived, translatedTextToText)
import qualified Domain.Types.VehicleCategory as DVC
import Kernel.Prelude
import Kernel.Types.Common (Currency (INR))
import Kernel.Types.Id (Id (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "wallet scheduled AutoPay line"
    [ testCase "it is a waiting credit of the recharge amount, named as given" $ do
        let line = scheduledAutopayLine (textAsReceived "AutoPay") recharge Nothing
        (translatedTextToText line.itemName, line.itemReference, line.itemValue, line.isCredit, line.status, line.displayStatus)
          @?= ("AutoPay", "WalletAutopayRecharge", 350, True, LE.PENDING, DriverWallet.WAITING),
      testCase "its line is its driver fee, and it is dated when it was scheduled" $ do
        let line = scheduledAutopayLine (textAsReceived "AutoPay") recharge Nothing
        (line.lineRef, line.date) @?= ("fee-1", scheduledOn),
      testCase "its payment is an AutoPay that has only started, with the time it will be charged" $ do
        let chargeAt = addUTCTime (24 * 3600) scheduledOn
            payment = (scheduledAutopayLine (textAsReceived "AutoPay") recharge (Just chargeAt)).payment
        fmap (\p -> (p.kind, p.stage, p.referenceId, p.initiatedAt, p.scheduledAt, p.completedAt)) payment
          @?= Just (DriverWallet.AUTOPAY, DriverWallet.INITIATED, "fee-1", Just scheduledOn, Just chargeAt, Nothing),
      testCase "before its notice goes out it has no charge time" $
        ((.scheduledAt) =<< (scheduledAutopayLine (textAsReceived "AutoPay") recharge Nothing).payment) @?= Nothing,
      testCase "it has no second line, ride or payment order" $ do
        let line = scheduledAutopayLine (textAsReceived "AutoPay") recharge Nothing
        (isNothing line.subtitle, line.rideId, line.rideShortId, isNothing line.paymentOrder) @?= (True, Nothing, Nothing, True)
    ]

scheduledOn :: UTCTime
scheduledOn = UTCTime (fromGregorian 2026 12 30) 0

-- | A ₹350 recharge, as 'ensureAutopayRecharge' schedules it.
recharge :: DDF.DriverFee
recharge =
  DDF.DriverFee
    { addedToFeeId = Nothing,
      amountPaidByCoin = Nothing,
      autopayPaymentStage = Nothing,
      badDebtDeclarationDate = Nothing,
      badDebtRecoveryDate = Nothing,
      billNumber = Nothing,
      cancellationPenaltyAmount = Nothing,
      collectedAt = Nothing,
      collectedAtVendorId = Nothing,
      collectedBy = Nothing,
      createdAt = scheduledOn,
      currency = INR,
      dailyBaseAmount = Nothing,
      dailyBaseCount = 0,
      driverId = Id "driver-1",
      endTime = scheduledOn,
      feeType = DDF.WALLET_TOPUP,
      feeWithoutDiscount = Nothing,
      fleetOwnerId = Nothing,
      govtCharges = 0,
      hasSibling = Nothing,
      id = Id "fee-1",
      merchantId = Id "merchant-1",
      merchantOperatingCityId = Id "city-1",
      notificationRetryCount = 0,
      numRides = 0,
      offerId = Nothing,
      overlaySent = False,
      payBy = addUTCTime (2 * 24 * 3600) scheduledOn,
      perRideBaseAmount = Nothing,
      planId = Nothing,
      planMode = Nothing,
      planOfferTitle = Nothing,
      platformFee = DDF.PlatformFee {fee = 350, cgst = 0, sgst = 0, currency = INR},
      refundEntityId = Nothing,
      refundedAmount = Nothing,
      refundedAt = Nothing,
      refundedBy = Nothing,
      schedulerTryCount = 0,
      serviceName = DPlan.YATRI_SUBSCRIPTION,
      siblingFeeId = Nothing,
      specialZoneAmount = 0,
      specialZoneRideCharges = Nothing,
      specialZoneRideCount = 0,
      splitOfDriverFeeId = Nothing,
      stageUpdatedAt = Nothing,
      startTime = scheduledOn,
      status = DDF.PAYMENT_PENDING,
      totalEarnings = 0,
      updatedAt = scheduledOn,
      validDays = Nothing,
      vehicleCategory = DVC.CAR,
      vehicleNumber = Nothing
    }
