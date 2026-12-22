-- | Takes the old-dues discount ('SharedLogic.Finance.OldDuesDiscount') off a driver's unpaid fees, on the fees
--   themselves. Kept apart from the pure rules, which the wallet checks import, because it reads and writes fees.
module SharedLogic.Finance.ApplyOldDuesDiscount
  ( applyOldDuesDiscount,
  )
where

import qualified Data.List as DL
import qualified Domain.Types.DriverFee as DDF
import Domain.Types.Plan (ServiceNames (YATRI_SUBSCRIPTION))
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.CacheFlow (CacheFlow)
import Kernel.Types.Common (EsqDBFlow, MonadFlow)
import Kernel.Types.Id
import Kernel.Utils.Common (getCurrentTime, logInfo)
import SharedLogic.Finance.OldDuesDiscount (discountedFeeAmounts, oldDuesDiscountFor)
import qualified Storage.Queries.DriverFee as QDF
import qualified Storage.Queries.Invoice as QINV
import qualified Storage.Queries.VendorFee as QVF

-- | Discount the fees among @fees@ that are old enough and not yet discounted, and return @fees@ as they stand
--   after it (every candidate read back, including one another caller discounted first). Called just before
--   dues are collected or shown. Each fee is discounted under its own lock and re-read inside it, in an order
--   that a retry can finish: the open payment-link orders holding the fee are retired first, then its vendor
--   split shares are taken down, and the fee row is rewritten last, its old_dues_discount_amount being the mark
--   that the whole discount is done. A fee whose discounted total could not be charged (under one unit of the
--   currency) is left as it is, so no due is ever made uncollectable.
applyOldDuesDiscount :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DTC.TransporterConfig -> [DDF.DriverFee] -> m [DDF.DriverFee]
applyOldDuesDiscount transporterConfig fees = do
  now <- getCurrentTime
  let candidates = [fee | fee <- fees, isJust (discountPercentageNow now fee)]
  forM_ candidates $ \candidate ->
    Redis.withWaitAndLockRedis (oldDuesDiscountLockKey candidate.id) 10 100000 $ do
      mbFee <- QDF.findById candidate.id
      whenJust (mbFee >>= \fee -> (fee,) <$> discountPercentageNow now fee) $ \(fee, percentage) -> do
        let amounts@(feeAmount, cgstAmount, sgstAmount, govtChargesAmount) = discountedFeeAmounts (Just percentage) fee
            discountedTotal = feeAmount + cgstAmount + sgstAmount + govtChargesAmount
            discountAmount = feeTotal fee - discountedTotal
        when (discountAmount > 0 && discountedTotal >= 1) $ do
          -- An order made for the full amount must not be paid or reused once the fee is cheaper: the whole
          -- order is retired, with any other fee it holds, and the next payment makes a new one.
          QINV.inactivateActivePaymentLinkOrdersOfFees [fee.id]
          -- The vendor split shares are fixed amounts: taken down by the same percentage, or the platform's
          -- share of the order would absorb the whole discount (and could go negative).
          QVF.adjustVendorFee fee.id (1 - toRational percentage / 100)
          QDF.updateOldDuesDiscount fee.id amounts discountAmount now
          logInfo $ "Old dues discount: fee " <> fee.id.getId <> " of driver " <> fee.driverId.getId <> " taken " <> show percentage <> "% off, " <> show discountAmount <> " off"
  if null candidates
    then pure fees
    else do
      readBack <- QDF.findAllByDriverFeeIds ((.id) <$> candidates)
      pure $ map (\fee -> fromMaybe fee (DL.find ((== fee.id) . (.id)) readBack)) fees
  where
    discountPercentageNow now fee = do
      guard $
        fee.serviceName == YATRI_SUBSCRIPTION
          && fee.status `elem` [DDF.PAYMENT_PENDING, DDF.PAYMENT_OVERDUE]
          && fee.feeType `elem` [DDF.RECURRING_INVOICE, DDF.RECURRING_EXECUTION_INVOICE]
          && isNothing fee.oldDuesDiscountAmount
          -- An Autopay charge whose amount is already notified to the bank is charged as notified: never changed under it.
          && not (fee.feeType == DDF.RECURRING_EXECUTION_INVOICE && fee.autopayPaymentStage `elem` (Just <$> [DDF.NOTIFICATION_ATTEMPTING, DDF.EXECUTION_SCHEDULED, DDF.EXECUTION_ATTEMPTING, DDF.EXECUTION_SUCCESS]))
      oldDuesDiscountFor transporterConfig.oldDuesDiscount now fee.endTime
    feeTotal fee = fee.platformFee.fee + fee.platformFee.cgst + fee.platformFee.sgst + fee.govtCharges

oldDuesDiscountLockKey :: Id DDF.DriverFee -> Text
oldDuesDiscountLockKey feeId = "OldDuesDiscount:Lock:" <> feeId.getId
