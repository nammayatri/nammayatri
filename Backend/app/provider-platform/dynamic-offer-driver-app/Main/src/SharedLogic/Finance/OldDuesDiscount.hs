-- | The old-dues discount campaign of a city (transporterConfig.oldDuesDiscount): until validTill, an unpaid
--   subscription fee whose ride day is before duesBefore is taken at discountPercentage% off, its platform fee
--   and its GST alike. Cancellation penalties and wallet top-ups are never discounted. The discount is written
--   onto the fee itself, once, before it is collected or shown ('SharedLogic.Finance.ApplyOldDuesDiscount'), so
--   every path that collects or shows a due (payment link, Autopay, the wallet migration, the dues screen) works
--   from the discounted amounts, and driver_fee.old_dues_discount_amount records what was taken off.
module SharedLogic.Finance.OldDuesDiscount
  ( activeOldDuesDiscount,
    oldDuesDiscountFor,
    discountedAmount,
    discountedFeeAmounts,
    oldDuesDiscountErrors,
  )
where

import qualified Domain.Types.DriverFee as DDF
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney, roundHighPrecMoney, toHighPrecMoney)

-- | The city's campaign if it is still running at @now@ (not past validTill) and takes something off.
activeOldDuesDiscount :: Maybe DTC.OldDuesDiscount -> UTCTime -> Maybe DTC.OldDuesDiscount
activeOldDuesDiscount mbDiscount now = do
  discount <- mbDiscount
  guard $ discount.discountPercentage > 0 && maybe True (now <=) discount.validTill
  pure discount

-- | The percentage off a due gets at @now@, if the campaign is running and the due's ride day (@feeEndTime@,
--   the end of its fee window) is before duesBefore.
oldDuesDiscountFor :: Maybe DTC.OldDuesDiscount -> UTCTime -> UTCTime -> Maybe Double
oldDuesDiscountFor mbDiscount now feeEndTime = do
  discount <- activeOldDuesDiscount mbDiscount now
  guard $ feeEndTime <= discount.duesBefore
  pure discount.discountPercentage

-- | An amount with @mbDiscountPercentage@ off, to the paisa; unchanged when there is no discount.
discountedAmount :: Maybe Double -> HighPrecMoney -> HighPrecMoney
discountedAmount mbDiscountPercentage amount = case mbDiscountPercentage of
  Nothing -> amount
  -- The multiplier in exact arithmetic: in Double, 1 - 90 / 100 lands just under 0.1 and a half-paisa rounds down.
  Just percentage -> roundHighPrecMoney @HighPrecMoney 2 (amount * toHighPrecMoney (1 - toRational percentage / 100))

-- | A fee's platform fee, cgst, sgst and govt charges with @mbDiscountPercentage@ off ('discountedAmount').
discountedFeeAmounts :: Maybe Double -> DDF.DriverFee -> (HighPrecMoney, HighPrecMoney, HighPrecMoney, HighPrecMoney)
discountedFeeAmounts mbDiscountPercentage fee =
  (scale fee.platformFee.fee, scale fee.platformFee.cgst, scale fee.platformFee.sgst, scale fee.govtCharges)
  where
    scale = discountedAmount mbDiscountPercentage

-- | What is wrong with a city's old-dues discount campaign, checked when it is changed.
oldDuesDiscountErrors :: Maybe DTC.OldDuesDiscount -> [Text]
oldDuesDiscountErrors = \case
  Nothing -> []
  Just discount ->
    -- Under 100: a full waiver would leave a due of zero that no payment path can collect or clear.
    ["oldDuesDiscount.discountPercentage must be more than 0 and less than 100" | discount.discountPercentage <= 0 || discount.discountPercentage >= 100]
      <> ["oldDuesDiscount.validTill can't be before duesBefore" | maybe False (< discount.duesBefore) discount.validTill]
