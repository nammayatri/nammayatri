{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Pure GST-splitting helpers kept in their own module so both SharedLogic.DriverFee
--   and SharedLogic.Finance.Prepaid can import them without pulling in the heavy
--   Storage.Queries.* graph that creates module cycles.
module SharedLogic.Finance.Tax
  ( calculatePlatformFeeAttr,
    calculatePlatformIgst,
  )
where

import Domain.Types.Plan (Plan (..))
import Domain.Types.TransporterConfig (GstBreakup (..))
import qualified Domain.Types.TransporterConfig as TC
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney (..), roundHighPrecMoney)

-- | Split a GST-inclusive amount into (platform fee, cgst, sgst). The GST parts are rounded to paise and
--   the fee is the rest, so the parts are what the fee row stores (numeric(30,2)) and still add up to the
--   amount exactly (rounding each part on its own made a ₹9 fee 7.63 + 0.69 + 0.69 = 9.01).
calculatePlatformFeeAttr :: HighPrecMoney -> Plan -> (HighPrecMoney, HighPrecMoney, HighPrecMoney)
calculatePlatformFeeAttr totalFee plan = do
  let platformFee = totalFee / HighPrecMoney (toRational $ 1 + plan.cgstPercentage + plan.sgstPercentage)
      paise = roundHighPrecMoney @HighPrecMoney 2
      cgst = paise $ HighPrecMoney (toRational plan.cgstPercentage) * platformFee
      sgst = paise $ HighPrecMoney (toRational plan.sgstPercentage) * platformFee
  (totalFee - cgst - sgst, cgst, sgst)

-- | Compute the IGST portion of a GST-inclusive fee, using the IGST percentage
--   from the supplied 'GstBreakup'. Mirrors 'calculatePlatformFeeAttr' for the
--   inter-state single-tax case. Returns 0 when 'igstPercentage' is unset.
calculatePlatformIgst :: HighPrecMoney -> TC.GstBreakup -> HighPrecMoney
calculatePlatformIgst totalFee gstBreakup =
  let igstPct = fromMaybe 0 gstBreakup.igstPercentage
      platformFee = totalFee / HighPrecMoney (toRational $ 1 + igstPct)
   in HighPrecMoney (toRational igstPct) * platformFee
