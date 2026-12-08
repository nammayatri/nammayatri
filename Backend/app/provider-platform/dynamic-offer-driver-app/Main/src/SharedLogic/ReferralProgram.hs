{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | One place that says, for each referral program, whether it is on and whether it pays.
--
--   * D2C (driver refers a customer): on when 'customerReferralEnabled' is not False;
--     paid by 'd2dPayoutType'.
--   * D2D (driver refers a driver): on when 'DRIVER' is in 'allowedReferralEntities';
--     paid by 'd2dPayoutType'.
--   * Operator (operator refers a driver): on when 'OPERATOR' is in 'allowedReferralEntities'.
--
--   'isPayoutEnabled' stays the master switch for both payouts.
module SharedLogic.ReferralProgram
  ( isPaidPayoutType,
    d2cRewardAmount,
    rewardAndPayoutStatus,
    isCustomerReferralEnabled,
    ReferralProgramConfig (..),
    ReferralProgramEntry (..),
    OperatorReferralEntry (..),
    mkReferralProgramConfig,
  )
where

import qualified Domain.Types.DailyStats as DDS
import qualified Domain.Types.PayoutConfig as DPC
import qualified Domain.Types.Person as SP
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)

isPaidPayoutType :: DPC.D2DPayoutTypeEnum -> Bool
isPaidPayoutType = (/= DPC.NO_PAYOUT)

-- | What a driver earns for one activated customer referral: 0 when D2C payouts are off.
d2cRewardAmount :: DPC.PayoutConfig -> HighPrecMoney
d2cRewardAmount cfg
  | cfg.isPayoutEnabled && isPaidPayoutType cfg.d2dPayoutType = cfg.referralRewardAmountPerRide
  | otherwise = 0

-- | The amount to add to the driver's earnings and the payout status of the day, for a payout type.
rewardAndPayoutStatus :: DPC.D2DPayoutTypeEnum -> HighPrecMoney -> (HighPrecMoney, DDS.PayoutStatus)
rewardAndPayoutStatus payoutType amount = case payoutType of
  DPC.NO_PAYOUT -> (0, DDS.Success)
  DPC.DIRECT_PAYOUT -> (amount, DDS.Verifying)
  DPC.WALLET -> (amount, DDS.Success)

isCustomerReferralEnabled :: DTC.TransporterConfig -> Bool
isCustomerReferralEnabled tc = fromMaybe True tc.customerReferralEnabled

-- | What the driver app shows for each referral program.
data ReferralProgramConfig = ReferralProgramConfig
  { d2c :: ReferralProgramEntry,
    d2d :: ReferralProgramEntry,
    operator :: OperatorReferralEntry
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON, ToSchema)

data ReferralProgramEntry = ReferralProgramEntry
  { enabled :: Bool,
    payout :: Bool,
    rewardAmount :: Maybe HighPrecMoney
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON, ToSchema)

newtype OperatorReferralEntry = OperatorReferralEntry
  { enabled :: Bool
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON, ToSchema)

-- | The payout config is the driver's vehicle category's row; without one nothing is paid.
mkReferralProgramConfig :: DTC.TransporterConfig -> Maybe DPC.PayoutConfig -> ReferralProgramConfig
mkReferralProgramConfig tc mbPayoutConfig =
  ReferralProgramConfig
    { d2c =
        let enabled = isCustomerReferralEnabled tc
         in ReferralProgramEntry
              { enabled,
                payout = enabled && maybe False (\cfg -> d2cRewardAmount cfg > 0) mbPayoutConfig,
                rewardAmount = (.referralRewardAmountPerRide) <$> mbPayoutConfig
              },
      d2d =
        let enabled = SP.DRIVER `elem` tc.allowedReferralEntities
         in ReferralProgramEntry
              { enabled,
                payout = enabled && maybe False isD2dPaid mbPayoutConfig,
                rewardAmount = mbPayoutConfig >>= (.referralRewardAmountPerRideForD2DPayout)
              },
      operator = OperatorReferralEntry {enabled = SP.OPERATOR `elem` tc.allowedReferralEntities}
    }
  where
    isD2dPaid cfg =
      cfg.isPayoutEnabled
        && isPaidPayoutType cfg.d2dPayoutType
        && maybe False (> 0) cfg.referralRewardAmountPerRideForD2DPayout
