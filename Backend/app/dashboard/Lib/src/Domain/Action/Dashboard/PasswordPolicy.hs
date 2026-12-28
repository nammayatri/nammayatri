{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.PasswordPolicy
  ( getMerchantPasswordPolicy,
    upsertMerchantPasswordPolicy,
  )
where

import qualified Domain.Types.Capability as DC
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.PasswordPolicy as DPP
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.BeamFlow
import qualified Storage.CachedQueries.Merchant as CQMerchant
import qualified Storage.Queries.AccessAudit as QAudit
import qualified Storage.Queries.Merchant as QMerchant
import Tools.Auth.Dashboard (TokenInfo (..))
import Tools.Error

getMerchantPasswordPolicy :: BeamFlow m r => TokenInfo -> Id DMerchant.Merchant -> m (Maybe DPP.PasswordPolicy)
getMerchantPasswordPolicy _tokenInfo merchantId = do
  merchant <- QMerchant.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  pure merchant.passwordPolicy

upsertMerchantPasswordPolicy :: BeamFlow m r => TokenInfo -> Id DMerchant.Merchant -> DPP.PasswordPolicy -> m APISuccess
upsertMerchantPasswordPolicy tokenInfo merchantId policy = do
  void $ QMerchant.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  whenJust (listToMaybe (passwordPolicyErrors policy)) $ \err -> throwError (InvalidRequest err)
  QMerchant.updatePasswordPolicy merchantId (Just policy)
  CQMerchant.clearPasswordPolicyCache merchantId
  audit tokenInfo "MERCHANT_SET_PASSWORD_POLICY" merchantId.getId
  pure Success

passwordPolicyErrors :: DPP.PasswordPolicy -> [Text]
passwordPolicyErrors policy = mapMaybe ruleErr policy.rules <> expiryErr
  where
    ruleErr (DPP.MinLength n) | n <= 0 = Just "MinLength must be positive."
    ruleErr (DPP.NoReuseOfLast n) | n <= 0 = Just "NoReuseOfLast must be positive."
    ruleErr (DPP.NotSequential n) | n < 2 = Just "NotSequential must be at least 2."
    ruleErr _ = Nothing
    expiryErr = case policy.expiryDays of
      Just d | d <= 0 -> ["expiryDays must be positive."]
      _ -> []

audit :: BeamFlow m r => TokenInfo -> Text -> Text -> m ()
audit tokenInfo action targetId = do
  now <- getCurrentTime
  auditId <- generateGUID
  QAudit.create $
    DC.AccessAudit
      { id = auditId,
        actorId = Just tokenInfo.personId,
        action = action,
        targetType = "merchant",
        targetId = Just targetId,
        beforeValue = Nothing,
        afterValue = Nothing,
        reason = Nothing,
        createdAt = now
      }
