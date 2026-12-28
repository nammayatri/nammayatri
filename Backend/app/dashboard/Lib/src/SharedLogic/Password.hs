{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Password
  ( validatePassword,
    validateStrongPassword,
    recordPasswordHistory,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.PasswordHistory as DPH
import Domain.Types.PasswordPolicy
import qualified Domain.Types.Person as DP
import Kernel.External.Encryption (DbHash, EncFlow, getDbHash)
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common (generateGUID, getCurrentTime, throwError)
import qualified SharedLogic.CommonPasswords as CommonPasswords
import SharedLogic.PasswordValidation
import Storage.Beam.BeamFlow
import qualified Storage.CachedQueries.Merchant as CQMerchant
import qualified Storage.Queries.PasswordHistory as QPH

defaultPasswordRules :: [PasswordRule]
defaultPasswordRules = [MinLength 10, RequireComplexity]

validateStrongPassword :: (BeamFlow m r, EncFlow m r) => Text -> m ()
validateStrongPassword = validatePassword Nothing Nothing Nothing Nothing Nothing

validatePassword ::
  (BeamFlow m r, EncFlow m r) =>
  Maybe (Id DMerchant.Merchant) ->
  Maybe (Id DP.Person) ->
  Maybe DbHash ->
  Maybe Text ->
  Maybe Text ->
  Text ->
  m ()
validatePassword mbMerchantId mbPersonId mbCurrentHash mbEmail mbName password = do
  rules <- policyRules mbMerchantId
  let ctx =
        PasswordContext
          { emailLocalPart = T.takeWhile (/= '@') <$> mbEmail,
            personName = mbName,
            isCommonPassword = CommonPasswords.isCommonPassword
          }
  whenJust (listToMaybe (passwordRuleErrors ctx rules password)) $ \err ->
    throwError (InvalidRequest err)
  whenJust ((,) <$> mbPersonId <*> findReuseLimit rules) $ \(personId, n) -> do
    candidateHash <- getDbHash password
    recent <- QPH.findRecentByPersonId personId n
    let priorHashes = maybeToList mbCurrentHash <> map (.passwordHash) recent
    when (candidateHash `elem` priorHashes) $
      throwError (InvalidRequest "You cannot reuse one of your recent passwords.")

recordPasswordHistory :: BeamFlow m r => Maybe (Id DMerchant.Merchant) -> Id DP.Person -> DbHash -> m ()
recordPasswordHistory mbMerchantId personId passwordHash = do
  rules <- policyRules mbMerchantId
  whenJust (findReuseLimit rules) $ \_ -> do
    guid <- generateGUID
    now <- getCurrentTime
    QPH.create DPH.PasswordHistory {id = Id guid, personId, passwordHash, createdAt = now}

policyRules :: BeamFlow m r => Maybe (Id DMerchant.Merchant) -> m [PasswordRule]
policyRules mbMerchantId = do
  mbPolicy <- maybe (pure Nothing) CQMerchant.getPasswordPolicy mbMerchantId
  pure $ maybe defaultPasswordRules (.rules) mbPolicy

findReuseLimit :: [PasswordRule] -> Maybe Int
findReuseLimit rules = case [n | NoReuseOfLast n <- rules] of
  [] -> Nothing
  ns -> Just (maximum ns)
