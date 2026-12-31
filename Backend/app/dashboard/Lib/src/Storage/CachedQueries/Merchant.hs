{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.CachedQueries.Merchant
  ( getPasswordPolicy,
    clearPasswordPolicyCache,
  )
where

import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.PasswordPolicy as DPP
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.CacheFlow (configsExpTime)
import Kernel.Types.Common (getSeconds)
import Kernel.Types.Id
import Storage.Beam.BeamFlow
import qualified Storage.Queries.Merchant as QMerchant

getPasswordPolicy :: BeamFlow m r => Id DM.Merchant -> m (Maybe DPP.PasswordPolicy)
getPasswordPolicy merchantId =
  Hedis.safeGet (makeKey merchantId) >>= \case
    Just policy -> pure policy
    Nothing -> do
      policy <- (>>= (.passwordPolicy)) <$> QMerchant.findById merchantId
      cachePasswordPolicy merchantId policy
      pure policy

cachePasswordPolicy :: BeamFlow m r => Id DM.Merchant -> Maybe DPP.PasswordPolicy -> m ()
cachePasswordPolicy merchantId policy = do
  cacheConfig <- asks (.cacheConfig)
  Hedis.setExp (makeKey merchantId) policy (getSeconds (configsExpTime cacheConfig))

clearPasswordPolicyCache :: BeamFlow m r => Id DM.Merchant -> m ()
clearPasswordPolicyCache = Hedis.del . makeKey

makeKey :: Id DM.Merchant -> Text
makeKey merchantId = "dsh:merchant:passwordPolicy:" <> merchantId.getId
