{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Utils
  ( getStaticCustomerId,
    hasPhoneBasedStaticCustomerId,
    generateTwillioCallerIdentity,
    getPureStaticCustomerId,
    getPersonUdf1,
  )
where

import qualified Data.ByteString.Lazy as BSL
import Data.Char (isAlphaNum, isAscii)
import Data.Digest.Pure.MD5 (md5)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Time as Time
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RiderConfig as Fields
import EulerHS.Prelude
import Kernel.Storage.Esqueleto.Config
import qualified Kernel.Types.Id as Fields
import qualified Kernel.Types.Version as Version
import Kernel.Utils.Common
import qualified Kernel.Utils.UUID as UUID
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))

-- | udf1 (user defined field 1) sent in the Juspay session/createOrder request.
-- Resolves to the customer's device id based on the client OS:
--   iOS     -> person.deviceId
--   Android -> person.androidId
-- Special characters are stripped (e.g. "BE93...4C3D$IOS" -> "BE93...4C3DIOS")
-- since easebuzz gateway rejects them in udf fields.
-- Returns Nothing when the device/OS is unknown or nothing remains after cleaning.
getPersonUdf1 :: Applicative m => DP.Person -> m (Maybe Text)
getPersonUdf1 person =
  pure $
    mfilter (not . T.null) . fmap (T.filter isAsciiAlphaNum) $ case person.clientDevice of
      Just device -> case device.deviceType of
        Version.IOS -> person.deviceId
        Version.ANDROID -> person.androidId
      Nothing -> Nothing
  where
    isAsciiAlphaNum c = isAscii c && isAlphaNum c

-- | Pure version of static customer ID generation.
-- Generates the ID deterministically from phone and merchantId without any config lookups.
getPureStaticCustomerId :: DP.Person -> Text -> Text
getPureStaticCustomerId person phone =
  let key = phone <> ":" <> person.merchantId.getId
   in UUID.generateStaticUUID key

-- | Whether the person's static customer ID comes from their phone number rather than
-- their person ID: only for people created after the city's threshold day.
hasPhoneBasedStaticCustomerId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DP.Person -> m Bool
hasPhoneBasedStaticCustomerId person = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
  let mbThreshold = mbRiderConfig >>= (.staticCustomerIdThresholdDay)
  pure $ maybe False (Time.utctDay person.createdAt >) mbThreshold

getStaticCustomerId :: (MonadFlow m, EsqDBReplicaFlow m r, EsqDBFlow m r, CacheFlow m r) => DP.Person -> Text -> m Text
getStaticCustomerId person phone = do
  isPhoneBased <- hasPhoneBasedStaticCustomerId person
  pure $ if isPhoneBased then getPureStaticCustomerId person phone else perbson.id.getId

-- | Twilio identity for a person's in-app calls: MD5 of the person id, as 32 lowercase hex characters.
generateTwillioCallerIdentity :: Fields.Id DP.Person -> Text
generateTwillioCallerIdentity personId = T.pack (show (md5 (BSL.fromStrict (TE.encodeUtf8 personId.getId))))
