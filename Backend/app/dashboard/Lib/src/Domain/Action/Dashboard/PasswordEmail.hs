{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The Control Centre password emails (force reset, forgot-password link, password changed).
-- They are sent by the driver app, which owns the email setup; this module decides where each
-- one is routed and sends it best effort.
module Domain.Action.Dashboard.PasswordEmail
  ( PasswordEmailTarget (..),
    buildPasswordEmailTargets,
    sendPasswordEmail,
  )
where

import Data.Containers.ListUtils (nubOrd)
import qualified Data.HashMap.Strict as HM
import Data.List.Extra (chunksOf)
import qualified Data.Text as T
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantAccess as DAccess
import qualified Domain.Types.MerchantPair as DMerchantPair
import qualified Domain.Types.Person as DP
import qualified Domain.Types.ServerName as DTServer
import Kernel.External.Encryption (EncKind (..), EncryptedHashedField, decrypt)
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import qualified Kernel.Types.Beckn.City as City
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.BeamFlow
import qualified Storage.Queries.Merchant as QMerchant
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.MerchantPair as QMerchantPair
import qualified Tools.InternalClient as InternalClient

-- | Where to send one password email: the driver-app (X_PARTNER) short id and city whose template
-- and sender apply, and the still-encrypted address.
data PasswordEmailTarget = PasswordEmailTarget
  { personId :: Id DP.Person,
    email :: EncryptedHashedField 'AsEncrypted Text,
    bppMerchantShortId :: Text,
    city :: City.City
  }

-- | The merchant is the person's own; the city is their access row for that merchant, else the
-- merchant's default city (the driver app falls back to the default city too when the access city
-- is rider-side only). People without a merchant or an email get no email. DB work is a fixed
-- number of queries per 500 people.
buildPasswordEmailTargets :: BeamFlow m r => [DP.Person] -> m [PasswordEmailTarget]
buildPasswordEmailTargets people = do
  let merchantIds = nubOrd $ mapMaybe (.merchantId) people
  merchants <- catMaybes <$> mapM QMerchant.findById merchantIds
  bppShortIds <- forM merchants $ \m -> (m.id,) <$> driverAppShortId m
  accesses <- concat <$> mapM QAccess.findAllMerchantAccessByPersonIds (chunksOf 500 $ (.id) <$> people)
  let merchantById = HM.fromList [(m.id, m) | m <- merchants]
      bppShortIdById = HM.fromList bppShortIds
      accessCity = HM.fromList [((a.personId, a.merchantId), a.operatingCity) | a <- accesses]
      toTarget p = do
        merchantId <- p.merchantId
        merchant <- HM.lookup merchantId merchantById
        encEmail <- p.email
        bppMerchantShortId <- HM.lookup merchantId bppShortIdById
        pure
          PasswordEmailTarget
            { personId = p.id,
              email = encEmail,
              bppMerchantShortId,
              city = fromMaybe merchant.defaultOperatingCity $ HM.lookup (p.id, merchantId) accessCity
            }
  pure $ mapMaybe toTarget people

-- | The driver-app merchant whose templates and sender apply: the merchant's merchant_pair partner
-- when there is one, otherwise the X -> X_PARTNER naming convention (driver-app merchants are X_PARTNER).
driverAppShortId :: BeamFlow m r => DMerchant.Merchant -> m Text
driverAppShortId merchant = do
  mbPair <- QMerchantPair.findByMerchantId merchant.id
  mbBppMerchant <- maybe (pure Nothing) QMerchant.findById (mbPair >>= (.bppMerchantId))
  let shortId = getShortId merchant.shortId
      byConvention = if "_PARTNER" `T.isSuffixOf` shortId then shortId else shortId <> "_PARTNER"
  pure $ maybe byConvention (getShortId . (.shortId)) mbBppMerchant

-- | Best effort, like sendWelcomeEmail: a failure is logged by person id only (never the address,
-- the link or the error text, since client errors can echo the request) and never affects the
-- action that triggered the email.
sendPasswordEmail ::
  ( BeamFlow m r,
    EncFlow m r,
    CoreMetrics m,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl]
  ) =>
  InternalClient.PasswordEmailKind ->
  Maybe Text ->
  PasswordEmailTarget ->
  m ()
sendPasswordEmail kind resetLink target = do
  result <- try @_ @SomeException $ do
    email <- decrypt target.email
    InternalClient.callBPPInternalSendPasswordResetEmail
      target.bppMerchantShortId
      target.city
      InternalClient.SendPasswordResetEmailReq {email, kind = Just kind, resetLink}
  case result of
    Right _ -> pure ()
    Left _ -> logError $ show kind <> " password email request failed for person " <> target.personId.getId
