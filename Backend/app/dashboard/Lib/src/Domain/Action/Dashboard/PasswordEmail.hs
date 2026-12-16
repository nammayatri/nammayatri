{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The Control Centre password emails (force reset, forgot-password link, password changed).
-- They are sent by the app that owns the person's merchant (driver app for an X_PARTNER merchant,
-- rider app otherwise), which holds the email setup; this module decides where each one is routed
-- and sends it best effort.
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
import qualified Tools.InternalClient as InternalClient

-- | Where to send one password email: the person's own merchant short id (which also says which
-- app sends it, see 'sendPasswordEmail'), the city whose template and sender apply, and the
-- still-encrypted address.
data PasswordEmailTarget = PasswordEmailTarget
  { personId :: Id DP.Person,
    email :: EncryptedHashedField 'AsEncrypted Text,
    merchantShortId :: Text,
    city :: City.City
  }

-- | The merchant is the person's own; the city is their access row for that merchant, else the
-- merchant's default city (both apps fall back to the default city too when the city is not
-- theirs). People without a merchant or an email get no email. DB work is a fixed number of
-- queries per 500 people.
buildPasswordEmailTargets :: BeamFlow m r => [DP.Person] -> m [PasswordEmailTarget]
buildPasswordEmailTargets people = do
  let merchantIds = nubOrd $ mapMaybe (.merchantId) people
  merchants <- catMaybes <$> mapM QMerchant.findById merchantIds
  accesses <- concat <$> mapM QAccess.findAllMerchantAccessByPersonIds (chunksOf 500 $ (.id) <$> people)
  let merchantById = HM.fromList [(m.id, m) | m <- merchants]
      accessCity = HM.fromList [((a.personId, a.merchantId), a.operatingCity) | a <- accesses]
      toTarget p = do
        merchantId <- p.merchantId
        merchant <- HM.lookup merchantId merchantById
        encEmail <- p.email
        pure
          PasswordEmailTarget
            { personId = p.id,
              email = encEmail,
              merchantShortId = getShortId merchant.shortId,
              city = fromMaybe merchant.defaultOperatingCity $ HM.lookup (p.id, merchantId) accessCity
            }
  pure $ mapMaybe toTarget people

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
    -- Route by the merchant's own short id, as the 2FA OTP emails and SMS do
    -- (Domain.Action.Dashboard.Registration, EmailVerification): `X_PARTNER` is the driver-app's
    -- short id, `X` is the rider-app's, so the id we forward is always one the target knows.
    let callSendPasswordResetEmail =
          if "_PARTNER" `T.isSuffixOf` target.merchantShortId
            then InternalClient.callBPPInternalSendPasswordResetEmail
            else InternalClient.callBAPInternalSendPasswordResetEmail
    callSendPasswordResetEmail
      target.merchantShortId
      target.city
      InternalClient.SendPasswordResetEmailReq {email, kind = Just kind, resetLink}
  case result of
    Right _ -> pure ()
    Left _ -> logError $ show kind <> " password email request failed for person " <> target.personId.getId
