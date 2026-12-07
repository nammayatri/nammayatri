{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Internal.SendPasswordResetEmail
  ( sendPasswordResetEmail,
    SendPasswordResetEmailReq (..),
    PasswordEmailKind (..),
  )
where

import qualified Control.Exception as E
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantMessage as DMM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as Fields
import qualified Email.Flow as Email
import qualified Email.Types as EmailT
import Environment
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (..))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantMessage as CQMM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import "lib-dashboard" Tools.InternalClient (PasswordEmailKind (..), SendPasswordResetEmailReq (..))
import "lib-dashboard" Tools.PasswordEmailContent (defaultBody, defaultSubject, renderTemplate)

messageKey :: PasswordEmailKind -> DMM.MessageKey
messageKey = \case
  FORCE_RESET -> DMM.DASHBOARD_FORCE_PASSWORD_RESET_EMAIL
  FORGOT_PASSWORD -> DMM.DASHBOARD_FORGOT_PASSWORD_EMAIL
  PASSWORD_CHANGED -> DMM.DASHBOARD_PASSWORD_CHANGED_EMAIL

-- | Sends one of the Control Centre password emails for a rider-app merchant (the dashboard sends
-- X_PARTNER merchants to the driver app's copy of this endpoint, every other merchant here):
--
-- * text: the operating city's merchant message row for the kind when there is one (@message@ =
--   body), otherwise the shared defaults ("Tools.PasswordEmailContent"); the subject is always the
--   default, as rider message rows have no title;
-- * From: the city's email OTP sender (@riderConfig.emailOtpConfig.fromEmail@), the address the
--   2FA OTP emails already use.
--
-- The rider app keeps no support address, so the emails name "your administrator" instead. Only a
-- city with no sender is skipped (logged, not an error).
sendPasswordResetEmail ::
  Maybe Text ->
  Text ->
  Context.City ->
  SendPasswordResetEmailReq ->
  Flow APISuccess
sendPasswordResetEmail apiKey merchantShortIdText city req = do
  dashboardToken <- asks (.dashboardToken)
  unless (Just dashboardToken == apiKey) $
    throwError (AuthBlocked "Invalid Rider App dashboard token")
  let kind = fromMaybe FORCE_RESET req.kind
  when (kind == FORGOT_PASSWORD && isNothing req.resetLink) $
    throwError (InvalidRequest "resetLink is required for a forgot password email")
  merchant <- findMerchantByShortId (ShortId merchantShortIdText)
  -- The city only picks the template and sender, so a city the merchant does not operate in
  -- falls back to its default city rather than dropping the email.
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id city >>= \case
      Just moc -> pure moc
      Nothing -> do
        logInfo $ "City " <> show city <> " not found for merchant " <> merchantShortIdText <> "; using its default city for the " <> show kind <> " password email"
        CQMOC.findByMerchantIdAndCity merchant.id merchant.defaultCity
          >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show merchant.defaultCity)
  mbTemplate <- CQMM.findByMerchantOperatingCityIdAndMessageKey merchantOpCity.id (messageKey kind) Nothing
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
  case (.fromEmail) <$> (mbRiderConfig >>= (.emailOtpConfig)) of
    Nothing -> do
      logWarning $ "Skipping " <> show kind <> " password email for merchantOperatingCityId " <> merchantOpCity.id.getId <> ": no emailOtpConfig"
      pure Success
    Just fromEmail -> do
      let subject = defaultSubject kind
          body = renderTemplate req Nothing $ maybe (defaultBody kind Nothing) (.message) mbTemplate
      emailServiceConfig <- asks (.emailServiceConfig)
      result <- liftIO $ E.try @E.SomeException $ Email.sendPlainEmail emailServiceConfig fromEmail [req.email] subject body EmailT.Text
      case result of
        Left _ -> do
          logError $ "Failed to send " <> show kind <> " password email for merchantOperatingCityId " <> merchantOpCity.id.getId
          throwError $ InternalError "Failed to send password email"
        Right _ -> pure Success
