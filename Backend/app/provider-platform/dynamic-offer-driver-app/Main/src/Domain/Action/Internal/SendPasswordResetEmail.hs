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
    renderTemplate,
  )
where

import qualified Control.Exception as E
import qualified Data.Text as T
import qualified Domain.Types.MerchantMessage as DMM
import qualified Email.Flow as Email
import qualified Email.Types as EmailT
import Environment
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (..))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantMessage as CQMM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Tools.Fields as Fields

-- | Which Control Centre password email to send.
data PasswordEmailKind
  = -- | A super admin forced a password reset (the default, for callers that send no kind).
    FORCE_RESET
  | -- | The user asked for a reset link from the login page; needs @resetLink@.
    FORGOT_PASSWORD
  | -- | The password was just changed through a reset link.
    PASSWORD_CHANGED
  deriving (Show, Eq, Generic, FromJSON, ToJSON, ToSchema)

-- | A Control Centre user to email about their password. @resetLink@ carries a one-time secret:
-- never log it.
data SendPasswordResetEmailReq = SendPasswordResetEmailReq
  { email :: Text,
    kind :: Maybe PasswordEmailKind,
    resetLink :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

messageKey :: PasswordEmailKind -> DMM.MessageKey
messageKey = \case
  FORCE_RESET -> DMM.DASHBOARD_FORCE_PASSWORD_RESET_EMAIL
  FORGOT_PASSWORD -> DMM.DASHBOARD_FORGOT_PASSWORD_EMAIL
  PASSWORD_CHANGED -> DMM.DASHBOARD_PASSWORD_CHANGED_EMAIL

defaultSubject :: PasswordEmailKind -> Text
defaultSubject = \case
  FORCE_RESET -> "Password reset requested"
  FORGOT_PASSWORD -> "Reset your Control Centre password"
  PASSWORD_CHANGED -> "Your Control Centre password was changed"

-- | Used when the operating city has no template row for the kind. The support line is only
-- included when the city has a support address.
defaultBody :: PasswordEmailKind -> Maybe Text -> Text
defaultBody kind mbSupportEmail = T.intercalate "\n\n" $ case kind of
  FORCE_RESET ->
    [ "An administrator requires you to set a new password for your Control Centre account ({#email#}).",
      "You have been signed out. Go to the Control Centre login page and choose Reset password to get a link by email."
    ]
      <> supportLine "If you did not expect this, please contact {#supportEmail#}."
  FORGOT_PASSWORD ->
    [ "We received a request to reset the password for your Control Centre account ({#email#}).",
      "Open this link to set a new password:\n{#link#}",
      "The link works once and expires in 30 minutes. If you did not ask for this, ignore this email: your password stays the same."
    ]
  PASSWORD_CHANGED ->
    [ "The password for your Control Centre account ({#email#}) was just changed, and you were signed out everywhere."
    ]
      <> maybe ["If this was not you, contact your administrator right away."] (const ["If this was not you, contact {#supportEmail#} right away."]) mbSupportEmail
  where
    supportLine l = maybe [] (const [l]) mbSupportEmail

-- | Sends one of the Control Centre password emails (see 'PasswordEmailKind'). Works for every
-- merchant:
--
-- * text: the operating city's merchant message row for the kind when there is one
--   (@title@ = subject, @message@ = body), otherwise the defaults above;
-- * From: the row's @senderEmail@, otherwise the city's email OTP sender
--   (@transporterConfig.emailOtpConfig.fromEmail@), the address the 2FA OTP emails already use;
-- * support address: the first of the city's @supportEmails@, when set.
--
-- Only a city with no sender at all is skipped (logged, not an error).
sendPasswordResetEmail ::
  Maybe Text ->
  Text ->
  Context.City ->
  SendPasswordResetEmailReq ->
  Flow APISuccess
sendPasswordResetEmail apiKey merchantShortIdText city req = do
  dashboardToken <- asks (.dashboardToken)
  unless (Just dashboardToken == apiKey) $
    throwError (AuthBlocked "Invalid BPP dashboard token")
  let kind = fromMaybe FORCE_RESET req.kind
  when (kind == FORGOT_PASSWORD && isNothing req.resetLink) $
    throwError (InvalidRequest "resetLink is required for a forgot password email")
  merchant <- findMerchantByShortId (ShortId merchantShortIdText)
  -- The city only picks the template and sender. A dashboard user's access city may exist only on
  -- the rider side (e.g. Kolkata for NAMMA_YATRI), so fall back to the merchant's default city
  -- rather than dropping the email.
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id city >>= \case
      Just moc -> pure moc
      Nothing -> do
        logInfo $ "City " <> show city <> " not found for merchant " <> merchantShortIdText <> "; using its default city for the " <> show kind <> " password email"
        CQMOC.getMerchantOpCity merchant Nothing
  mbTemplate <- CQMM.findByMerchantOpCityIdAndMessageKeyVehicleCategory merchantOpCity.id (messageKey kind) Nothing Nothing
  let mbSupportEmail = case merchantOpCity.supportEmails of
        Just (supportEmail : _) -> Just supportEmail
        _ -> Nothing
  mbFromEmail <- case mbTemplate >>= (.senderEmail) of
    Just senderEmail -> pure (Just senderEmail)
    Nothing -> do
      mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
      pure $ (.fromEmail) <$> (mbTransporterConfig >>= (.emailOtpConfig))
  case mbFromEmail of
    Nothing -> do
      logWarning $ "Skipping " <> show kind <> " password email for merchantOperatingCityId " <> merchantOpCity.id.getId <> ": no template senderEmail and no emailOtpConfig"
      pure Success
    Just fromEmail -> do
      let subject = fromMaybe (defaultSubject kind) (mbTemplate >>= (.title))
          body = renderTemplate req mbSupportEmail $ maybe (defaultBody kind mbSupportEmail) (.message) mbTemplate
      emailServiceConfig <- asks (.emailServiceConfig)
      result <- liftIO $ E.try @E.SomeException $ Email.sendPlainEmail emailServiceConfig fromEmail [req.email] subject body EmailT.Text
      case result of
        Left _ -> do
          logError $ "Failed to send " <> show kind <> " password email for merchantOperatingCityId " <> merchantOpCity.id.getId
          throwError $ InternalError "Failed to send password email"
        Right _ -> pure Success

-- | Fills the placeholders {#email#}, {#supportEmail#} and {#link#}. A template that mentions the
-- support address in a city without one gets "your administrator" instead. The link is filled
-- last so that placeholder-like text inside it is never expanded.
renderTemplate :: SendPasswordResetEmailReq -> Maybe Text -> Text -> Text
renderTemplate req mbSupportEmail =
  replacePlaceholder "link" (fromMaybe "" req.resetLink)
    . replacePlaceholder "supportEmail" (fromMaybe "your administrator" mbSupportEmail)
    . replacePlaceholder "email" req.email
  where
    replacePlaceholder key = T.replace ("{#" <> key <> "#}")
