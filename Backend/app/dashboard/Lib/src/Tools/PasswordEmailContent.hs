{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The default wording of the Control Centre password emails, shared by the driver app and the
-- rider app (each sends the emails for its own merchants). A merchant message row for the
-- operating city overrides it.
module Tools.PasswordEmailContent
  ( defaultSubject,
    defaultBody,
    renderTemplate,
  )
where

import qualified Data.Text as T
import Kernel.Prelude
import Tools.InternalClient (PasswordEmailKind (..), SendPasswordResetEmailReq (..))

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
