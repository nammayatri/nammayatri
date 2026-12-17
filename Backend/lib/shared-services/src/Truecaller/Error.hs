{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Truecaller.Error where

import Kernel.Prelude
import Kernel.Types.Error.BaseError
import Kernel.Types.Error.BaseError.HTTPError

-- | The app falls back to OTP login on any of these.
data TruecallerLoginError
  = TruecallerLoginDisabled
  | TruecallerVerificationFailed
  deriving (Eq, Show, IsBecknAPIError)

instanceExceptionWithParent 'HTTPException ''TruecallerLoginError

instance IsBaseError TruecallerLoginError where
  toMessage = \case
    TruecallerLoginDisabled -> Just "Truecaller login is not available."
    TruecallerVerificationFailed -> Just "Truecaller could not verify this login."

instance IsHTTPError TruecallerLoginError where
  toErrorCode = \case
    TruecallerLoginDisabled -> "TRUECALLER_LOGIN_DISABLED"
    TruecallerVerificationFailed -> "TRUECALLER_VERIFICATION_FAILED"
  toHttpCode = \case
    TruecallerLoginDisabled -> E400
    TruecallerVerificationFailed -> E400

instance IsAPIError TruecallerLoginError
