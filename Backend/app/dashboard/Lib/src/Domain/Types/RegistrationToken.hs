{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Types.RegistrationToken where

import Data.UUID (UUID)
import qualified Domain.Types.Person.Type as DP
import Kernel.Prelude
import Kernel.Types.Id

-- | One token per person: identity only. Merchant and city are no longer bound
-- to the token -- authorization keys off the person's merchant_access set
-- against the merchant/city named in each request (URL for direct-dashboard,
-- request body/param for the legacy management endpoints).
data RegistrationToken = RegistrationToken
  { id :: Id RegistrationToken,
    token :: Text,
    personId :: Id DP.Person,
    createdAt :: UTCTime,
    enabled :: Bool,
    -- | Browser the session was opened from; see "Domain.Types.LoginDevice".
    deviceId :: Maybe UUID,
    deviceName :: Maybe Text,
    userAgent :: Maybe Text,
    -- | A phone OTP opened this session.
    isOtpSession :: Bool,
    -- | The fleets this session works on. Nothing means all the person holds.
    selectedFleetIds :: Maybe [Text],
    -- | Rotation replaces the token on this row and keeps everything else: the row is the login, from 'createdAt'.
    previous :: Maybe PreviousToken
  }
  -- JSON only for the fleet scope cache ('Storage.CachedQueries.Auth'); never sent in a response.
  deriving (Generic, Show, FromJSON, ToJSON)

-- | The token the current one replaced. Within the grace period it stands for the current token; presented after
-- that, it ends the login.
data PreviousToken = PreviousToken
  { token :: Text,
    rotatedAt :: UTCTime
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

-- | When the row's current token was issued: at login, or at its last rotation.
tokenIssuedAt :: RegistrationToken -> UTCTime
tokenIssuedAt regToken = maybe regToken.createdAt (.rotatedAt) regToken.previous
