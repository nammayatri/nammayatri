{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | How long a dashboard session token lives, when it is replaced, and when its session must end. 'tokenVerdict' is
-- the only place that decides it.
module Tools.Auth.SessionPolicy
  ( SessionRotationConfig (..),
    sessionRotationConfigErrors,
    assertSessionRotationConfig,
    TokenVerdict (..),
    tokenVerdict,
    ReplacedVerdict (..),
    replacedVerdict,
  )
where

import qualified Data.Text as T
import Data.Time.Clock (addUTCTime, diffUTCTime)
import qualified Domain.Types.RegistrationToken as DR
import Kernel.Prelude
import Kernel.Types.Time (Days, Seconds (..), daysToSeconds)
import Kernel.Utils.Dhall (FromDhall)

-- | Sliding token rotation. Absent from the config, a token lives its 'Days' and is never replaced.
data SessionRotationConfig = SessionRotationConfig
  { -- | How long one token is accepted after it was minted.
    tokenLifetime :: Seconds,
    -- | The token's age at which the next request replaces it.
    rotateAfter :: Seconds,
    -- | How long a replaced token still resolves to its successor.
    gracePeriod :: Seconds,
    -- | No token of a session is accepted past the session's start plus this; the operator logs in again.
    maxSessionDuration :: Seconds
  }
  deriving (Generic, Show, Eq, FromDhall)

-- | What is wrong with a rotation config, given the inactivity timeout it runs alongside.
sessionRotationConfigErrors :: Maybe Seconds -> SessionRotationConfig -> [Text]
sessionRotationConfigErrors mbInactivity cfg =
  [name <> " must be positive" | (name, value) <- durations, getSeconds value <= 0]
    <> ["rotateAfter must be less than tokenLifetime" | cfg.rotateAfter >= cfg.tokenLifetime]
    <> ["maxSessionDuration must be at least tokenLifetime" | cfg.maxSessionDuration < cfg.tokenLifetime]
    <> ["registrationTokenInactivityTimeout must be at most tokenLifetime" | Just inactivity <- [mbInactivity], inactivity > cfg.tokenLifetime]
  where
    durations =
      [ ("tokenLifetime", cfg.tokenLifetime),
        ("rotateAfter", cfg.rotateAfter),
        ("gracePeriod", cfg.gracePeriod),
        ("maxSessionDuration", cfg.maxSessionDuration)
      ]

-- | Refuse to start with a rotation config that 'sessionRotationConfigErrors' rejects.
assertSessionRotationConfig :: MonadFail m => Maybe Seconds -> Maybe SessionRotationConfig -> m ()
assertSessionRotationConfig mbInactivity mbCfg =
  case sessionRotationConfigErrors mbInactivity =<< maybeToList mbCfg of
    [] -> pure ()
    errors -> fail . T.unpack $ "Invalid dashboardSessionRotation: " <> T.intercalate "; " errors

data TokenVerdict
  = -- | Accepted; nothing changes before this time, so a cache of the token must not outlive it.
    TokenLive UTCTime
  | -- | Accepted, and this request should replace it.
    TokenDueForRotation
  | TokenLifetimeOver
  | -- | The session reached its cap: no token of it is accepted any more.
    SessionOver
  deriving (Show, Eq)

tokenVerdict :: Days -> Maybe SessionRotationConfig -> UTCTime -> DR.RegistrationToken -> TokenVerdict
tokenVerdict registrationTokenExpiry Nothing now regToken
  | now >= lifetimeEnd = TokenLifetimeOver
  | otherwise = TokenLive lifetimeEnd
  where
    lifetimeEnd = after (daysToSeconds registrationTokenExpiry) (DR.tokenIssuedAt regToken)
tokenVerdict _ (Just cfg) now regToken
  | now >= sessionEnd = SessionOver
  | now >= lifetimeEnd = TokenLifetimeOver
  | worthRotating && now >= rotationDue = TokenDueForRotation
  | otherwise = TokenLive $ minimum ([lifetimeEnd, sessionEnd] <> [rotationDue | worthRotating])
  where
    -- The row is the login: it was created when the person logged in, and rotation keeps it.
    sessionEnd = after cfg.maxSessionDuration regToken.createdAt
    lifetimeEnd = after cfg.tokenLifetime (DR.tokenIssuedAt regToken)
    rotationDue = after cfg.rotateAfter (DR.tokenIssuedAt regToken)
    -- A successor lives no longer than the session, so replacing a token that already reaches the cap gains nothing.
    worthRotating = lifetimeEnd < sessionEnd

-- | What a login's previous token is worth when it is presented.
data ReplacedVerdict
  = -- | Replaced moments ago, by a request racing this one: stands for its successor for this many more seconds.
    ReplacedWithinGrace Int
  | -- | Presented after its grace period: a leaked copy, or a browser that lost the replacement.
    ReplacedTokenReused
  deriving (Show, Eq)

-- | With rotation turned off there is no grace period, so any replaced token is a reuse.
replacedVerdict :: Maybe SessionRotationConfig -> UTCTime -> DR.PreviousToken -> ReplacedVerdict
replacedVerdict mbCfg now previous = case mbCfg of
  Just cfg
    | now < graceEnd cfg ->
      ReplacedWithinGrace . max 1 . ceiling $ diffUTCTime (graceEnd cfg) now
  _ -> ReplacedTokenReused
  where
    graceEnd cfg = after cfg.gracePeriod previous.rotatedAt

after :: Seconds -> UTCTime -> UTCTime
after seconds = addUTCTime (fromIntegral $ getSeconds seconds)
