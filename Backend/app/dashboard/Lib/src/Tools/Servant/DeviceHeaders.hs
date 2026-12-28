{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | The request headers that describe the browser a login comes from. All optional, so older
-- frontends keep working.
module Tools.Servant.DeviceHeaders
  ( WithDeviceHeaders,
    DeviceHandler,
    withLoginDevice,
  )
where

import Data.UUID (UUID)
import Domain.Types.LoginDevice
import Kernel.Prelude
import Kernel.Utils.Monitoring.Prometheus.Servant (SanitizedUrl (..))
import Servant
import qualified Utils.Common.RateLimit as RL

type WithDeviceHeaders api =
  Header' '[Optional, Lenient] "x-device-id" UUID
    :> Header "x-device-name" Text
    :> Header "User-Agent" Text
    :> Header "x-forwarded-for" Text
    :> api

type DeviceHandler handler = Maybe (Either Text UUID) -> Maybe Text -> Maybe Text -> Maybe Text -> handler

-- | Hand the handler an action that yields the 'LoginDevice', to run inside its own flow.
withLoginDevice :: MonadIO m => (m LoginDevice -> handler) -> DeviceHandler handler
withLoginDevice handler xDeviceId xDeviceName userAgentHeader xForwardedFor =
  handler $ do
    positionFromRight <- liftIO RL.lookupClientIpPositionFromRight
    pure $ mkLoginDevice positionFromRight DeviceHeaders {..}

-- | mobility-core covers plain 'Header' for request metrics, but not this lenient form.
instance SanitizedUrl subroute => SanitizedUrl (Header' '[Optional, Lenient] h v :> subroute) where
  getSanitizedUrl _ = getSanitizedUrl (Proxy :: Proxy subroute)
