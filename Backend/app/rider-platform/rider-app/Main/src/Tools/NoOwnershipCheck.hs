{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.NoOwnershipCheck where

import qualified EulerHS.Language as L
import EulerHS.Prelude
import Kernel.Utils.Monitoring.Prometheus.Servant (SanitizedUrl (..))
import Kernel.Utils.Servant.Server (HasEnvEntry (..), runFlowRDelayedIO)
import Lib.ConfigPilot.Interface.Getter (OwnershipCheckEnabledKey (..))
import Servant
import Servant.Client (HasClient (..))
import qualified Servant.OpenApi as S
import Servant.Server.Internal.Delayed (addAuthCheck)
import Servant.Server.Internal.DelayedIO (DelayedIO)

-- | Marks a route as exempt from the automatic ownership check (IsOwner).
-- NammaDSL emits it for UI endpoints whose spec says @ownershipcheck: false@.
data NoOwnershipCheck

instance
  ( HasServer api ctx,
    HasEnvEntry r ctx
  ) =>
  HasServer (NoOwnershipCheck :> api) ctx
  where
  type ServerT (NoOwnershipCheck :> api) m = ServerT api m

  route _ ctx subserver =
    route (Proxy @api) ctx $
      (const <$> subserver) `addAuthCheck` disableOwnershipCheck
    where
      disableOwnershipCheck :: DelayedIO ()
      disableOwnershipCheck = runFlowRDelayedIO (getEnvEntry ctx) $ L.setOptionLocal OwnershipCheckEnabledKey False

  hoistServerWithContext _ ctxp hst serv =
    hoistServerWithContext (Proxy @api) ctxp hst serv

instance
  HasClient m api =>
  HasClient m (NoOwnershipCheck :> api)
  where
  type Client m (NoOwnershipCheck :> api) = Client m api

  clientWithRoute mp _ = clientWithRoute mp (Proxy @api)

  hoistClientMonad mp _ = hoistClientMonad mp (Proxy @api)

instance
  S.HasOpenApi api =>
  S.HasOpenApi (NoOwnershipCheck :> api)
  where
  toOpenApi _ = S.toOpenApi (Proxy @api)

instance
  SanitizedUrl (sub :: Type) =>
  SanitizedUrl (NoOwnershipCheck :> sub)
  where
  getSanitizedUrl _ = getSanitizedUrl (Proxy :: Proxy sub)
