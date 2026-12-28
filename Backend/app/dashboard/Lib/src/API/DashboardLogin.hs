{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Login, two-factor, user administration, roles, merchants, capabilities and
-- resource scope -- the tree that issues and manages the session every other
-- dashboard route is authorised against.
--
-- It lives in lib-dashboard, which links no application package, so an
-- application server can serve it directly instead of proxying through
-- provider-dashboard. Every handler is polymorphic in the server environment
-- via 'DashboardLoginFlow'.
--
-- The merchant-city lookup is mounted alongside this tree by 'API.Dashboard'.
module API.DashboardLogin
  ( API,
    handler,
  )
where

import qualified API.Dashboard.Capability as Capability
import qualified API.Dashboard.EmailVerification as EmailVerification
import qualified API.Dashboard.Entity as Entity
import qualified API.Dashboard.FleetAssignment as FleetAssignment
import qualified API.Dashboard.Merchant as Merchant
import qualified API.Dashboard.PasswordPolicy as PasswordPolicy
import qualified API.Dashboard.Person as Person
import qualified API.Dashboard.PersonBulk as PersonBulk
import qualified API.Dashboard.Registration as Registration
import qualified API.Dashboard.ResourceScope as ResourceScope
import qualified API.Dashboard.Roles as Roles
import qualified API.Dashboard.S2SKey as S2SKey
import qualified API.Dashboard.TransactionView as TransactionView
import Kernel.Types.App (FlowServerR)
import Servant
import Tools.Auth.DashboardLoginFlow (DashboardLoginFlow)

type API =
  Person.API
    :<|> Registration.API
    :<|> EmailVerification.API
    :<|> Roles.API
    :<|> Merchant.API
    :<|> Capability.API
    :<|> ResourceScope.API
    :<|> TransactionView.API
    :<|> Entity.API
    :<|> PersonBulk.API
    :<|> S2SKey.API
    :<|> FleetAssignment.API
    :<|> PasswordPolicy.API

handler :: DashboardLoginFlow r => FlowServerR r API
handler =
  Person.handler
    :<|> Registration.handler
    :<|> EmailVerification.handler
    :<|> Roles.handler
    :<|> Merchant.handler
    :<|> Capability.handler
    :<|> ResourceScope.handler
    :<|> TransactionView.handler
    :<|> Entity.handler
    :<|> PersonBulk.handler
    :<|> S2SKey.handler
    :<|> FleetAssignment.handler
    :<|> PasswordPolicy.handler
