{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.Beam.Common where

import qualified Database.Beam as B
import Kernel.Prelude (Generic)
import Storage.Beam.BeamFlow
import Storage.Beam.CapabilityEndpoint as BeamCE
import Storage.Beam.EntityAccess as BeamEA
import Storage.Beam.Merchant as BeamM
import Storage.Beam.MerchantAccess as BeamMA
import Storage.Beam.PasskeyCredential as BeamPK
import Storage.Beam.Person as BeamP
import Storage.Beam.PersonCapability as BeamPC
import Storage.Beam.PersonRoleAssignment as BeamPRA
import Storage.Beam.RegistrationToken as BeamRT
import Storage.Beam.Role as BeamR
import Storage.Beam.RoleCapability as BeamRC
import Storage.Beam.S2sApiKey as BeamS2SK
import Storage.Beam.S2sClient as BeamS2SC
import Storage.Beam.Transaction as BeamT

atlasDB :: BeamFlow' => B.DatabaseSettings be AtlasDB
atlasDB =
  B.defaultDbSettings
    `B.withDbModification` B.dbModification
      { capabilityEndpoint = capabilityEndpointTable,
        entityAccess = entityAccessTable,
        merchant = merchantTable,
        merchantAccess = merchantAccessTable,
        passkeyCredential = passkeyCredentialTable,
        person = personTable,
        personCapability = personCapabilityTable,
        personRoleAssignment = personRoleAssignmentTable,
        registrationToken = registrationTokenTable,
        role = roleTable,
        roleCapability = roleCapabilityTable,
        s2sClient = s2sClientTable,
        s2sApiKey = s2sApiKeyTable,
        transaction = transactionTable
      }

data AtlasDB f = AtlasDB
  { capabilityEndpoint :: f (B.TableEntity BeamCE.CapabilityEndpointT),
    entityAccess :: f (B.TableEntity BeamEA.EntityAccessT),
    merchant :: f (B.TableEntity BeamM.MerchantT),
    merchantAccess :: f (B.TableEntity BeamMA.MerchantAccessT),
    passkeyCredential :: f (B.TableEntity BeamPK.PasskeyCredentialT),
    person :: f (B.TableEntity BeamP.PersonT),
    personCapability :: f (B.TableEntity BeamPC.PersonCapabilityT),
    personRoleAssignment :: f (B.TableEntity BeamPRA.PersonRoleAssignmentT),
    registrationToken :: f (B.TableEntity BeamRT.RegistrationTokenT),
    role :: f (B.TableEntity BeamR.RoleT),
    roleCapability :: f (B.TableEntity BeamRC.RoleCapabilityT),
    s2sClient :: f (B.TableEntity BeamS2SC.S2sClientT),
    s2sApiKey :: f (B.TableEntity BeamS2SK.S2sApiKeyT),
    transaction :: f (B.TableEntity BeamT.TransactionT)
  }
  deriving (Generic, B.Database be)
