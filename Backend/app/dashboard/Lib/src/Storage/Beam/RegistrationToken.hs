{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.Beam.RegistrationToken where

import qualified Data.Time as Time
import qualified Database.Beam as B
import Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import Kernel.Types.Beckn.City (City)
import Kernel.Types.Common hiding (id)

-- | One token per person: identity only. @merchantId@ / @operatingCity@ are no
-- longer part of the domain token -- scope lives in merchant_access. We keep the
-- columns on the Beam row (not dropped) so this binary keeps populating them with
-- harmless sentinels (empty merchant id, "AnyCity"), letting pre-refactor pods
-- still deserialize tokens minted here during a rolling deploy. The NOT NULL on
-- these columns is relaxed in a separate phase; the DROP COLUMN is a later phase.
--
-- They are @Maybe@ so this binary's read path tolerates NULL (the relax-NOT-NULL
-- phase makes NULL possible in the DB). We nonetheless always WRITE @Just@ a
-- sentinel (see Storage.Queries.RegistrationToken) -- never NULL -- because the
-- pre-refactor pods still expect NOT NULL on read.
data RegistrationTokenT f = RegistrationTokenT
  { id :: B.C f Text,
    token :: B.C f RegToken,
    personId :: B.C f Text,
    merchantId :: B.C f (Maybe Text),
    operatingCity :: B.C f (Maybe City),
    createdAt :: B.C f Time.UTCTime,
    enabled :: B.C f Bool,
    deviceId :: B.C f (Maybe Text),
    deviceName :: B.C f (Maybe Text),
    userAgent :: B.C f (Maybe Text),
    isOtpSession :: B.C f Bool,
    selectedFleetIds :: B.C f (Maybe [Text]),
    -- NULL on rows minted before session rotation: read as the row's own id and createdAt.
    sessionId :: B.C f (Maybe Text),
    sessionStartedAt :: B.C f (Maybe Time.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table RegistrationTokenT where
  data PrimaryKey RegistrationTokenT f
    = Id (B.C f Text)
    deriving (Generic, B.Beamable)
  primaryKey = Id . id

type RegistrationToken = RegistrationTokenT Identity

$(enableKVPG ''RegistrationTokenT ['id] [])

$(mkTableInstancesGenericSchema ''RegistrationTokenT "registration_token")
