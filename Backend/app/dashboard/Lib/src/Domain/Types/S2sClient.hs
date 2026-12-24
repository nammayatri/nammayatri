-- | A server-to-server caller: a machine calling the dashboard APIs with a static API key.
-- Backed by a MERCHANT_SERVER service-account person; may hold several keys for rotation.
module Domain.Types.S2sClient where

import qualified Domain.Types.Person.Type as DP
import Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import Kernel.Types.Id

-- | EXTERNAL must carry a non-empty allowedIps; INTERNAL (e.g. CI, rotating IPs) may leave it empty.
data S2sClientType = EXTERNAL | INTERNAL
  deriving (Show, Read, Eq, Ord, Generic, FromJSON, ToJSON, ToSchema)

$(mkBeamInstancesForEnum ''S2sClientType)

data S2sClient = S2sClient
  { id :: Id S2sClient,
    personId :: Id DP.Person,
    name :: Text,
    clientType :: S2sClientType,
    -- | CIDR / exact IP entries the key may be used from; empty = no IP restriction.
    allowedIps :: [Text],
    enabled :: Bool,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)
