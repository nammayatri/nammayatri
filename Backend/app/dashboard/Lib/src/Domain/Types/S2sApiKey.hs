-- | One static API key of an S2sClient. Only the salted hash is stored, never the raw key.
-- A client may hold two live keys at once (expiresAt grace window) for zero-downtime rotation.
module Domain.Types.S2sApiKey where

import qualified Domain.Types.S2sClient as DS2SC
import Kernel.External.Encryption (DbHash)
import Kernel.Prelude
import Kernel.Types.Id

data S2sApiKey = S2sApiKey
  { id :: Id S2sApiKey,
    s2sClientId :: Id DS2SC.S2sClient,
    -- | Salted hash of the raw key; the lookup column.
    keyHash :: DbHash,
    label :: Text,
    enabled :: Bool,
    -- | When set and in the past, the key is rejected (rotation's grace window).
    expiresAt :: Maybe UTCTime,
    createdAt :: UTCTime
  }
  deriving (Generic)
