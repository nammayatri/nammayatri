module Domain.Types.PasswordHistory where

import qualified Domain.Types.Person as DP
import Kernel.External.Encryption (DbHash)
import Kernel.Prelude
import Kernel.Types.Id

data PasswordHistory = PasswordHistory
  { id :: Id PasswordHistory,
    personId :: Id DP.Person,
    passwordHash :: DbHash,
    createdAt :: UTCTime
  }
  deriving (Generic)
