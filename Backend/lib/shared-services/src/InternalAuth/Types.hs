module InternalAuth.Types where

import Kernel.Prelude
import Kernel.Utils.Dhall (FromDhall)

-- | A service allowed to call /internal/auth, with its own keys (more than one while a key is
-- being rotated). No Show, so the keys can't be logged.
data InternalAuthService = InternalAuthService
  { name :: Text,
    keys :: [Text]
  }
  deriving (Generic, FromDhall)
