module API.Types.UI.Payment where

import Kernel.Prelude

data WalletRechargeReq = WalletRechargeReq
  { pointsAmount :: Int,
    programId :: Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
