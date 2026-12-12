{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | A driver preference column. A fleet or campaign may lock it, so the value on the driver's own row can be wrong:
-- read it through 'SharedLogic.DriverPreferenceLocks'. The constructor stays here so a plain read does not compile.
module Domain.Types.Lockable
  ( Lockable,
    lockable,
    ownValue,
  )
where

import Kernel.Prelude

newtype Lockable a = Lockable a
  deriving stock (Generic, Show)
  deriving newtype (FromJSON, ToJSON, ToSchema)

lockable :: a -> Lockable a
lockable = Lockable

-- | The driver's own value, with no locks applied. Only for saving it back, or for applying the locks to it.
ownValue :: Lockable a -> a
ownValue (Lockable a) = a
