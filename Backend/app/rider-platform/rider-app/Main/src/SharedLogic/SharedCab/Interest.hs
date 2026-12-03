{-# LANGUAGE ScopedTypeVariables #-}

module SharedLogic.SharedCab.Interest
  ( bestEffort,
  )
where

import Kernel.Prelude

bestEffort :: MonadCatch m => (Text -> m ()) -> m a -> m (Maybe a)
bestEffort logFailure action = (Just <$> action) `catch` \(e :: SomeException) -> Nothing <$ logFailure (show e)
