module Utils.Common.Text
  ( nonBlank,
  )
where

import qualified Data.Text as T
import Kernel.Prelude

-- | The text without surrounding whitespace, or Nothing when that leaves it empty.
nonBlank :: Maybe Text -> Maybe Text
nonBlank mbText = do
  stripped <- T.strip <$> mbText
  if T.null stripped then Nothing else Just stripped
