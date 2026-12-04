module Lib.Finance.Settlement.Types
  ( FetchError (..),
    PgSettlementPipelineConfig (..),
    defaultPipelineConfig,
  )
where

import Kernel.Prelude

data FetchError = FetchNothingAvailable Text | FetchFailed Text
  deriving (Show)

data PgSettlementPipelineConfig = PgSettlementPipelineConfig
  { csvSliceSize :: Int,
    maxRetryCount :: Int
  }

defaultPipelineConfig :: PgSettlementPipelineConfig
defaultPipelineConfig = PgSettlementPipelineConfig {csvSliceSize = 5000, maxRetryCount = 9}
