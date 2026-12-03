module Lib.Finance.Settlement.Types
  ( FetchError (..),
    PgSettlementPipelineConfig (..),
    defaultPipelineConfig,
  )
where

import Kernel.Prelude
import Kernel.Types.Id (Id)
import Lib.Finance.Domain.Types.SettlementFileInfo (SettlementFileInfo)

data FetchError
  = FetchNothingAvailable Text
  | FetchFailed Text
  | FetchFailedOnTracker (Id SettlementFileInfo) Text
  deriving (Show)

data PgSettlementPipelineConfig = PgSettlementPipelineConfig
  { csvSliceSize :: Int,
    maxRetryCount :: Int,
    csvMaxUploadBytes :: Int
  }

defaultPipelineConfig :: PgSettlementPipelineConfig
defaultPipelineConfig =
  PgSettlementPipelineConfig
    { csvSliceSize = 5000,
      maxRetryCount = 9,
      csvMaxUploadBytes = 500 * 1024 * 1024 -- 500 MiB
    }
