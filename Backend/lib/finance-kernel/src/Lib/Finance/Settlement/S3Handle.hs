module Lib.Finance.Settlement.S3Handle
  ( SettlementS3Handle (..),
  )
where

import qualified Data.ByteString.Lazy as LBS
import Kernel.Prelude

data SettlementS3Handle m = SettlementS3Handle
  { uploadCsv :: Text -> LBS.ByteString -> m Text,
    downloadCsv :: Text -> m LBS.ByteString,
    archiveFile :: Text -> Text -> m ()
  }
