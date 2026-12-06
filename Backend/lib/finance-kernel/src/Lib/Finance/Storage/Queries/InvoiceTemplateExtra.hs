{-# OPTIONS_GHC -Wno-orphans #-}

module Lib.Finance.Storage.Queries.InvoiceTemplateExtra where

import Kernel.Prelude
import Lib.Finance.Domain.Types.InvoiceTemplate (InvoiceTemplate)
import Lib.Finance.Storage.Queries.OrphanInstances.InvoiceTemplate ()

-- ToJSON/FromJSON needed for Redis caching via DynamicLogic.findOneConfigWithCacheKey.
deriving instance ToJSON InvoiceTemplate

deriving instance FromJSON InvoiceTemplate
