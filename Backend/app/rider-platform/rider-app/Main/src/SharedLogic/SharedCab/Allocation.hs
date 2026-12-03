module SharedLogic.SharedCab.Allocation
  ( InternalEndpointFlow,
    triggerSharedCabAllocation,
  )
where

import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import Kernel.Types.Id
import SharedLogic.SharedCab.Allocation.Claim (AllocFlow, InternalEndpointFlow)

triggerSharedCabAllocation :: AllocFlow m r => Id DMOC.MerchantOperatingCity -> m ()
triggerSharedCabAllocation _ = pure ()
