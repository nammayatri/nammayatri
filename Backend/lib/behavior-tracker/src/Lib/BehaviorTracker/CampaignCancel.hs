{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

-- | Campaign cancel → ij:bm metric attribution (Incentive Journey).
-- Pure policy only: which Redis metric / BehaviourMetricTick action to bump.
-- Callers (cancellation orchestrator) still own membership-scoped Redis incr + Kafka tick.
--
-- Keep this next to 'CampaignCounters' so cancel campaign behaviour lives in the
-- behaviour-tracker package, not in Beckn/UI cancel handlers.
module Lib.BehaviorTracker.CampaignCancel
  ( CampaignCancelSource (..),
    CampaignCancelBump (..),
    driverCancelBump,
    customerCancelBump,
    otherCancelBump,
    nudgeCancelBump,
    resolveCampaignCancelBumps,
  )
where

import Kernel.Prelude
import Lib.BehaviorTracker.CampaignNames
  ( CampaignMetric (..),
    CampaignTickAction (..),
    campaignMetricText,
    campaignTickActionText,
  )

-- | Who pressed cancel — domain 'CancellationSource' mapped at the call site.
data CampaignCancelSource
  = CancelByDriver
  | CancelByCustomer
  | -- | Merchant / allocator / application / fleet / …
    CancelByOther
  deriving (Eq, Show, Generic)

-- | Campaign cancel counter + Kafka actionType for 'BehaviourMetricTick'.
-- Text fields are derived from 'CampaignNames' — do not inline string literals here.
data CampaignCancelBump = CampaignCancelBump
  { metric :: Text,
    actionType :: Text
  }
  deriving (Eq, Show, Generic)

driverCancelBump :: CampaignCancelBump
driverCancelBump =
  CampaignCancelBump
    { metric = campaignMetricText DxCancel,
      actionType = campaignTickActionText RideCancellation
    }

-- | Rider pressed cancel + DAF → dafCancel tick action.
customerCancelBump :: CampaignCancelBump
customerCancelBump =
  CampaignCancelBump
    { metric = campaignMetricText DafCancel,
      actionType = campaignTickActionText CustomerCancellation
    }

-- | Driver / merchant / allocator / … + DAF → dafCancel with RIDE_CANCELLATION tick.
otherCancelBump :: CampaignCancelBump
otherCancelBump =
  CampaignCancelBump
    { metric = campaignMetricText DafCancel,
      actionType = campaignTickActionText RideCancellation
    }

-- | Driver declines a nudge overlay → nudgeCancel tick.
nudgeCancelBump :: CampaignCancelBump
nudgeCancelBump =
  CampaignCancelBump
    { metric = campaignMetricText NudgeCancel,
      actionType = campaignTickActionText NudgeCancellation
    }

-- | Independent campaign cancel bumps (0–2 per event). Both may fire together.
--
--   * dxCancel  — cancelled by driver AND driver-at-fault verdict
--   * dafCancel — driver-at-fault verdict AND not bailableCancel
--                 (canceller may be driver, rider, or other; flag from fault JsonLogic)
--
-- Example: driver cancel + DAF + bailableCancel=false → [dxCancel, dafCancel].
resolveCampaignCancelBumps ::
  CampaignCancelSource ->
  Bool -> -- isDriverAtFault
  Bool -> -- bailableCancel
  [CampaignCancelBump]
resolveCampaignCancelBumps source isDriverAtFault bailableCancel =
  let dx =
        [ driverCancelBump
          | source == CancelByDriver,
            isDriverAtFault
        ]
      dafBump = case source of
        CancelByCustomer -> customerCancelBump
        _ -> otherCancelBump
      daf =
        [ dafBump
          | isDriverAtFault,
            not bailableCancel
        ]
   in dx <> daf
