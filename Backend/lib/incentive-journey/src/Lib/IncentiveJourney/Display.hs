{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

-- | Pure display / overlay-copy helpers shared by driver and rider apps.
module Lib.IncentiveJourney.Display
  ( -- * Journey list ordering
    orderJourneyAssignmentPairsForDisplay,
    orderJourneysForDisplay,
    selectPreferredJourney,

    -- * Overlay template keys
    milestoneCompletedOverlayKey,
    milestoneWaivedOverlayKey,

    -- * Overlay template text
    applyMilestoneOverlayTemplates,
    englishDefaultRewardTypeLabel,
    milestoneOrderInJourney,
    displayMilestoneRewardAmount,
  )
where

import Data.List (partition)
import qualified Data.Text as T
import Kernel.Prelude
import qualified Lib.IncentiveJourney.Domain.Action.Evaluate as Eval
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as DIJC
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyMilestone as DIJM

-- | Active windows first, then inactive (same order used by UI list + preferred pick).
orderJourneyAssignmentPairsForDisplay ::
  UTCTime ->
  [(DIJ.IncentiveJourney, DCJM.CohortJourneyMapping)] ->
  [(DIJ.IncentiveJourney, DCJM.CohortJourneyMapping)]
orderJourneyAssignmentPairsForDisplay localTime journeysWithMapping =
  let (active, inactive) = partition (\(j, m) -> Eval.isJourneyWindowActiveFor localTime j m) journeysWithMapping
   in active <> inactive

orderJourneysForDisplay ::
  UTCTime ->
  [(DIJ.IncentiveJourney, DCJM.CohortJourneyMapping)] ->
  [DIJ.IncentiveJourney]
orderJourneysForDisplay localTime = map fst . orderJourneyAssignmentPairsForDisplay localTime

selectPreferredJourney ::
  UTCTime ->
  [(DIJ.IncentiveJourney, DCJM.CohortJourneyMapping)] ->
  Maybe DIJ.IncentiveJourney
selectPreferredJourney localTime = listToMaybe . orderJourneysForDisplay localTime

milestoneCompletedOverlayKey :: Text
milestoneCompletedOverlayKey = "INCENTIVE_JOURNEY_MILESTONE_COMPLETED"

milestoneWaivedOverlayKey :: Text
milestoneWaivedOverlayKey = "INCENTIVE_JOURNEY_MILESTONE_WAIVED_OFF"

overlayTemplateText :: Text -> Text
overlayTemplateText txt = "{#" <> txt <> "#}"

milestoneOrderInJourney :: DIJM.IncentiveJourneyMilestone -> [DIJM.IncentiveJourneyMilestone] -> Int
milestoneOrderInJourney milestone _journeyMilestones = milestone.order

-- | English fallback for {#rewardType#}. Callers that can load translations should look up
-- 'IncentiveJourney_RewardType' and pass the result into 'applyMilestoneOverlayTemplates'.
englishDefaultRewardTypeLabel :: DIJC.MilestoneRewardType -> Text
englishDefaultRewardTypeLabel = \case
  DIJC.Coins -> "Points"
  DIJC.Cash -> "Cash"
  DIJC.NetOffEarnings -> "Cash"
  DIJC.SubscriptionWaiveOff -> "Subscription Waive Off"
  DIJC.WalletMoney -> "Wallet Money"
  DIJC.Coupons -> "Coupons"
  DIJC.PoolingPriority -> "Pooling Priority"
  DIJC.NoReward -> "Reward"

-- | Substitutes overlay placeholders. Reward fields are the primary copy; journey/milestone
-- placeholders are still replaced so older merchant_overlay rows do not show raw {#...#} tokens.
applyMilestoneOverlayTemplates ::
  DIJ.IncentiveJourney ->
  DIJM.IncentiveJourneyMilestone ->
  Int ->
  Text ->
  Text ->
  Text
applyMilestoneOverlayTemplates journey milestone displayReward rewardTypeLabel =
  T.replace (overlayTemplateText "journeyName") journey.name
    . T.replace (overlayTemplateText "milestoneName") (fromMaybe "" milestone.name)
    . T.replace (overlayTemplateText "milestoneDescription") (fromMaybe (fromMaybe "" milestone.name) milestone.description)
    . T.replace (overlayTemplateText "milestoneOrder") (show milestone.order)
    . T.replace (overlayTemplateText "rewardAmount") (show displayReward)
    . T.replace (overlayTemplateText "rewardType") rewardTypeLabel

displayMilestoneRewardAmount :: Int -> DIJM.IncentiveJourneyMilestone -> Int
displayMilestoneRewardAmount awarded milestone =
  if awarded > 0 then awarded else fromMaybe 0 milestone.rewardValue
