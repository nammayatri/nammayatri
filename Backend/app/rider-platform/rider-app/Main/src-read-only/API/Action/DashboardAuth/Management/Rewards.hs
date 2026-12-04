{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.Rewards
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.Management.Rewards
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Dashboard.RiderPlatform.Management.Rewards
import qualified Domain.Action.Dashboard.Rewards
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "rewards" :> (PostRewardsCampaign :<|> PutRewardsCampaign :<|> PostRewardsCampaignCohort :<|> PutRewardsCampaignCohort :<|> PostRewardsCampaignCohortCodes :<|> PostRewardsCampaignStatus :<|> GetRewardsCampaign :<|> GetRewardsCampaigns :<|> GetRewardsCampaignStats :<|> PostRewardsTriggerEval :<|> PostRewardsCohortValidateEligibility)

type PostRewardsCampaign = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_CAMPAIGN" :> API.Types.RiderPlatform.Management.Rewards.PostRewardsCampaign

type PutRewardsCampaign = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/PUT_REWARDS_CAMPAIGN" :> API.Types.RiderPlatform.Management.Rewards.PutRewardsCampaign

type PostRewardsCampaignCohort =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_CAMPAIGN_COHORT"
    :> API.Types.RiderPlatform.Management.Rewards.PostRewardsCampaignCohort

type PutRewardsCampaignCohort =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/REWARDS/PUT_REWARDS_CAMPAIGN_COHORT"
    :> API.Types.RiderPlatform.Management.Rewards.PutRewardsCampaignCohort

type PostRewardsCampaignCohortCodes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_CAMPAIGN_COHORT_CODES"
    :> API.Types.RiderPlatform.Management.Rewards.PostRewardsCampaignCohortCodes

type PostRewardsCampaignStatus =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_CAMPAIGN_STATUS"
    :> API.Types.RiderPlatform.Management.Rewards.PostRewardsCampaignStatus

type GetRewardsCampaign = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/GET_REWARDS_CAMPAIGN" :> API.Types.RiderPlatform.Management.Rewards.GetRewardsCampaign

type GetRewardsCampaigns = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/GET_REWARDS_CAMPAIGNS" :> API.Types.RiderPlatform.Management.Rewards.GetRewardsCampaigns

type GetRewardsCampaignStats = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/GET_REWARDS_CAMPAIGN_STATS" :> API.Types.RiderPlatform.Management.Rewards.GetRewardsCampaignStats

type PostRewardsTriggerEval = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_TRIGGER_EVAL" :> API.Types.RiderPlatform.Management.Rewards.PostRewardsTriggerEval

type PostRewardsCohortValidateEligibility =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_COHORT_VALIDATE_ELIGIBILITY"
    :> API.Types.RiderPlatform.Management.Rewards.PostRewardsCohortValidateEligibility

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postRewardsCampaign merchantId city :<|> putRewardsCampaign merchantId city :<|> postRewardsCampaignCohort merchantId city :<|> putRewardsCampaignCohort merchantId city :<|> postRewardsCampaignCohortCodes merchantId city :<|> postRewardsCampaignStatus merchantId city :<|> getRewardsCampaign merchantId city :<|> getRewardsCampaigns merchantId city :<|> getRewardsCampaignStats merchantId city :<|> postRewardsTriggerEval merchantId city :<|> postRewardsCohortValidateEligibility merchantId city

postRewardsCampaign :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.RiderPlatform.Management.Rewards.CreateCampaignReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.Rewards.CreateCampaignResp)))
postRewardsCampaign merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_CAMPAIGN" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.postRewardsCampaign merchantShortId opCity req
    )

putRewardsCampaign :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id API.Types.RiderPlatform.Management.Rewards.RewardCampaign -> (API.Types.RiderPlatform.Management.Rewards.EditCampaignReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
putRewardsCampaign merchantShortId opCity dashboardUser campaignId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/PUT_REWARDS_CAMPAIGN" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.putRewardsCampaign merchantShortId opCity campaignId req
    )

postRewardsCampaignCohort :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id API.Types.RiderPlatform.Management.Rewards.RewardCampaign -> (API.Types.RiderPlatform.Management.Rewards.CreateCohortReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.Rewards.CreateCohortResp))))
postRewardsCampaignCohort merchantShortId opCity dashboardUser campaignId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_CAMPAIGN_COHORT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.postRewardsCampaignCohort merchantShortId opCity campaignId req
    )

putRewardsCampaignCohort :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id API.Types.RiderPlatform.Management.Rewards.RewardCampaign -> (Kernel.Types.Id.Id API.Types.RiderPlatform.Management.Rewards.RewardCohort -> (API.Types.RiderPlatform.Management.Rewards.EditCohortReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
putRewardsCampaignCohort merchantShortId opCity dashboardUser campaignId cohortId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/PUT_REWARDS_CAMPAIGN_COHORT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.putRewardsCampaignCohort merchantShortId opCity campaignId cohortId req
    )

postRewardsCampaignCohortCodes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id API.Types.RiderPlatform.Management.Rewards.RewardCampaign -> (Kernel.Types.Id.Id API.Types.RiderPlatform.Management.Rewards.RewardCohort -> (Dashboard.RiderPlatform.Management.Rewards.UploadCodesReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.Rewards.UploadCodesResp)))))
postRewardsCampaignCohortCodes merchantShortId opCity dashboardUser campaignId cohortId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_CAMPAIGN_COHORT_CODES" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.postRewardsCampaignCohortCodes merchantShortId opCity campaignId cohortId req
    )

postRewardsCampaignStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id API.Types.RiderPlatform.Management.Rewards.RewardCampaign -> (API.Types.RiderPlatform.Management.Rewards.SetStatusReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postRewardsCampaignStatus merchantShortId opCity dashboardUser campaignId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_CAMPAIGN_STATUS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.postRewardsCampaignStatus merchantShortId opCity campaignId req
    )

getRewardsCampaign :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id API.Types.RiderPlatform.Management.Rewards.RewardCampaign -> Environment.FlowHandler API.Types.RiderPlatform.Management.Rewards.CampaignDetails)))
getRewardsCampaign merchantShortId opCity dashboardUser campaignId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.getRewardsCampaign merchantShortId opCity campaignId
    )

getRewardsCampaigns :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler [API.Types.RiderPlatform.Management.Rewards.CampaignDetails]))
getRewardsCampaigns merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.getRewardsCampaigns merchantShortId opCity
    )

getRewardsCampaignStats :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id API.Types.RiderPlatform.Management.Rewards.RewardCampaign -> Environment.FlowHandler API.Types.RiderPlatform.Management.Rewards.CampaignStats)))
getRewardsCampaignStats merchantShortId opCity dashboardUser campaignId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.getRewardsCampaignStats merchantShortId opCity campaignId
    )

postRewardsTriggerEval :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Person -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postRewardsTriggerEval merchantShortId opCity dashboardUser personId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_TRIGGER_EVAL" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.postRewardsTriggerEval merchantShortId opCity personId
    )

postRewardsCohortValidateEligibility :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.RiderPlatform.Management.Rewards.ValidateCohortEligibilityReq -> Environment.FlowHandler API.Types.RiderPlatform.Management.Rewards.ValidateCohortEligibilityResp)))
postRewardsCohortValidateEligibility merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/REWARDS/POST_REWARDS_COHORT_VALIDATE_ELIGIBILITY" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Rewards.postRewardsCohortValidateEligibility merchantShortId opCity req
    )
