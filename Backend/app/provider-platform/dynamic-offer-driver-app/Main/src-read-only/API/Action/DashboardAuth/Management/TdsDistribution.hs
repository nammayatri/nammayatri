{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.TdsDistribution
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.TdsDistribution
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Management.TdsDistribution
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "tdsDistribution" :> (PostTdsDistributionBatch :<|> PostTdsDistributionBatchValidate :<|> GetTdsDistributionBatch :<|> GetTdsDistributionBatchFiles :<|> PostTdsDistributionBatchCancel :<|> PostTdsDistributionBatchConfirm :<|> GetTdsDistributionBatchRecords :<|> PostTdsDistributionBatchRetryFailed :<|> GetTdsDistributionBatches :<|> GetTdsDistributionSummary :<|> GetTdsDistributionPersonCertificates :<|> GetTdsDistributionRecordDownloadUrl :<|> PostTdsDistributionRecordRetry)

type PostTdsDistributionBatch =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_BATCH"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.PostTdsDistributionBatch

type PostTdsDistributionBatchValidate =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_BATCH_VALIDATE"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.PostTdsDistributionBatchValidate

type GetTdsDistributionBatch =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/GET_TDS_DISTRIBUTION_BATCH"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.GetTdsDistributionBatch

type GetTdsDistributionBatchFiles =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/GET_TDS_DISTRIBUTION_BATCH_FILES"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.GetTdsDistributionBatchFiles

type PostTdsDistributionBatchCancel =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_BATCH_CANCEL"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.PostTdsDistributionBatchCancel

type PostTdsDistributionBatchConfirm =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_BATCH_CONFIRM"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.PostTdsDistributionBatchConfirm

type GetTdsDistributionBatchRecords =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/GET_TDS_DISTRIBUTION_BATCH_RECORDS"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.GetTdsDistributionBatchRecords

type PostTdsDistributionBatchRetryFailed =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_BATCH_RETRY_FAILED"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.PostTdsDistributionBatchRetryFailed

type GetTdsDistributionBatches =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/GET_TDS_DISTRIBUTION_BATCHES"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.GetTdsDistributionBatches

type GetTdsDistributionSummary =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/GET_TDS_DISTRIBUTION_SUMMARY"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.GetTdsDistributionSummary

type GetTdsDistributionPersonCertificates =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/GET_TDS_DISTRIBUTION_PERSON_CERTIFICATES"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.GetTdsDistributionPersonCertificates

type GetTdsDistributionRecordDownloadUrl =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/GET_TDS_DISTRIBUTION_RECORD_DOWNLOAD_URL"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.GetTdsDistributionRecordDownloadUrl

type PostTdsDistributionRecordRetry =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_RECORD_RETRY"
    :> API.Types.ProviderPlatform.Management.TdsDistribution.PostTdsDistributionRecordRetry

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postTdsDistributionBatch merchantId city :<|> postTdsDistributionBatchValidate merchantId city :<|> getTdsDistributionBatch merchantId city :<|> getTdsDistributionBatchFiles merchantId city :<|> postTdsDistributionBatchCancel merchantId city :<|> postTdsDistributionBatchConfirm merchantId city :<|> getTdsDistributionBatchRecords merchantId city :<|> postTdsDistributionBatchRetryFailed merchantId city :<|> getTdsDistributionBatches merchantId city :<|> getTdsDistributionSummary merchantId city :<|> getTdsDistributionPersonCertificates merchantId city :<|> getTdsDistributionRecordDownloadUrl merchantId city :<|> postTdsDistributionRecordRetry merchantId city

postTdsDistributionBatch :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.TdsDistribution.CreateTdsBatchReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.CreateTdsBatchResp)))
postTdsDistributionBatch merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_BATCH" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.postTdsDistributionBatch merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )

postTdsDistributionBatchValidate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.TdsBatchResp)))
postTdsDistributionBatchValidate merchantShortId opCity dashboardUser batchId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_BATCH_VALIDATE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.postTdsDistributionBatchValidate merchantShortId opCity batchId
    )

getTdsDistributionBatch :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.TdsBatchResp)))
getTdsDistributionBatch merchantShortId opCity dashboardUser batchId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.getTdsDistributionBatch merchantShortId opCity batchId
    )

getTdsDistributionBatchFiles :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.TdsDistribution.TdsFileFilter -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.TdsFileListResp)))))))
getTdsDistributionBatchFiles merchantShortId opCity dashboardUser batchId fileFilter search limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.getTdsDistributionBatchFiles merchantShortId opCity batchId fileFilter search limit offset
    )

postTdsDistributionBatchCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postTdsDistributionBatchCancel merchantShortId opCity dashboardUser batchId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_BATCH_CANCEL" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.postTdsDistributionBatchCancel merchantShortId opCity batchId
    )

postTdsDistributionBatchConfirm :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Management.TdsDistribution.TdsConfirmReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.TdsBatchResp))))
postTdsDistributionBatchConfirm merchantShortId opCity dashboardUser batchId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_BATCH_CONFIRM" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.postTdsDistributionBatchConfirm merchantShortId opCity batchId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )

getTdsDistributionBatchRecords :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.TdsDistribution.TdsRecordFilter -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.TdsRecordListResp)))))))
getTdsDistributionBatchRecords merchantShortId opCity dashboardUser batchId recordFilter search limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.getTdsDistributionBatchRecords merchantShortId opCity batchId recordFilter search limit offset
    )

postTdsDistributionBatchRetryFailed :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postTdsDistributionBatchRetryFailed merchantShortId opCity dashboardUser batchId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_BATCH_RETRY_FAILED" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.postTdsDistributionBatchRetryFailed merchantShortId opCity batchId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)
    )

getTdsDistributionBatches :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.TdsBatchListResp))))
getTdsDistributionBatches merchantShortId opCity dashboardUser limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.getTdsDistributionBatches merchantShortId opCity limit offset
    )

getTdsDistributionSummary :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.TdsSummaryResp)))
getTdsDistributionSummary merchantShortId opCity dashboardUser financialYear =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.getTdsDistributionSummary merchantShortId opCity financialYear
    )

getTdsDistributionPersonCertificates :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.TdsPersonCertificatesResp))))
getTdsDistributionPersonCertificates merchantShortId opCity dashboardUser personId financialYear =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.getTdsDistributionPersonCertificates merchantShortId opCity personId financialYear
    )

getTdsDistributionRecordDownloadUrl :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.TdsDownloadUrlResp)))
getTdsDistributionRecordDownloadUrl merchantShortId opCity dashboardUser recordId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.getTdsDistributionRecordDownloadUrl merchantShortId opCity recordId
    )

postTdsDistributionRecordRetry :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Management.TdsDistribution.TdsRetryReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.TdsDistribution.TdsRecordItem))))
postTdsDistributionRecordRetry merchantShortId opCity dashboardUser recordId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/TDS_DISTRIBUTION/POST_TDS_DISTRIBUTION_RECORD_RETRY" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.TdsDistribution.postTdsDistributionRecordRetry merchantShortId opCity recordId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) req
    )
