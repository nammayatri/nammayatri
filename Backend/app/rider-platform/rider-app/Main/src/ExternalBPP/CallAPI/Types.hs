module ExternalBPP.CallAPI.Types where

import Kernel.External.MasterCloudForward (HasMasterCloudForwarder)
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import Kernel.Storage.Esqueleto.Config
import Kernel.Storage.Hedis
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import Lib.Payment.Storage.Beam.BeamFlow
import qualified SharedLogic.CallFRFSBPP as CallFRFSBPP
import qualified Tools.Metrics as Metrics
import qualified UrlShortner.Common as UrlShortner

type FRFSSearchFlow m r =
  ( CacheFlow m r,
    EsqDBFlow m r,
    -- One Pass reads its purse balance from the finance ledger while quoting, so the search path
    -- carries the kernel's beam constraints.
    FinanceBeamFlow.BeamFlow m r,
    EsqDBReplicaFlow m r,
    Metrics.HasBAPMetrics m r,
    CallFRFSBPP.BecknAPICallFlow m r,
    EncFlow m r,
    ClickhouseFlow m r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool
  )

type FRFSConfirmFlow m r c =
  ( MonadFlow m,
    BeamFlow m r,
    EsqDBReplicaFlow m r,
    Metrics.HasBAPMetrics m r,
    CallFRFSBPP.BecknAPICallFlow m r,
    EncFlow m r,
    ServiceFlow m r,
    HasField "isMetroTestTransaction" r Bool,
    HasShortDurationRetryCfg r c,
    HasLongDurationRetryCfg r c,
    SchedulerFlow r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "ltsHedisEnv" r HedisEnv,
    HedisLTSFlowEnv r,
    Finance.HasActorInfo m r,
    -- Needed for withTimeAPI, used to time the auto-seat hold retry loop
    -- (SharedLogic.FRFSConfirm.selectAndHoldWithRetries).
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    HasMasterCloudForwarder r
  )
