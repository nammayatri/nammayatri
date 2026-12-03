module SharedLogic.SharedCab.SessionState
  ( SessionFlow,
    SessionStatus (..),
    Session (..),
  )
where

import BecknV2.FRFS.Enums (ServiceTierType)
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.SharedCabSession (PauseReason, SessionStatus (..))
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, Forkable, HasRequestId, HasShortDurationRetryCfg, MonadFlow)

type SessionFlow m r c =
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    CoreMetrics m,
    HasShortDurationRetryCfg r c,
    HasRequestId r,
    MonadReader r m,
    Forkable m
  )

data Session = Session
  { driverId :: Text,
    vehicleNumber :: Text,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    integratedBppConfigId :: Id DIBC.IntegratedBPPConfig,
    serviceTierType :: ServiceTierType,
    routeCode :: Text,
    queuedRouteCode :: Maybe Text,
    capacity :: Int,
    walkupCount :: Int,
    status :: SessionStatus,
    pauseReason :: Maybe PauseReason,
    version :: Int,
    startedAt :: UTCTime,
    vehicleTripId :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)
