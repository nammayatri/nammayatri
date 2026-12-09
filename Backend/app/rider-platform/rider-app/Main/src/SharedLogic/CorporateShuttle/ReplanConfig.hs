-- | How a corporate shuttle session is re-planned once its cancellation window closes, from the corp feed's config
-- (integrated_bpp_config.provider_config, DIRECT, @sessionReplan@). Every field has a default, so a feed without the
-- block re-plans with the planner's own limits and publishes the fixed routes.
--
--   FR (fixed routes)    every base route as it is, the same stops in the same order, stops nobody is coming to skipped
--   DR (dynamic routes)  the same stops (those with riders coming), the shuttles filled again within each slot and
--                        direction, so routes merge, split and reorder; a rider never moves to another slot or stop
--
-- @selected@ is the plan exported for GIMS; ops can still choose the other in the control centre.
module SharedLogic.CorporateShuttle.ReplanConfig
  ( ReplanPlan (..),
    FixedReplan (..),
    DynamicReplan (..),
    BufferConfig (..),
    SessionReplanConfig (..),
    defaultSessionReplanConfig,
    sessionReplanConfigOf,
    capSeats,
    dynamicLimits,
    minRidersToRunOf,
    selectedPlanOf,
    bufferMaxOf,
    bufferWarnOf,
    maxPickupShiftOf,
    dynamicSeatsOf,
    testModeOf,
    planText,
    parsePlan,
  )
where

import Data.Aeson
import qualified Data.Aeson.Types as A
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import Kernel.Prelude
import qualified SharedLogic.CorporateShuttle.PlannerConfig as PC
import qualified SharedLogic.CorporateShuttle.RoutePlanner as RP

data ReplanPlan = FR | DR
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON, ToSchema)

-- | Fixed routes: a route left with fewer riders than this is not run that session.
newtype FixedReplan = FixedReplan {minRidersToRun :: Int}
  deriving (Show, Eq, Generic, ToJSON)

-- | Dynamic routes: the shuttles' seats, the fewest riders one runs with, the longest ride from the first stop to the
-- office (or from it to the last), and how far a rider's pickup may move from the base plan's.
data DynamicReplan = DynamicReplan {seats :: Int, minSeats :: Int, maxRideMinutes :: Int, maxPickupShiftMinutes :: Int}
  deriving (Show, Eq, Generic, ToJSON)

-- | The riders' ride-time buffer: the minutes a shuttle ride may take over driving straight there, and when to warn.
data BufferConfig = BufferConfig {maxExtraMinutes :: Int, warnExtraMinutes :: Int}
  deriving (Show, Eq, Generic, ToJSON)

data SessionReplanConfig = SessionReplanConfig
  { selected :: ReplanPlan,
    fixed :: FixedReplan,
    dynamic :: DynamicReplan,
    buffer :: BufferConfig,
    -- | allows short test windows and resetting a session from the control centre; never on in production
    testMode :: Bool
  }
  deriving (Show, Eq, Generic, ToJSON)

defaultSessionReplanConfig :: SessionReplanConfig
defaultSessionReplanConfig =
  SessionReplanConfig
    { selected = FR,
      fixed = FixedReplan {minRidersToRun = 1},
      dynamic =
        DynamicReplan
          { seats = PC.defaultPlannerConfig.seats,
            minSeats = PC.defaultPlannerConfig.minSeats,
            maxRideMinutes = round (PC.defaultPlannerConfig.maxRideSecs / 60),
            maxPickupShiftMinutes = 15
          },
      buffer = BufferConfig {maxExtraMinutes = 20, warnExtraMinutes = 15},
      testMode = False
    }

instance FromJSON FixedReplan where
  parseJSON = withObject "FixedReplan" $ \o -> FixedReplan <$> o .:? "minRidersToRun" .!= defaultSessionReplanConfig.fixed.minRidersToRun

instance FromJSON DynamicReplan where
  parseJSON = withObject "DynamicReplan" $ \o -> do
    let d = defaultSessionReplanConfig.dynamic
    DynamicReplan
      <$> o .:? "seats" .!= d.seats
      <*> o .:? "minSeats" .!= d.minSeats
      <*> o .:? "maxRideMinutes" .!= d.maxRideMinutes
      <*> o .:? "maxPickupShiftMinutes" .!= d.maxPickupShiftMinutes

instance FromJSON BufferConfig where
  parseJSON = withObject "BufferConfig" $ \o -> do
    let d = defaultSessionReplanConfig.buffer
    BufferConfig <$> o .:? "maxExtraMinutes" .!= d.maxExtraMinutes <*> o .:? "warnExtraMinutes" .!= d.warnExtraMinutes

instance FromJSON SessionReplanConfig where
  parseJSON = withObject "SessionReplanConfig" $ \o -> do
    let d = defaultSessionReplanConfig
    SessionReplanConfig
      <$> o .:? "selected" .!= d.selected
      <*> o .:? "fixed" .!= d.fixed
      <*> o .:? "dynamic" .!= d.dynamic
      <*> o .:? "buffer" .!= d.buffer
      <*> o .:? "testMode" .!= d.testMode

-- | The feed's re-plan config, with the defaults for anything it leaves out (or for a block that does not parse).
sessionReplanConfigOf :: DIBC.IntegratedBPPConfig -> SessionReplanConfig
sessionReplanConfigOf config = case config.providerConfig of
  DIBC.DIRECT direct | Just v <- direct.sessionReplan -> fromMaybe defaultSessionReplanConfig (A.parseMaybe parseJSON v)
  _ -> defaultSessionReplanConfig

-- | The dynamic re-plan's limits, as the planner takes them (an auto is the city's).
dynamicLimits :: PC.PlannerConfig -> SessionReplanConfig -> RP.PlannerLimits
dynamicLimits planner cfg =
  RP.PlannerLimits
    { RP.limitSeats = cfg.dynamic.seats,
      RP.limitMinSeats = cfg.dynamic.minSeats,
      RP.limitMaxRideSecs = fromIntegral cfg.dynamic.maxRideMinutes * 60,
      RP.limitStopSecs = planner.stopSecs,
      RP.limitAutoSeats = planner.autoSeats,
      RP.limitAutoMinSeats = planner.autoMinSeats,
      RP.limitDriven = mempty
    }

-- | The config with shuttles of at most this many seats (the city's corporateShuttleConfig.seatsPerShuttle): a dynamic route
-- never carries more than a shuttle does.
capSeats :: Int -> SessionReplanConfig -> SessionReplanConfig
capSeats most cfg = case cfg.dynamic of
  DynamicReplan {seats = s, minSeats = m, ..} -> cfg {dynamic = DynamicReplan {seats = min most s, minSeats = min (min most s) m, ..}}

-- | Fixed routes: the fewest riders a route runs with.
minRidersToRunOf :: SessionReplanConfig -> Int
minRidersToRunOf cfg = cfg.fixed.minRidersToRun

selectedPlanOf :: SessionReplanConfig -> ReplanPlan
selectedPlanOf cfg = cfg.selected

bufferMaxOf, bufferWarnOf, maxPickupShiftOf, dynamicSeatsOf :: SessionReplanConfig -> Int
bufferMaxOf cfg = cfg.buffer.maxExtraMinutes
bufferWarnOf cfg = cfg.buffer.warnExtraMinutes
maxPickupShiftOf cfg = cfg.dynamic.maxPickupShiftMinutes
dynamicSeatsOf cfg = cfg.dynamic.seats

testModeOf :: SessionReplanConfig -> Bool
testModeOf cfg = cfg.testMode

planText :: ReplanPlan -> Text
planText = \case
  FR -> "FR"
  DR -> "DR"

parsePlan :: Text -> Maybe ReplanPlan
parsePlan = \case
  "FR" -> Just FR
  "DR" -> Just DR
  _ -> Nothing
