-- | The city's corporate shuttle config (rider_config.corporateShuttleConfig): the ride card's timings and the seats on
-- one shuttle. There are no defaults in code: a city without it, or with it set wrong, gets a clear error.
module SharedLogic.CorporateShuttle.Config
  ( getShuttleConfig,
    findShuttleConfig,
    allowsAnyLocation,
    isPlannable,
    cityTimeDiff,
    inEffect,
    approvedFormOf,
    approvedFormKey,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import qualified Data.Text as T
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ShuttleInterest as DShuttleInterest
import qualified Environment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.CorporateShuttle.TripRules as Rules
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import Tools.Error (GenericError (InvalidRequest))

getShuttleConfig :: Id DMOC.MerchantOperatingCity -> Environment.Flow DRC.CorporateShuttleConfig
getShuttleConfig cityId =
  findShuttleConfig cityId
    >>= fromMaybeM (InvalidRequest "The corporate shuttle is not configured for this city: set rider_config.corporate_shuttle_config")

-- | Nothing for a city without the corporate shuttle (e.g. the home screen banner, asked in every city); a config set
-- wrong is still an error.
findShuttleConfig :: Id DMOC.MerchantOperatingCity -> Environment.Flow (Maybe DRC.CorporateShuttleConfig)
findShuttleConfig cityId = do
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  forM (riderConfig >>= (.corporateShuttleConfig)) $ \cfg -> case Rules.configProblems cfg of
    [] -> pure cfg
    problems -> throwError (InvalidRequest ("rider_config.corporate_shuttle_config: " <> T.intercalate "; " problems))

-- | The company's stop mode, set by ops: True: its employees pick any location; False: one of its GIMS stops. A company
-- without its own mode follows the city's allowNewStops (no city config: GIMS stops).
allowsAnyLocation :: Maybe DRC.CorporateShuttleConfig -> DPassOrganization.PassOrganization -> Bool
allowsAnyLocation mbCfg company = fromMaybe (maybe False (.allowNewStops) mbCfg) company.shuttleAllowAnyLocation

-- | Whether the planner plans the rider: ops approved their stop request. A form saved before stop requests existed
-- (no status) is planned as before; one waiting for ops or rejected is not.
isPlannable :: DShuttleInterest.ShuttleInterest -> Bool
isPlannable i = case i.stopStatus of
  Nothing -> True
  Just DShuttleInterest.APPROVED -> True
  Just DShuttleInterest.PENDING_APPROVAL -> False
  Just DShuttleInterest.REJECTED -> False

-- | The city's offset from UTC (rider_config.timeDiffFromUtc), which the shuttle's local-time rules run on; IST when the
-- city has no rider config.
cityTimeDiff :: Id DMOC.MerchantOperatingCity -> Environment.Flow Seconds
cityTimeDiff cityId = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  pure $ maybe (Seconds 19800) (\(config :: DRC.RiderConfig) -> config.timeDiffFromUtc) mbRiderConfig

-- | The form the shuttle runs on. Every change a rider makes waits for ops; meanwhile (and after ops reject it) they are
-- planned and seated on the form ops last approved, which previousForm keeps (marked approved: see approvedFormKey). A
-- request with no approved form before it (a first request, or a form saved before this rule) is the form itself.
inEffect :: DShuttleInterest.ShuttleInterest -> DShuttleInterest.ShuttleInterest
inEffect i = fromMaybe i (approvedFormOf i)

-- | The form ops last approved, laid over the rider's row, while a change of theirs waits for ops (or after ops rejected
-- it); Nothing when nothing waits, or for a request with no approved form before it.
approvedFormOf :: DShuttleInterest.ShuttleInterest -> Maybe DShuttleInterest.ShuttleInterest
approvedFormOf i
  | i.stopStatus `elem` [Just DShuttleInterest.PENDING_APPROVAL, Just DShuttleInterest.REJECTED],
    Just approved <- i.previousForm >>= AT.parseMaybe approvedForm =
    Just (approved i)
  | otherwise = Nothing

-- | previousForm's key that marks it as a form ops approved.
approvedFormKey :: A.Key
approvedFormKey = "approved"

-- | An approved form kept in previousForm, laid over the rider's row: their place, commute and stop as ops approved them.
approvedForm :: A.Value -> AT.Parser (DShuttleInterest.ShuttleInterest -> DShuttleInterest.ShuttleInterest)
approvedForm = A.withObject "ApprovedShuttleForm" $ \o -> do
  approved <- o A..:? approvedFormKey
  unless (approved == Just True) $ fail "not an approved form"
  pickupLat <- o A..: "pickupLat"
  pickupLon <- o A..: "pickupLon"
  pickupAddress <- o A..: "pickupAddress"
  dropLat <- o A..: "dropLat"
  dropLon <- o A..: "dropLon"
  dropAddress <- o A..: "dropAddress"
  tripType <- o A..: "tripType"
  pickupTime <- o A..:? "pickupTime"
  dropTime <- o A..:? "dropTime"
  daysOfWeek <- o A..: "daysOfWeek"
  stopCode <- o A..:? "stopCode"
  stopName <- o A..:? "stopName"
  stopLat <- o A..:? "stopLat"
  stopLon <- o A..:? "stopLon"
  stopRequestType <- o A..:? "stopRequestType"
  pure $ \i ->
    i
      { DShuttleInterest.pickupLat = pickupLat,
        DShuttleInterest.pickupLon = pickupLon,
        DShuttleInterest.pickupAddress = pickupAddress,
        DShuttleInterest.dropLat = dropLat,
        DShuttleInterest.dropLon = dropLon,
        DShuttleInterest.dropAddress = dropAddress,
        DShuttleInterest.tripType = tripType,
        DShuttleInterest.pickupTime = pickupTime,
        DShuttleInterest.dropTime = dropTime,
        DShuttleInterest.daysOfWeek = daysOfWeek,
        DShuttleInterest.stopCode = stopCode,
        DShuttleInterest.stopName = stopName,
        DShuttleInterest.stopLat = stopLat,
        DShuttleInterest.stopLon = stopLon,
        DShuttleInterest.stopRequestType = stopRequestType,
        -- ops approved this form: it is planned
        DShuttleInterest.stopStatus = Just DShuttleInterest.APPROVED
      }
