{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.CancelLogic
  ( CancellationReasonConfig (..),
    CancellationReasonInput (..),
    ResolvedReason (..),
    computeCancellationReasons,
  )
where

import qualified Data.Aeson as A
import qualified Data.HashMap.Strict as HM
import qualified Domain.Types.CancellationReasonTemplate as DCRT
import Domain.Types.Extra.CancellationReasonTemplate (CancellationReasonItem (..))
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as Fields
import Domain.Types.ServiceTierType (ServiceTierType)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Yudhishthira.Tools.Utils as LYTU
import qualified Lib.Yudhishthira.Types as LYT
import Storage.Beam.Yudhishthira ()
import SharedLogic.CancellationReasonTemplate (pickTemplate)
import Storage.ConfigPilot.Config.CancellationReasonTemplate (CancellationReasonTemplateDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Tools.DynamicLogic as DynamicLogic

data CancellationReasonConfig = CancellationReasonConfig
  { code :: Text,
    iconUrl :: Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data CancellationReasonInput = CancellationReasonInput
  { hasRideAssigned :: Bool,
    isAirConditioned :: Bool
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

-- | A reason as sent to the app: the fixes are names only, the action behind each one lives in the app.
data ResolvedReason = ResolvedReason
  { code :: Text,
    iconUrl :: Text,
    -- | Nothing for the existing list (the app then uses its own fixes); Just for a template row, even if empty.
    fixes :: Maybe [Text]
  }
  deriving (Generic, Show, Eq)

-- | The reasons for a booking: the ops-managed template row for its exact vehicle when there is one,
-- otherwise the existing dynamic-logic list (what every vehicle gets today).
computeCancellationReasons ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  ServiceTierType ->
  Bool ->
  Bool ->
  m [ResolvedReason]
computeCancellationReasons merchantOpCityId vehicle hasRideAssigned isAC = do
  templates <- getConfig (CancellationReasonTemplateDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleServiceTier = Nothing}) Nothing
  case pickTemplate vehicle templates of
    Just (template :: DCRT.CancellationReasonTemplate) -> pure $ map (\CancellationReasonItem {code, iconUrl, fixes} -> ResolvedReason {code, iconUrl, fixes = Just fixes}) template.reasons
    Nothing -> map (\CancellationReasonConfig {code, iconUrl} -> ResolvedReason {code, iconUrl, fixes = Nothing}) <$> computeLegacyCancellationReasons merchantOpCityId hasRideAssigned isAC

computeLegacyCancellationReasons ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Bool ->
  Bool ->
  m [CancellationReasonConfig]
computeLegacyCancellationReasons merchantOpCityId hasRideAssigned isAC = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
  let timeDiffFromUtc = maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig
  localTime <- getLocalCurrentTime timeDiffFromUtc
  let inputData =
        CancellationReasonInput
          { hasRideAssigned = hasRideAssigned,
            isAirConditioned = isAC
          }
  (allLogics, _mbVersion) <-
    DynamicLogic.getAppDynamicLogic
      (cast merchantOpCityId)
      LYT.CANCELLATION_REASONS
      localTime
      Nothing
      Nothing
  if null allLogics
    then do
      logTagInfo ("MOC-" <> merchantOpCityId.getId) "No CancellationReasons logic configured; returning []."
      return []
    else do
      response <- withTryCatch "runLogics:CancellationReasons" $ LYTU.runLogics allLogics inputData
      case response of
        Left e -> do
          logError $ "Error in running CancellationReasons logics - " <> show e
          return []
        Right resp -> do
          let parsed = A.fromJSON @(HM.HashMap Text [CancellationReasonConfig]) resp.result
          case parsed of
            A.Success hm -> do
              let reasons = fromMaybe [] $ HM.lookup "reasons" hm
              logInfo $ "CancellationReasons result: " <> show reasons
              return reasons
            A.Error err -> do
              logWarning $ "Error parsing CancellationReasons - " <> show err <> " - " <> show resp.result
              return []
