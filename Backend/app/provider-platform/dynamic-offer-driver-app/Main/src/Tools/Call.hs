{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
module Tools.Call
  ( module Reexport,
    CallAttachments (..),
    initiateCall,
  )
where

import qualified Domain.Types.CallStatus as SCS
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantServiceConfig as DMSC
import Domain.Types.MerchantServiceUsageConfig (MerchantServiceUsageConfig)
import Kernel.External.Call as Reexport hiding
  ( initiateCall,
  )
import qualified Kernel.External.Call as Call
import Kernel.External.Types
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Tools.Error
import qualified Tools.Fields as Fields

initiateCall ::
  ( ServiceFlow m r,
    ToJSON a
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  InitiateCallReq a ->
  m InitiateCallResp
initiateCall = runWithServiceConfig Call.initiateCall (.initiateCall)

runWithServiceConfig ::
  ServiceFlow m r =>
  (CallServiceConfig -> req -> m resp) ->
  (MerchantServiceUsageConfig -> CallService) ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  req ->
  m resp
runWithServiceConfig func getCfg merchantId merchantOpCityId req = do
  merchantConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  merchantCallServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Just merchantId.getId, serviceName = Just (DMSC.CallService $ getCfg merchantConfig)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "call" (show $ getCfg merchantConfig))
  case merchantCallServiceConfig.serviceConfig of
    DMSC.CallServiceConfig msc -> func msc req
    _ -> throwError $ InternalError "Unknown ServiceConfig"

-- | What a call made for a ride or a booking carries, and gets back in the provider's callback: the call status row,
-- and the entity (ride, booking, driver) the call was about.
data CallAttachments = CallAttachments
  { callStatusId :: Id SCS.CallStatus,
    entityId :: Text
  }
  deriving (Generic, Eq, Show, FromJSON, ToJSON, ToSchema)
