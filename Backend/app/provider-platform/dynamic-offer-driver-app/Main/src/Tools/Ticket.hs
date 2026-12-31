{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Ticket
  ( createTicket,
    updateTicket,
    updateTicketStatus,
    updateTicketCsat,
    addAndUpdateKaptureCustomer,
    kaptureEncryption,
    kapturePullTicket,
    kaptureGetTicket,
    getTicketStatus,
    lookupXyneSpacesCfg,
  )
where

import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import qualified Domain.Types.MerchantServiceConfig as DMSC
import EulerHS.Prelude
import qualified Kernel.External.Ticket.Interface as Ticket
import Kernel.External.Ticket.Interface.Types as TIT
import qualified Kernel.External.Ticket.Types as TicketTypes
import qualified Kernel.External.Ticket.XyneSpaces.Config as XyneSpaces
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import qualified Tools.Fields as Fields

createTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> Id MerchantOperatingCity -> TIT.CreateTicketReq -> m TIT.CreateTicketResp
createTicket = runWithServiceConfig Ticket.createTicket

updateTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> Id MerchantOperatingCity -> TIT.UpdateTicketReq -> m TIT.UpdateTicketResp
updateTicket = runWithServiceConfig Ticket.updateTicket

updateTicketStatus :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> Id MerchantOperatingCity -> TIT.UpdateTicketStatusReq -> m ()
updateTicketStatus = runWithServiceConfig Ticket.updateTicketStatus

updateTicketCsat :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> Id MerchantOperatingCity -> TIT.UpdateTicketCsatReq -> m ()
updateTicketCsat = runWithServiceConfig Ticket.updateTicketCsat

addAndUpdateKaptureCustomer :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> Id MerchantOperatingCity -> TIT.KaptureCustomerReq -> m TIT.KaptureCustomerResp
addAndUpdateKaptureCustomer = runWithServiceConfig Ticket.addAndUpdateKaptureCustomer

kaptureEncryption :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> Id MerchantOperatingCity -> TIT.KaptureEncryptionReq -> m TIT.KaptureEncryptionResp
kaptureEncryption = runWithServiceConfig Ticket.kaptureEncryption

kapturePullTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> Id MerchantOperatingCity -> TIT.KapturePullTicketReq -> m TIT.KapturePullTicketResp
kapturePullTicket = runWithServiceConfig Ticket.kapturePullTicket

kaptureGetTicket :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> Id MerchantOperatingCity -> TIT.GetTicketReq -> m [TIT.GetTicketResp]
kaptureGetTicket = runWithServiceConfig Ticket.kaptureGetTicket

getTicketStatus :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id Merchant -> Id MerchantOperatingCity -> TIT.SearchTicketByIdReq -> m [TIT.GetTicketStatusResp]
getTicketStatus = runWithServiceConfig Ticket.getTicketStatus

-- | The city's Xyne config, if it has one. A failed lookup fails the caller.
lookupXyneSpacesCfg :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => Id MerchantOperatingCity -> m (Maybe XyneSpaces.XyneSpacesCfg)
lookupXyneSpacesCfg merchantOpCityId = do
  mbXyneServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DMSC.IssueTicketService TicketTypes.XyneSpaces)}) Nothing
  pure $ case mbXyneServiceConfig <&> (.serviceConfig) of
    Just (DMSC.IssueTicketServiceConfig (TIT.XyneSpacesConfig cfg)) -> Just cfg
    _ -> Nothing

runWithServiceConfig ::
  (EncFlow m r, CacheFlow m r, EsqDBFlow m r) =>
  (TIT.IssueTicketServiceConfig -> req -> m resp) ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  req ->
  m resp
runWithServiceConfig func merchantId merchantOpCityId req = do
  merchantConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  merchantIssueTicketServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DMSC.IssueTicketService merchantConfig.issueTicketService)}) Nothing
      >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantId.getId)
  case merchantIssueTicketServiceConfig.serviceConfig of
    DMSC.IssueTicketServiceConfig msc -> func msc req
    _ -> throwError $ InternalError "Unknown Service Config"
