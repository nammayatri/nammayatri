{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Beckn.ACL.Search where

import qualified Beckn.OnDemand.Transformer.Search as TSearch
import qualified Beckn.Types.Core.Taxi.API.Search as Search
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified Domain.Action.Beckn.Search as DSearch
import Kernel.External.BapHostRedirect (BapHostRedirectMap)
import Kernel.Prelude
import qualified Kernel.Types.Registry.Subscriber as Subscriber
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common
import qualified Tools.Fields as Fields

buildSearchReqV2 ::
  (HasFlowEnv m r '["_version" ::: Text, "cloudType" ::: Maybe CloudType, "bapHostRedirectMap" ::: BapHostRedirectMap, "enforceSecurityChecks" ::: Bool], CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
  Subscriber.Subscriber ->
  Search.SearchReqV2 ->
  BaseUrl ->
  m DSearch.DSearchReq
buildSearchReqV2 subscriber req actualBapUri = do
  let context = req.searchReqContext
  messageId <- Utils.getMessageId context
  let message = req.searchReqMessage
  TSearch.buildSearchReq messageId subscriber message context actualBapUri

buildSearchReqV2Raw ::
  (HasFlowEnv m r '["_version" ::: Text, "cloudType" ::: Maybe CloudType, "bapHostRedirectMap" ::: BapHostRedirectMap, "enforceSecurityChecks" ::: Bool], CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
  Text ->
  BaseUrl ->
  Search.SearchReqV2 ->
  BaseUrl ->
  m DSearch.DSearchReq
buildSearchReqV2Raw bapSubscriberId bapSubscriberUrl req actualBapUri = do
  let context = req.searchReqContext
  messageId <- Utils.getMessageId context
  let message = req.searchReqMessage
  TSearch.buildSearchReqRaw messageId bapSubscriberId bapSubscriberUrl message context actualBapUri
