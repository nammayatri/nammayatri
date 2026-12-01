{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.Clickhouse.ExternalApiCallLogs where

import Data.Aeson (eitherDecodeStrict)
import Data.List (nubBy, sortOn)
import qualified Data.Text.Encoding as TE
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH

data ExternalApiCallLogsT f = ExternalApiCallLogsT
  { id :: C f Text,
    apiName :: C f (Maybe Text),
    svcProvider :: C f (Maybe Text),
    entityId :: C f (Maybe Text),
    requestPayload :: C f (Maybe Text),
    responsePayload :: C f (Maybe Text),
    createdAt :: C f CH.DateTime -- DateTime on clickhouse side
  }
  deriving (Generic)

deriving instance Show ExternalApiCallLogs

externalApiCallLogsTTable :: ExternalApiCallLogsT (FieldModification ExternalApiCallLogsT)
externalApiCallLogsTTable =
  ExternalApiCallLogsT
    { id = "id",
      apiName = "apiName",
      svcProvider = "svcProvider",
      entityId = "entityId",
      requestPayload = "requestPayload",
      responsePayload = "responsePayload",
      createdAt = "createdAt"
    }

type ExternalApiCallLogs = ExternalApiCallLogsT Identity

$(TH.mkClickhouseInstances ''ExternalApiCallLogsT 'NO_SELECT_MODIFIER)

findAllByEntityIdAndApiNames ::
  CH.HasClickhouseEnv CH.ATLAS_KAFKA m =>
  [Text] ->
  [Text] ->
  UTCTime ->
  UTCTime ->
  Int ->
  m [ExternalApiCallLogs]
-- No ORDER BY: on ClickHouse 26.8 it enables top-K filtering, which reads every column for the whole window when few rows match. Sorted here instead.
findAllByEntityIdAndApiNames entityIds apiNames from to limit =
  fmap (sortOn (\logs -> let CH.DateTime t = logs.createdAt in t) . nubBy ((==) `on` (.id))) . CH.findAll $
    CH.select $
      CH.limit_ limit $
        CH.filter_
          ( \logs ->
              logs.createdAt >=. CH.DateTime from
                CH.&&. logs.createdAt <=. CH.DateTime to
                CH.&&. logs.entityId `CH.in_` map Just entityIds
                CH.&&. logs.apiName `CH.in_` map Just apiNames
          )
          (CH.all_ @CH.ATLAS_KAFKA externalApiCallLogsTTable)

decodePayload :: FromJSON a => Text -> Maybe a
decodePayload = rightToMaybe . eitherDecodeStrict . TE.encodeUtf8
