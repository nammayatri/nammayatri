-- | Zone Live Bookings: drivers' names, from ClickHouse. Phone numbers are not read here: lists do not
-- show them (the booking detail does).
module Storage.Clickhouse.ZoneLivePerson
  ( findNamesByIds,
  )
where

import qualified Domain.Types.Person as DP
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Id
import qualified Storage.Clickhouse.ZoneLiveBooking as CHZoneBooking

data PersonT f = PersonT
  { id :: C f (Id DP.Person),
    firstName :: C f (Maybe Text),
    lastName :: C f (Maybe Text)
  }
  deriving (Generic)

deriving instance Show Person

personTTable :: PersonT (FieldModification PersonT)
personTTable =
  PersonT
    { id = "id",
      firstName = "first_name",
      lastName = "last_name"
    }

type Person = PersonT Identity

$(TH.mkClickhouseInstances ''PersonT 'SELECT_FINAL_MODIFIER)

-- | Each person's display name (first name, then last name), as the Scheduled Bookings list shows it.
findNamesByIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  [Id DP.Person] ->
  m [(Id DP.Person, Text)]
findNamesByIds [] = pure []
findNamesByIds personIds =
  fmap (map toName) . (CHZoneBooking.orThrow "driver names" =<<) . CH.findAllEither $
    CH.select $
      CH.filter_
        (\person -> person.id `CH.in_` personIds)
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE personTTable)
  where
    toName :: Person -> (Id DP.Person, Text)
    toName row = (row.id, fromMaybe "" row.firstName <> maybe "" (" " <>) row.lastName)
