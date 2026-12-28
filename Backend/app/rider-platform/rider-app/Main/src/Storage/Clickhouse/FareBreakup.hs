{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.Clickhouse.FareBreakup where

import qualified Domain.Types.Booking as DB
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Common
import Kernel.Types.Id

data FareBreakupT f = FareBreakupT
  { bookingId :: C f (Id DB.Booking),
    description :: C f Text,
    amount :: C f (Maybe HighPrecMoney),
    date :: C f UTCTime
  }
  deriving (Generic)

deriving instance Show FareBreakup

-- TODO move to TH (quietSnake)
fareBreakupTTable :: FareBreakupT (FieldModification FareBreakupT)
fareBreakupTTable =
  FareBreakupT
    { bookingId = "booking_id",
      description = "description",
      amount = "amount",
      date = "date"
    }

type FareBreakup = FareBreakupT Identity

$(TH.mkClickhouseInstances ''FareBreakupT 'SELECT_FINAL_MODIFIER)

-- | Gets all fare rows of a booking in one query. The caller selects the items.
--   The app now writes fares to fare_breakup_info (SharedLogic.FareBreakupInfo).
--   Read fare_breakup_info first. Use this table only if fare_breakup_info has no row.
--   It reads only rows dated between the two times. A confirmed destination edit writes the fare
--   rows of the booking again during the ride (Domain.Action.Beckn.OnUpdate, OUValidatedEditDestConfirmUpdateReq),
--   so the window must reach the end of the ride.
findFareBreakupsByBookingId ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  Id DB.Booking ->
  UTCTime ->
  UTCTime ->
  m [FareBreakup]
findFareBreakupsByBookingId bookingId fromTime upTo =
  CH.findAll $
    CH.select $
      CH.filter_
        ( \fareBreakup ->
            fareBreakup.bookingId CH.==. bookingId
              CH.&&. fareBreakup.date >=. fromTime
              CH.&&. fareBreakup.date <=. upTo
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE fareBreakupTTable)
