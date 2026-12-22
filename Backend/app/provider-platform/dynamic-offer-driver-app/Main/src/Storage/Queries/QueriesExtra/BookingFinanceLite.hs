{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | The booking columns a finance reconciliation reads, for recons that go through every booking of a city: one KV
--   read, without the location, fare and stop lookups of a full booking. A module of its own, since a Beam table maps
--   to one type per module ('BookingLite' has the booking table in its module).
module Storage.Queries.QueriesExtra.BookingFinanceLite where

import qualified Domain.Types.Booking
import qualified Domain.Types.Extra.MerchantPaymentMethod
import qualified Domain.Types.FareParameters
import qualified Domain.Types.MerchantOperatingCity
import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.Booking as Beam

data BookingFinanceLite = BookingFinanceLite
  { id :: Kernel.Types.Id.Id Domain.Types.Booking.Booking,
    merchantOperatingCityId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fareParametersId :: Kernel.Types.Id.Id Domain.Types.FareParameters.FareParameters,
    estimatedFare :: Kernel.Types.Common.HighPrecMoney,
    ledgerWriteMode :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    paymentInstrument :: Kernel.Prelude.Maybe Domain.Types.Extra.MerchantPaymentMethod.PaymentInstrument,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show)

instance FromTType' (Beam.BookingT Identity) BookingFinanceLite where
  fromTType' (Beam.BookingT {..}) = do
    pure $
      Just
        BookingFinanceLite
          { id = Kernel.Types.Id.Id id,
            merchantOperatingCityId = merchantOperatingCityId,
            fareParametersId = Kernel.Types.Id.Id fareParametersId,
            estimatedFare = estimatedFare,
            ledgerWriteMode = ledgerWriteMode,
            paymentInstrument = paymentInstrument,
            createdAt = createdAt
          }

findAllByDateRange ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m [BookingFinanceLite]
findAllByDateRange merchantOpCityId fromTime toTime =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Just (Kernel.Types.Id.getId merchantOpCityId)),
          Se.Is Beam.startTime $ Se.GreaterThanOrEq fromTime,
          Se.Is Beam.startTime $ Se.LessThanOrEq toTime
        ]
    ]

findAllByIds :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => [Kernel.Types.Id.Id Domain.Types.Booking.Booking] -> m [BookingFinanceLite]
findAllByIds [] = pure []
findAllByIds bookingIds = findAllWithKV [Se.Is Beam.id $ Se.In (Kernel.Types.Id.getId <$> bookingIds)]
