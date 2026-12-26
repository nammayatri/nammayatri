module Storage.Queries.VehicleDetailsExtra where

import Database.Beam.Postgres (Postgres)
import qualified Domain.Types.MerchantOperatingCity
import Domain.Types.VehicleDetails
import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import Sequelize as Se
import qualified Storage.Beam.VehicleDetails as BeamVD
import Storage.Queries.OrphanInstances.VehicleDetails ()

-- Extra code goes here --
findAllVehicleDetails ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  m [VehicleDetails]
findAllVehicleDetails = findAllWithKV [Se.Is BeamVD.id $ Se.Not $ Se.Eq ""]

findAllByCountryAndMerchantOperatingCityIdWithFallback ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Kernel.Types.Beckn.Context.Country ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [VehicleDetails]
findAllByCountryAndMerchantOperatingCityIdWithFallback country merchantOperatingCityId =
  ownRowsOrGlobal <$> findAllWithKV [availableInCity country merchantOperatingCityId]

findByMakeAndModelAndYearForCity ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Kernel.Types.Beckn.Context.Country ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Text ->
  Text ->
  Maybe Int ->
  m (Maybe VehicleDetails)
findByMakeAndModelAndYearForCity country merchantOperatingCityId make model year =
  findOneWithKV
    [ Se.And
        [ Se.Is BeamVD.make $ Se.Eq make,
          Se.Is BeamVD.model $ Se.Eq model,
          Se.Is BeamVD.year $ Se.Eq year,
          availableInCity country merchantOperatingCityId
        ]
    ]

findAllByMakeAndModelForCity ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r) =>
  Kernel.Types.Beckn.Context.Country ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Text ->
  Text ->
  m [VehicleDetails]
findAllByMakeAndModelForCity country merchantOperatingCityId make model =
  ownRowsOrGlobal
    <$> findAllWithKV
      [ Se.And
          [ Se.Is BeamVD.make $ Se.Eq make,
            Se.Is BeamVD.model $ Se.Eq model,
            availableInCity country merchantOperatingCityId
          ]
      ]

-- | The rows tied to the city or its country when there are any, otherwise the ones tied to neither.
ownRowsOrGlobal :: [VehicleDetails] -> [VehicleDetails]
ownRowsOrGlobal rows =
  case filter (\row -> isJust row.specificMerchantOperatingCityId || isJust row.specificCountry) rows of
    [] -> rows
    ownRows -> ownRows

-- | Rows a city may read: its own, its country's, and the ones tied to no city or country.
availableInCity ::
  Kernel.Types.Beckn.Context.Country ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Se.Clause Postgres BeamVD.VehicleDetailsT
availableInCity country merchantOperatingCityId =
  Se.Or
    [ Se.Is BeamVD.specificMerchantOperatingCityId $ Se.Eq (Just $ Kernel.Types.Id.getId merchantOperatingCityId),
      Se.And
        [ Se.Is BeamVD.specificMerchantOperatingCityId $ Se.Eq Nothing,
          Se.Or
            [ Se.Is BeamVD.specificCountry $ Se.Eq Nothing,
              Se.Is BeamVD.specificCountry $ Se.Eq (Just country)
            ]
        ]
    ]
