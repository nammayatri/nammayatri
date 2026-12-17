{-# OPTIONS_GHC -Wno-orphans #-}

-- | Config Pilot binding of the per-city rider Charge policy (see SharedLogic.RiderPayment.Policy).
--   A Nothing dimension on a row is a wildcard, so a query for a scheduled CAR ride matches the
--   city's purpose row whether or not it narrows on category or schedule; Policy.resolve then
--   keeps the most specific match.
module Storage.ConfigPilot.Config.RiderChargePolicy
  ( RiderChargePolicyDimensions (..),
    findAllCurrent,
  )
where

import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Extra.RiderCharge as RC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderChargePolicy as DT
import qualified Domain.Types.VehicleCategory as DVC
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Lib.ConfigPilot.Interface.Getter as LCP
import Lib.ConfigPilot.Interface.Types
import qualified Lib.Yudhishthira.Types as LYT
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType (..))
import Storage.Beam.Yudhishthira ()
import qualified Storage.Queries.RiderChargePolicy as Q

data RiderChargePolicyDimensions = RiderChargePolicyDimensions
  { merchantOperatingCityId :: Text,
    purpose :: Maybe RC.ChargePurpose,
    vehicleCategory :: Maybe DVC.VehicleCategory,
    isScheduled :: Maybe Bool,
    paymentInstrument :: Maybe DMPM.PaymentInstrument
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

instance ConfigTypeInfo 'RiderChargePolicy where
  type DimensionsFor 'RiderChargePolicy = RiderChargePolicyDimensions
  configTypeValue = RiderChargePolicy
  sConfigType = SRiderChargePolicy

instance ConfigDimensions RiderChargePolicyDimensions where
  type ConfigTypeOf RiderChargePolicyDimensions = 'RiderChargePolicy
  type ConfigValueTypeOf RiderChargePolicyDimensions = [DT.RiderChargePolicy]
  getConfigType _ = RiderChargePolicy
  configDBFetch a = Just (findAllCurrent (Id a.merchantOperatingCityId))
  getConfigList a =
    LCP.resolveConfigList
      a
      (LYT.RIDER_CONFIG RiderChargePolicy)
      (Id a.merchantOperatingCityId)
      (findAllCurrent (Id a.merchantOperatingCityId))
      [ LCP.DimMatcher (.purpose) (Just . (.purpose)) (==),
        -- the optional dimensions are compared as Maybe on both sides: a row without a narrowing
        -- applies to every value, and a request without the value accepts every row (the most
        -- specific surviving row wins in SharedLogic.RiderPayment.Policy)
        LCP.DimMatcher (Just . (.vehicleCategory)) (Just . (.vehicleCategory)) wildcardEq,
        LCP.DimMatcher (Just . (.isScheduled)) (Just . (.isScheduled)) wildcardEq,
        LCP.DimMatcher (Just . (.paymentInstrument)) (Just . (.paymentInstrument)) wildcardEq
      ]
      Nothing

  -- Read on the ride-hailing hot path (confirm, assign, ride end): if Config Pilot fails, serve the stored rows.
  configFallback a = Just $ filter (matches a) <$> findAllCurrent (Id a.merchantOperatingCityId)

-- | Equality on an optional dimension where Nothing on either side matches everything.
wildcardEq :: (Eq a) => Maybe a -> Maybe a -> Bool
wildcardEq dim row = case (dim, row) of
  (Just d, Just r) -> d == r
  _ -> True

-- | A city's rows as they stand now. The listing reads the DB (merchantOperatingCityId is not a KV
--   key) and a concluded Config Pilot change lands through KV, so each row is re-read by its primary
--   key: a DB-only listing would bring back the change it replaced.
findAllCurrent :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m [DT.RiderChargePolicy]
findAllCurrent mocId = do
  rows <- Q.findAllByMerchantOperatingCityId mocId
  forM rows $ \row -> fromMaybe row <$> Q.findByPrimaryKey row.id

matches :: RiderChargePolicyDimensions -> DT.RiderChargePolicy -> Bool
matches dims row =
  maybe True (== row.purpose) dims.purpose
    && maybe True (\dim -> maybe True (== dim) row.vehicleCategory) dims.vehicleCategory
    && maybe True (\dim -> maybe True (== dim) row.isScheduled) dims.isScheduled
    && maybe True (\dim -> maybe True (== dim) row.paymentInstrument) dims.paymentInstrument
