{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.RecurringTrip (module Domain.Types.RecurringTrip, module ReExport) where

import Data.Aeson
import qualified Data.Time
import qualified Data.Time.Calendar
import Domain.Types.Extra.RecurringTrip as ReExport
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.PassOrganization
import qualified Domain.Types.Person
import qualified Domain.Types.ServiceTierType
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data RecurringTrip = RecurringTrip
  { activeFrom :: Kernel.Prelude.Maybe Data.Time.Day,
    activeUntil :: Kernel.Prelude.Maybe Data.Time.Day,
    committedAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    createdAt :: Data.Time.UTCTime,
    daysOfWeek :: [Data.Time.Calendar.DayOfWeek],
    discontinueReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.RecurringTrip.RecurringTrip,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    pausedFrom :: Kernel.Prelude.Maybe Data.Time.Day,
    pausedUntil :: Kernel.Prelude.Maybe Data.Time.Day,
    programId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization),
    replaces :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.RecurringTrip.RecurringTrip),
    reviewNote :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reviewedAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    riderId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    status :: Domain.Types.RecurringTrip.RecurringTripStatus,
    updatedAt :: Data.Time.UTCTime,
    vehiclePreference :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data RecurringTripStatus
  = REQUESTED
  | APPROVED
  | REJECTED
  | SUPERSEDED
  | ENDED
  | DISCONTINUED
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum ''RecurringTripStatus)

$(Kernel.Utils.TH.mkHttpInstancesForEnum ''RecurringTripStatus)
