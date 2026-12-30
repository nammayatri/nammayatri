{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.SavedReqLocation where

import qualified BecknV2.FRFS.Enums
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.SavedReqLocation
import qualified Domain.Types.ServiceTierType
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data SavedReqLocationT f = SavedReqLocationT
  { activityPushToken :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    activityStartedAt :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    area :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    areaCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    building :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    city :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    country :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    door :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    fromStopCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    id :: B.C f Kernel.Prelude.Text,
    isMoved :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    kind :: B.C f (Kernel.Prelude.Maybe Domain.Types.SavedReqLocation.SavedReqLocationKind),
    lat :: B.C f Kernel.Prelude.Double,
    liveShard :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    locationName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    lon :: B.C f Kernel.Prelude.Double,
    merchantId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    merchantOperatingCityId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    notifyOnce :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    notifyOnceDate :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    placeId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    preferredServiceTierType :: B.C f (Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType),
    recurrenceRuleDays :: B.C f (Kernel.Prelude.Maybe [Kernel.Prelude.Int]),
    reminderScheduleVersion :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    reminderServiceTiers :: B.C f (Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType]),
    reminderTime :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    reminderWindowMins :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    riderGeoHash :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    riderId :: B.C f Kernel.Prelude.Text,
    routeCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    state :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    street :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    tag :: B.C f Kernel.Prelude.Text,
    updatedAt :: B.C f Kernel.Prelude.UTCTime,
    ward :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)
  }
  deriving (Generic, B.Beamable)

instance B.Table SavedReqLocationT where
  data PrimaryKey SavedReqLocationT f = SavedReqLocationId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = SavedReqLocationId . id

type SavedReqLocation = SavedReqLocationT Identity

$(enableKVPG ''SavedReqLocationT ['id] [['riderId]])

$(mkTableInstances ''SavedReqLocationT "saved_location")
