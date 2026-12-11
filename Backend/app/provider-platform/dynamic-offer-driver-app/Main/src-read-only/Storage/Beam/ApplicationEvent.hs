{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.ApplicationEvent where

import qualified Database.Beam as B
import qualified Domain.Types.ApplicationEvent
import Domain.Types.Common ()
import qualified Domain.Types.ReviewRequest
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data ApplicationEventT f = ApplicationEventT
  { actorId :: (B.C f Kernel.Prelude.Text),
    actorName :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    actorType :: (B.C f Domain.Types.ApplicationEvent.ActorType),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    entityId :: (B.C f Kernel.Prelude.Text),
    entityType :: (B.C f Domain.Types.ReviewRequest.EntityType),
    eventType :: (B.C f Kernel.Prelude.Text),
    id :: (B.C f Kernel.Prelude.Text),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    reason :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table ApplicationEventT where
  data PrimaryKey ApplicationEventT f = ApplicationEventId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = ApplicationEventId . id

type ApplicationEvent = ApplicationEventT Identity

$(enableKVPG (''ApplicationEventT) [('id)] [[('entityId)]])

$(mkTableInstances (''ApplicationEventT) "application_event")
