{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.WalletHelpRequest where

import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.WalletHelpRequest
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data WalletHelpRequestT f = WalletHelpRequestT
  { driverId :: (B.C f Kernel.Prelude.Text),
    id :: (B.C f Kernel.Prelude.Text),
    issueReportId :: (B.C f Kernel.Prelude.Text),
    issueShortId :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    lineRef :: (B.C f Kernel.Prelude.Text),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    note :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    problem :: (B.C f Domain.Types.WalletHelpRequest.WalletHelpProblem),
    question :: (B.C f Kernel.Prelude.Text),
    replyChannel :: (B.C f Domain.Types.WalletHelpRequest.WalletHelpReplyChannel),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table WalletHelpRequestT where
  data PrimaryKey WalletHelpRequestT f = WalletHelpRequestId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = WalletHelpRequestId . id

type WalletHelpRequest = WalletHelpRequestT Identity

$(enableKVPG (''WalletHelpRequestT) [('id)] [[('driverId)]])

$(mkTableInstances (''WalletHelpRequestT) "wallet_help_request")
