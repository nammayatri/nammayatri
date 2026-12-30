{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.WalletHelpRequest where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data WalletHelpRequest = WalletHelpRequest
  { driverId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    id :: Kernel.Types.Id.Id Domain.Types.WalletHelpRequest.WalletHelpRequest,
    issueReportId :: Kernel.Prelude.Text,
    issueShortId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lineRef :: Kernel.Prelude.Text,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    note :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    problem :: Domain.Types.WalletHelpRequest.WalletHelpProblem,
    question :: Kernel.Prelude.Text,
    replyChannel :: Domain.Types.WalletHelpRequest.WalletHelpReplyChannel,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show)

data WalletHelpProblem
  = AMOUNT_WRONG
  | DID_NOT_DO_THIS
  | MONEY_NOT_COME
  | SOMETHING_ELSE
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data WalletHelpReplyChannel
  = CALL
  | IN_APP
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''WalletHelpProblem))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''WalletHelpReplyChannel))
