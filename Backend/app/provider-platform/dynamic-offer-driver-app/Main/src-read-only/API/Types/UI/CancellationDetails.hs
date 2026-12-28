{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.CancellationDetails where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.BookingCancellationReason
import qualified Domain.Types.Ride
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Servant
import Tools.Auth

data CancellationCoinItem = CancellationCoinItem {coins :: Kernel.Prelude.Int, createdAt :: Kernel.Prelude.UTCTime, eventFunction :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CancellationDetailsRes = CancellationDetailsRes
  { acceptedAt :: Kernel.Prelude.UTCTime,
    additionalInfo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    arrivedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    callAttemptCount :: Kernel.Prelude.Int,
    cancelledAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    cancelledBy :: Kernel.Prelude.Maybe Domain.Types.BookingCancellationReason.CancellationSource,
    coins :: [CancellationCoinItem],
    compensation :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    distanceToPickup :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    faultVerdict :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    isArrivedAtPickup :: Kernel.Prelude.Bool,
    penaltyAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    penaltyWaivedReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reasonCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reasonMessage :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    rideId :: Kernel.Types.Id.Id Domain.Types.Ride.Ride,
    waitingSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
