{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.FRFSBookingRatingInternal where

import Data.OpenApi (ToSchema)
import qualified Data.Text
import qualified Domain.Types.Feedback.FeedbackForm
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Servant
import Tools.Auth

data FRFSBookingRatingAggRes = FRFSBookingRatingAggRes
  { driverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    driverRatingCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    fleetRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    fleetRatingCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FRFSBookingRatingReq = FRFSBookingRatingReq
  { bookingId :: Data.Text.Text,
    driverBadgeToken :: Kernel.Prelude.Maybe Data.Text.Text,
    driverBadges :: Kernel.Prelude.Maybe [Domain.Types.Feedback.FeedbackForm.BadgeMetadata],
    driverRating :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    feedbackDetails :: Kernel.Prelude.Maybe Data.Text.Text,
    fleetBadges :: Kernel.Prelude.Maybe [Data.Text.Text],
    fleetNumber :: Kernel.Prelude.Maybe Data.Text.Text,
    fleetRating :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    gtfsId :: Kernel.Prelude.Maybe Data.Text.Text,
    merchantId :: Data.Text.Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
