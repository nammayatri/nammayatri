-- | The rules of a UAN registration on eShram that need no database.
module SharedLogic.EShram.Registration
  ( occupationCode,
    isLaunchLinkValid,
    registrationStatusAt,
  )
where

import Domain.Types.EShramRegistration (RegistrationStatus (..))
import Kernel.Prelude
import Kernel.Utils.Common (addUTCTime)

-- | The occupation we send eShram for every driver: "Car, Taxi and Van Drivers, Other", one of its
-- occupations for Ride Sharing Services. The driver can't change it on eShram's form.
occupationCode :: Text
occupationCode = "8322.9900"

-- | The launch link opens once, within 10 minutes of the start.
isLaunchLinkValid :: UTCTime -> UTCTime -> Maybe UTCTime -> Bool
isLaunchLinkValid now createdAt launchedAt = isNothing launchedAt && now < addUTCTime (10 * 60) createdAt

-- | A registration with no result after 30 minutes is shown as failed: the driver left eShram's site.
-- Its result is still accepted if it comes later.
registrationStatusAt :: UTCTime -> UTCTime -> RegistrationStatus -> RegistrationStatus
registrationStatusAt now createdAt = \case
  PENDING | now >= addUTCTime (30 * 60) createdAt -> FAILED
  status -> status
