-- | The rules of a UAN registration on eShram that need no database.
module SharedLogic.EShram.Registration
  ( occupationCode,
    isLaunchLinkValid,
    registrationStatusAt,
  )
where

import Domain.Types.EShramRegistration (RegistrationStatus (..))
import Domain.Types.VehicleCategory (VehicleCategory (..))
import Kernel.Prelude
import Kernel.Utils.Common (addUTCTime)

-- | eShram's occupation for a driver of this vehicle (NCO 2015 codes, from eShram's platform
-- occupation list). With no code, eShram asks the driver. It has none for an e-rickshaw.
occupationCode :: VehicleCategory -> Maybe Text
occupationCode = \case
  AUTO_CATEGORY -> Just "8321.0101"
  CAR -> Just "8322.9900"
  AMBULANCE -> Just "8322.0301"
  MOTORCYCLE -> Just "8321.9900"
  TRUCK -> Just "8332.9900"
  BUS -> Just "8331.9900"
  _ -> Nothing

-- | The launch link opens once, within 10 minutes of the start.
isLaunchLinkValid :: UTCTime -> UTCTime -> Maybe UTCTime -> Bool
isLaunchLinkValid now createdAt launchedAt = isNothing launchedAt && now < addUTCTime (10 * 60) createdAt

-- | A registration with no result after 30 minutes is shown as failed: the driver left eShram's site.
-- Its result is still accepted if it comes later.
registrationStatusAt :: UTCTime -> UTCTime -> RegistrationStatus -> RegistrationStatus
registrationStatusAt now createdAt = \case
  PENDING | now >= addUTCTime (30 * 60) createdAt -> FAILED
  status -> status
