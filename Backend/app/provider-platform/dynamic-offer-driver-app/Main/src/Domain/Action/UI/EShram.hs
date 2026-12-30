module Domain.Action.UI.EShram
  ( postDriverEshramInitiate,
    getDriverEshramStatus,
  )
where

import qualified API.Types.UI.EShram as API
import qualified Domain.Types.DriverGovtScheme as DGS
import qualified Domain.Types.EShramRegistration as DER
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Environment
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.DriverGovtScheme as SGovtScheme
import SharedLogic.EShram.Registration (registrationStatusAt)
import qualified Storage.Queries.DriverGovtScheme as QDriverGovtScheme
import qualified Storage.Queries.EShramRegistration as QEShramRegistration
import qualified Tools.SocialSecurity as TSocialSecurity

postDriverEshramInitiate ::
  ( ( Maybe (Id DP.Person),
      Id DM.Merchant,
      Id DMOC.MerchantOperatingCity
    ) ->
    Flow API.EShramInitiateRes
  )
postDriverEshramInitiate (mbDriverId, _merchantId, _merchantOperatingCityId) = do
  driverId <- mbDriverId & fromMaybeM (InvalidRequest "Driver ID not found in authentication context")
  SGovtScheme.withLockedDriver driverId $ \driver -> do
    cfg <- TSocialSecurity.getEShramConfig driver.merchantOperatingCityId
    mbScheme <- QDriverGovtScheme.findByDriverIdAndScheme driverId DGS.ESHRAM
    when (isJust $ mbScheme >>= (.uanNumber)) $ throwError (InvalidRequest "Driver already has a UAN")
    unless ((mbScheme >>= (.consentStatus)) == Just DGS.GIVEN) $ throwError (InvalidRequest "Driver has not given eShram consent")
    now <- getCurrentTime
    registrationId <- generateGUID
    launchToken <- generateGUID
    stateId <- generateGUID
    QEShramRegistration.create
      DER.EShramRegistration
        { id = registrationId,
          driverId = driverId,
          launchToken = launchToken,
          stateId = stateId,
          launchedAt = Nothing,
          status = DER.PENDING,
          failureReason = Nothing,
          merchantId = driver.merchantId,
          merchantOperatingCityId = driver.merchantOperatingCityId,
          createdAt = now,
          updatedAt = now
        }
    pure $ API.EShramInitiateRes {launchUrl = TSocialSecurity.mkLaunchUrl cfg launchToken}

getDriverEshramStatus ::
  ( ( Maybe (Id DP.Person),
      Id DM.Merchant,
      Id DMOC.MerchantOperatingCity
    ) ->
    Flow API.EShramStatusRes
  )
getDriverEshramStatus (mbDriverId, _merchantId, _merchantOperatingCityId) = do
  driverId <- mbDriverId & fromMaybeM (InvalidRequest "Driver ID not found in authentication context")
  mbScheme <- QDriverGovtScheme.findByDriverIdAndScheme driverId DGS.ESHRAM
  case mbScheme >>= (.uanNumber) of
    Just encryptedUan -> do
      uan <- decrypt encryptedUan
      pure $ API.EShramStatusRes {status = API.REGISTERED, uan = Just uan, failureReason = Nothing, canRetry = False}
    Nothing -> do
      now <- getCurrentTime
      mbRegistration <- QEShramRegistration.findLatestByDriverId driverId
      let status = maybe API.NOT_STARTED (\registration -> castStatus $ registrationStatusAt now registration.createdAt registration.status) mbRegistration
      pure $ API.EShramStatusRes {status = status, uan = Nothing, failureReason = mbRegistration >>= (.failureReason), canRetry = True}
  where
    -- With no UAN on the driver, a registered attempt means ops removed the UAN: the driver starts again.
    castStatus :: DER.RegistrationStatus -> API.EShramUanStatus
    castStatus = \case
      DER.PENDING -> API.PENDING
      DER.REGISTERED -> API.NOT_STARTED
      DER.FAILED -> API.FAILED
