module Domain.Action.UI.DriverGovtScheme
  ( getDriverNpsConsent,
    postDriverNpsConsent,
  )
where

import qualified API.Types.UI.DriverGovtScheme as API
import qualified Domain.Types.DriverGovtScheme as DGS
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Environment
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.DriverGovtScheme as SGovtScheme
import qualified Storage.Queries.DriverGovtScheme as QDriverGovtScheme

getDriverNpsConsent ::
  ( ( Maybe (Id DP.Person),
      Id DM.Merchant,
      Id DMOC.MerchantOperatingCity
    ) ->
    Flow API.NpsConsentRes
  )
getDriverNpsConsent (mbDriverId, _merchantId, _merchantOperatingCityId) = do
  driverId <- mbDriverId & fromMaybeM (InvalidRequest "Driver ID not found in authentication context")
  mbNpsScheme <- QDriverGovtScheme.findByDriverIdAndScheme driverId DGS.NPS
  pure $ API.NpsConsentRes {consentGiven = mbNpsScheme <&> \npsScheme -> npsScheme.consentStatus /= Just DGS.DECLINED}

postDriverNpsConsent ::
  ( ( Maybe (Id DP.Person),
      Id DM.Merchant,
      Id DMOC.MerchantOperatingCity
    ) ->
    API.NpsConsentReq ->
    Flow APISuccess
  )
postDriverNpsConsent (mbDriverId, merchantId, merchantOperatingCityId) req = do
  driverId <- mbDriverId & fromMaybeM (InvalidRequest "Driver ID not found in authentication context")
  SGovtScheme.withLockedDriver driverId $ \_driver -> do
    now <- getCurrentTime
    let consentStatus = Just $ if req.consent then DGS.GIVEN else DGS.DECLINED
    mbExisting <- QDriverGovtScheme.findByDriverIdAndScheme driverId DGS.NPS
    case mbExisting of
      Nothing -> do
        schemeId <- generateGUID
        QDriverGovtScheme.create
          DGS.DriverGovtScheme
            { id = schemeId,
              driverId = driverId,
              scheme = DGS.NPS,
              consentStatus = consentStatus,
              pranNumber = Nothing,
              uanNumber = Nothing,
              panNumber = Nothing,
              merchantId = merchantId,
              merchantOperatingCityId = merchantOperatingCityId,
              createdAt = now,
              updatedAt = now
            }
      Just existing ->
        unless (existing.consentStatus == consentStatus) $
          QDriverGovtScheme.updateConsent consentStatus existing.id
  pure Success
