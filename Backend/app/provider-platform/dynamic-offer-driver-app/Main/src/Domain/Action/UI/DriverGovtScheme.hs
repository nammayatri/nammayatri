module Domain.Action.UI.DriverGovtScheme
  ( getDriverGovtSchemeConsent,
    postDriverGovtSchemeConsent,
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

getDriverGovtSchemeConsent ::
  ( ( Maybe (Id DP.Person),
      Id DM.Merchant,
      Id DMOC.MerchantOperatingCity
    ) ->
    DGS.GovtScheme ->
    Flow API.GovtSchemeConsentRes
  )
getDriverGovtSchemeConsent (mbDriverId, _merchantId, _merchantOperatingCityId) scheme = do
  driverId <- mbDriverId & fromMaybeM (InvalidRequest "Driver ID not found in authentication context")
  mbGovtScheme <- QDriverGovtScheme.findByDriverIdAndScheme driverId scheme
  pure $ API.GovtSchemeConsentRes {schemes = maybeToList $ mkConsentInfo <$> mbGovtScheme}
  where
    mkConsentInfo :: DGS.DriverGovtScheme -> API.GovtSchemeConsentInfo
    mkConsentInfo govtScheme =
      API.GovtSchemeConsentInfo
        { scheme = govtScheme.scheme,
          consentGiven = govtScheme.consentStatus /= Just DGS.DECLINED
        }

postDriverGovtSchemeConsent ::
  ( ( Maybe (Id DP.Person),
      Id DM.Merchant,
      Id DMOC.MerchantOperatingCity
    ) ->
    API.GovtSchemeConsentReq ->
    Flow APISuccess
  )
postDriverGovtSchemeConsent (mbDriverId, merchantId, merchantOperatingCityId) req = do
  driverId <- mbDriverId & fromMaybeM (InvalidRequest "Driver ID not found in authentication context")
  SGovtScheme.withLockedDriver driverId $ \_driver -> do
    now <- getCurrentTime
    let consentStatus = Just $ if req.consent then DGS.GIVEN else DGS.DECLINED
    mbExisting <- QDriverGovtScheme.findByDriverIdAndScheme driverId req.scheme
    case mbExisting of
      Nothing -> do
        schemeId <- generateGUID
        QDriverGovtScheme.create
          DGS.DriverGovtScheme
            { id = schemeId,
              driverId = driverId,
              scheme = req.scheme,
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
