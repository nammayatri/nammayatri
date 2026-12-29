module Domain.Action.UI.DriverDocument (postDriverDocumentRegister, getDriverDocumentGet, getDriverDocumentList) where

import qualified API.Types.ProviderPlatform.Management.DriverRegistration as Common
import qualified Domain.Action.Dashboard.Management.DriverRegistration as DR
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DriverPanCard as DPan
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.APISuccess
import Kernel.Types.Id (cast)
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.DriverOnboarding as SDO
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.DriverRCAssociation as QRCAssoc
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.VehicleRegistrationCertificate as QRC
import Tools.Error

postDriverDocumentRegister ::
  ( Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Common.DocumentRegisterReq ->
  Environment.Flow APISuccess
postDriverDocumentRegister (mbPersonId, merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  moc <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  DR.postDriverRegistrationDocumentRegisterWithVerifiedBy DPan.FRONTEND_SDK merchant.shortId moc.city (cast personId) Nothing req

getDriverDocumentGet ::
  ( Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Text ->
  Maybe DVC.DocumentType ->
  Maybe Common.EntityType ->
  Environment.Flow Common.GetDocumentResponse
getDriverDocumentGet (mbPersonId, merchantId, merchantOpCityId) entityId mbDocType mbEntityType = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  -- only a document, not an image, carries a reject reason to show in the driver's language
  mbLanguage <- if mbEntityType == Just Common.DocumentEntity then (>>= (.language)) <$> QPerson.findById personId else pure Nothing
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  moc <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  DR.getDocumentFor (Just personId) merchant.shortId moc.city mbLanguage entityId (SDO.castDocumentType <$> mbDocType) mbEntityType

getDriverDocumentList ::
  ( Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Maybe Text ->
  Environment.Flow Common.DocumentsListResponse
getDriverDocumentList (mbPersonId, merchantId, merchantOpCityId) mbRcNumber = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  moc <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  now <- getCurrentTime
  mbRc <- forM mbRcNumber $ \rcNumber -> do
    rc <- QRC.findLastVehicleRCWrapper rcNumber >>= fromMaybeM (RCNotFound rcNumber)
    void $ QRCAssoc.findLinkedByRCIdAndDriverId personId rc.id now >>= fromMaybeM RCNotLinked
    pure rc
  let mbRcId = mbRc <&> (.id.getId)
  res <- DR.getDriverRegistrationDocumentsList merchant.shortId moc.city (cast personId) Nothing mbRcId
  -- The driver sees one vehicle's documents at a time, and the list is not where they read their SSN.
  pure res {Common.commonDocuments = filter (\doc -> isNothing mbRcId || isNothing doc.rcId || doc.rcId == mbRcId) res.commonDocuments, Common.ssn = Nothing}
