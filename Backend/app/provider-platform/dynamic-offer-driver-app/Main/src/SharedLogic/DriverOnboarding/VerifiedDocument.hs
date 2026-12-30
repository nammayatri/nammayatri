module SharedLogic.DriverOnboarding.VerifiedDocument
  ( documentStorageFor,
    fleetDocumentStorageAsRole,
    fleetDocConfigsAsRole,
    encryptedDocumentValue,
    udyamDocumentData,
    panCardDocumentData,
    gstDocumentData,
    aadhaarCardDocumentData,
    driverLicenseDocumentData,
    saveVerifiedCommonDocument,
    saveVerifiedCommonDocumentWithBack,
    saveVerifiedCommonDocumentWithConfigs,
    updateCommonDocumentStatus,
    rejectDriverUdyam,
    rejectDriverAadhaar,
    rejectDriverLicense,
    rejectDriverPan,
    rejectDriverGst,
    clearFleetOwnerGstOfImage,
    clearFleetOwnerPanOfImage,
  )
where

import qualified Domain.Types.AadhaarCard as DAadhaar
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DriverGstin as DGst
import qualified Domain.Types.DriverLicense as DDL
import qualified Domain.Types.DriverPanCard as DPan
import qualified Domain.Types.DriverUdyam as DUdyam
import qualified Domain.Types.FleetOwnerInformation as DFOI
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleCategory as DVCat
import Environment
import Kernel.Prelude
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.DriverOnboarding as SDO
import SharedLogic.DriverOnboarding.CommonDocumentWrite
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import qualified Storage.Queries.AadhaarCard as QAadhaarCard
import qualified Storage.Queries.DriverGstin as QGst
import qualified Storage.Queries.DriverLicense as QDriverLicense
import qualified Storage.Queries.DriverPanCard as QPan
import qualified Storage.Queries.DriverUdyam as QUdyam
import qualified Storage.Queries.FleetOwnerInformation as QFOI

documentStorageFor :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> Id DP.Person -> DVC.DocumentType -> Maybe DVCat.VehicleCategory -> m SDO.DocumentStorage
documentStorageFor merchantOpCityId personId docType mbVehicleCategory = do
  configs <-
    DocConfigs.findDocConfigs
      DocConfigs.DocConfigContext
        { merchantOperatingCityId = merchantOpCityId,
          requestorId = personId,
          docsRequired = DocConfigs.All,
          documentType = Just docType,
          vehicleCategory = mbVehicleCategory
        }
  pure $ SDO.documentStorage configs docType

fleetDocumentStorageAsRole :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> DP.Role -> DFO.FleetType -> DVC.DocumentType -> m SDO.DocumentStorage
fleetDocumentStorageAsRole merchantOpCityId role fleetType docType = do
  configs <- fleetDocConfigsAsRole merchantOpCityId role fleetType
  pure $ SDO.documentStorage configs docType

fleetDocConfigsAsRole :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> DP.Role -> DFO.FleetType -> m [DVC.DocumentVerificationConfig]
fleetDocConfigsAsRole merchantOpCityId role fleetType = DocConfigs.findDocConfigsOfRole merchantOpCityId role DocConfigs.All (DFO.FleetOnboarding (DFO.Fleet fleetType))

rejectDriverUdyam :: Id DP.Person -> Maybe Text -> Flow ()
rejectDriverUdyam driverId rejectReason = do
  mbTyped <- QUdyam.findByDriverId driverId
  forM_ mbTyped $ \udyam -> QUdyam.updateByPrimaryKey udyam {DUdyam.verificationStatus = Documents.INVALID, DUdyam.rejectReason = rejectReason}
  rejectCommonDocumentOfDriver driverId DVC.UDYAMCertificate rejectReason

rejectDriverLicense :: Id DP.Person -> Maybe Text -> Flow ()
rejectDriverLicense driverId rejectReason = do
  mbTyped <- QDriverLicense.findByDriverId driverId
  forM_ mbTyped $ \dl -> QDriverLicense.updateByPrimaryKey dl {DDL.verificationStatus = Documents.INVALID, DDL.rejectReason = rejectReason, DDL.rejectReasonKey = Nothing}
  rejectCommonDocumentOfDriver driverId DVC.DriverLicense rejectReason

rejectDriverAadhaar :: Id DP.Person -> Maybe Text -> Flow ()
rejectDriverAadhaar driverId rejectReason = do
  mbTyped <- QAadhaarCard.findByPrimaryKey driverId
  forM_ mbTyped $ \aadhaar -> QAadhaarCard.updateByPrimaryKey aadhaar {DAadhaar.verificationStatus = Documents.INVALID, DAadhaar.rejectReason = rejectReason}
  rejectCommonDocumentOfDriver driverId DVC.AadhaarCard rejectReason

rejectDriverPan :: Id DP.Person -> Maybe Text -> Flow ()
rejectDriverPan driverId rejectReason = do
  mbTyped <- QPan.findByDriverId driverId
  forM_ mbTyped $ \pan -> QPan.updateByPrimaryKey pan {DPan.verificationStatus = Documents.INVALID, DPan.rejectReason = rejectReason}
  rejectCommonDocumentOfDriver driverId DVC.PanCard rejectReason
  QFOI.updatePanImage Nothing Nothing driverId

rejectDriverGst :: Id DP.Person -> Maybe Text -> Flow ()
rejectDriverGst driverId rejectReason = do
  mbTyped <- QGst.findByDriverId driverId
  forM_ mbTyped $ \gst -> QGst.updateByPrimaryKey gst {DGst.verificationStatus = Documents.INVALID, DGst.rejectReason = rejectReason}
  rejectCommonDocumentOfDriver driverId DVC.GSTCertificate rejectReason
  QFOI.updateGstImage Nothing Nothing driverId

clearFleetOwnerPanOfImage :: Id DP.Person -> Id DImage.Image -> Flow ()
clearFleetOwnerPanOfImage personId imageId = do
  mbInfo <- QFOI.findByPrimaryKey personId
  whenJust mbInfo $ \(info :: DFOI.FleetOwnerInformation) ->
    when (info.panImageId == Just imageId.getId) $ QFOI.updatePanImage Nothing Nothing personId

clearFleetOwnerGstOfImage :: Id DP.Person -> Id DImage.Image -> Flow ()
clearFleetOwnerGstOfImage personId imageId = do
  mbInfo <- QFOI.findByPrimaryKey personId
  whenJust mbInfo $ \(info :: DFOI.FleetOwnerInformation) ->
    when (info.gstImageId == Just imageId.getId) $ QFOI.updateGstImage Nothing Nothing personId
