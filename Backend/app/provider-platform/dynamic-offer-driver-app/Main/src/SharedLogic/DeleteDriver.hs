{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.DeleteDriver where

import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import Environment
import qualified IssueManagement.Storage.Queries.Issue.IssueReport as QIssueReport
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified SharedLogic.DriverGovtScheme as SGovtScheme
import SharedLogic.DriverOnboarding (isFleetRole)
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Flow as OF
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import qualified SharedLogic.DriverOnboarding.UniqueFields as SUniqueFields
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.SocialLogin as SSocialLogin
import Storage.Beam.IssueManagement ()
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.AadhaarCard as QAadhaarCard
import qualified Storage.Queries.AadhaarOtpReq as AadhaarReq
import qualified Storage.Queries.AadhaarOtpVerify as AadhaarOtp
import qualified Storage.Queries.DailyStats as QDailyStats
import qualified Storage.Queries.DocumentVersionMetadata as QDocumentVersionMetadata
import qualified Storage.Queries.DriverBankAccount as QDBA
import qualified Storage.Queries.DriverGovtScheme as QDriverGovtScheme
import qualified Storage.Queries.DriverGstin as QDriverGstin
import qualified Storage.Queries.DriverIdentityInfo as QDriverIdentityInfo
import qualified Storage.Queries.DriverInformation as QDriverInfo
import qualified Storage.Queries.DriverLicense as QDriverLicense
import qualified Storage.Queries.DriverOperatorAssociation as QDriverOperatorAssociation
import qualified Storage.Queries.DriverPanCard as QPanCard
import qualified Storage.Queries.DriverQuote as QDriverQuote
import qualified Storage.Queries.DriverRCAssociation as QRCAssociation
import qualified Storage.Queries.DriverReferral as QDriverReferral
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.DriverUdyam as QDriverUdyam
import qualified Storage.Queries.EShramRegistration as QEShramRegistration
import qualified Storage.Queries.FleetDriverAssociation as QFleetDriverAssociation
import qualified Storage.Queries.FleetOperatorAssociation as QFleetOperatorAssociation
import qualified Storage.Queries.FleetOwnerInformation as QFleetOwnerInformation
import qualified Storage.Queries.FleetRCAssociation as QFleetRCAssociation
import qualified Storage.Queries.IdfyVerification as QIV
import qualified Storage.Queries.Image as QImage
import qualified Storage.Queries.MessageReport as QMessage
import qualified Storage.Queries.OperationHubRequests as QOperationHubRequests
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RegistrationToken as QR
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequestForDriver as QSearchReqForDriver
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleRegistrationCertificate as QVehicleRC
import qualified Tools.Auth as Auth
import Tools.Error
import qualified Tools.Fields as Fields

checkOperatorActiveAssociations :: Id DP.Person -> Flow ()
checkOperatorActiveAssociations personId = do
  whenM (QDriverOperatorAssociation.existsActiveByOperatorId personId.getId) $ throwError (InvalidRequest "Cannot delete operator with active driver associations")
  whenM (QFleetOperatorAssociation.existsActiveByOperatorId personId.getId) $ throwError (InvalidRequest "Cannot delete operator with active fleet associations")

deleteDriver :: ShortId DM.Merchant -> Id DP.Person -> Flow APISuccess
deleteDriver merchantShortId reqDriverId = do
  merchant <- findMerchantByShortId merchantShortId
  mbPerson <- QPerson.findById reqDriverId
  case mbPerson of
    Nothing -> do
      logTagError "deleteDriver" $ "Person does not exist at driver side with personId: " <> show reqDriverId
      return Success
    Just person -> do
      when (person.merchantId /= merchant.id) $
        throwError $ InvalidRequest "Person does not belong to this merchant"
      case person.role of
        role | isFleetRole role -> do
          transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
          SGuard.guardOnboardingAction transporterConfig SGuard.None SGuard.Delete (SGuard.TargetFleetOwner person.id)
          mbFleetOwnerInfo <- QFleetOwnerInformation.findByPrimaryKey person.id
          whenJust mbFleetOwnerInfo $ OF.removeFleetOwnerFromOnboardingCounters (transporterConfig.unifiedOnboardingFlagsRecompute == Just True) person
          QFleetOperatorAssociation.deleteByFleetOwnerId person.id.getId
          QFleetRCAssociation.deleteByFleetOwnerId person.id
          QFleetDriverAssociation.deleteByFleetOwnerId person.id.getId
          fleetRCs <- QVehicleRC.findAllByFleetOwnerId Nothing Nothing (Just person.id.getId)
          forM_ fleetRCs $ \rc -> SUniqueFields.releaseAllUniqueFieldValues rc.id.getId
          SUniqueFields.releaseAllUniqueFieldValues person.id.getId
          QVehicleRC.deleteByFleetOwnerId person.id.getId
          QAadhaarCard.deleteByPersonId person.id
          QPanCard.deleteByDriverId person.id
          QDriverGstin.deleteByDriverId person.id
          QDriverUdyam.deleteByDriverId person.id
          QDriverReferral.deleteByDriverId person.id
          QIV.deleteByPersonId person.id
          QImage.deleteByPersonId person.id
          QDocumentVersionMetadata.deleteByPersonId person.id
          QDBA.deleteById person.id
          QFleetOwnerInformation.deleteByFleetOwnerPersonId person.id
          SSocialLogin.deleteSocialIdentities person.id
          QPerson.deleteById person.id
          logTagInfo "deleteFleet : " (show reqDriverId)
        DP.DRIVER -> do
          transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
          SGuard.guardOnboardingAction transporterConfig SGuard.None SGuard.Delete (SGuard.TargetDriver person.id)
          mbUndeletableReason <- driverUndeletableReason merchant person (transporterConfig.unifiedOnboardingFlagsRecompute == Just True)
          whenJust mbUndeletableReason $ throwError . InvalidRequest
          driverInfo <- QDriverInfo.findById (cast person.id) >>= fromMaybeM DriverInfoNotFound
          OF.removeDriverFromOnboardingCounters (transporterConfig.unifiedOnboardingFlagsRecompute == Just True) transporterConfig person driverInfo
          -- this function uses tokens from db, so should be called before transaction
          Auth.clearDriverSession person.id
          -- Esq.runTransaction $ do
          QIV.deleteByPersonId person.id
          QImage.deleteByPersonId person.id
          QDocumentVersionMetadata.deleteByPersonId person.id
          QDriverLicense.deleteByDriverId person.id
          QRCAssociation.deleteByDriverId person.id
          QDriverQuote.deleteByDriverId person.id
          QSearchReqForDriver.deleteByDriverId person.id
          QFleetDriverAssociation.deleteByDriverId person.id
          QDriverOperatorAssociation.deleteByDriverId person.id
          QDriverReferral.deleteByDriverId person.id
          QOperationHubRequests.deleteByDriverId person.id
          QDriverStats.deleteById (cast person.id)
          QDailyStats.deleteAllByDriverId person.id
          QR.deleteByPersonId person.id.getId
          QVehicle.deleteById person.id
          QDriverInfo.deleteById (cast person.id)
          QMessage.deleteByPersonId person.id
          QIssueReport.deleteByPersonId (cast person.id)
          AadhaarReq.deleteByPersonId person.id
          AadhaarOtp.deleteByPersonId person.id
          QAadhaarCard.deleteByPersonId person.id
          QPanCard.deleteByDriverId person.id
          QDriverIdentityInfo.deleteByDriverId person.id
          QDBA.deleteById person.id
          SSocialLogin.deleteSocialIdentities person.id
          SUniqueFields.releaseAllUniqueFieldValues person.id.getId
          SGovtScheme.withDriverGovtSchemeLock person.id $ do
            QEShramRegistration.deleteByDriverId person.id
            QDriverGovtScheme.deleteByDriverId person.id
            QPerson.deleteById person.id
          logTagInfo "deleteDriver : " (show reqDriverId)
        DP.OPERATOR -> do
          checkOperatorActiveAssociations person.id
          QOperationHubRequests.deleteByOperatorId person.id
          QDriverOperatorAssociation.deleteByOperatorId person.id
          QFleetOperatorAssociation.deleteByOperatorId person.id
          QDriverReferral.deleteByDriverId person.id
          QIV.deleteByPersonId person.id
          QImage.deleteByPersonId person.id
          QDocumentVersionMetadata.deleteByPersonId person.id
          SSocialLogin.deleteSocialIdentities person.id
          QPerson.deleteById person.id
          logTagInfo "deleteOperator : " (show reqDriverId)
        _ -> pure ()
      return Success

driverUndeletableReason :: (EsqDBFlow m r, EncFlow m r, CacheFlow m r) => DM.Merchant -> DP.Person -> Bool -> m (Maybe Text)
driverUndeletableReason merchant driver unifiedRecompute = do
  let personId = driver.id
  hasRide <- QRide.existsByDriverId personId
  driverInformation <- QDriverInfo.findById (cast personId) >>= fromMaybeM DriverInfoNotFound
  let stillActive = driverInformation.enabled && (not unifiedRecompute || isNothing driverInformation.disabledReasonFlag)
  let reasons :: [(Text, Bool)]
      reasons =
        [ ("Driver has ride history and cannot be permanently deleted", hasRide),
          ("Driver is still active, disable the driver before deleting", stillActive),
          ("Driver can't be deleted", merchant.id /= driver.merchantId || driver.role /= DP.DRIVER)
        ]
  return $ fst <$> find snd reasons

validateDriver :: (EsqDBFlow m r, EncFlow m r, CacheFlow m r) => DM.Merchant -> DP.Person -> Bool -> m Bool
validateDriver merchant driver unifiedRecompute = isJust <$> driverUndeletableReason merchant driver unifiedRecompute
