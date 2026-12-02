{-# OPTIONS_GHC -Wwarn=unused-imports #-}

module Domain.Action.UI.FleetOwnerList (getFleetOwnerList) where

import qualified API.Types.UI.FleetOwnerList as API
import Control.Monad.Extra (mapMaybeM)
import qualified Dashboard.Common.Driver as CommonDriver
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import qualified Domain.Types.FleetOwnerInformation as FOI
import qualified Domain.Types.FleetOwnership as FOI
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person as Person
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Encryption (decrypt)
import qualified Kernel.Prelude
import qualified Kernel.Types.Id as Id
import Servant
import qualified Storage.Queries.FleetOwnerInformation as QFleetOwnerInfo
import qualified Storage.Queries.OnboardingList.FleetList as QFleetList
import qualified Storage.Queries.PersonExtra as QPerson
import Tools.Auth

getFleetOwnerList ::
  ( ( Kernel.Prelude.Maybe (Id.Id Person.Person),
      Id.Id Domain.Types.Merchant.Merchant,
      Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Kernel.Prelude.Maybe CommonDriver.ApprovalStatusFilter ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe FOI.FleetType ->
    Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
    Kernel.Prelude.Maybe FOI.VehicleOwnership ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Environment.Flow [API.FleetOwnerListItem]
  )
getFleetOwnerList (_mbPersonId, _, defaultOpCityId) mbApprovalStatus mbBlocked mbEnabled mbFleetType mbFromDate mbLimit mbSearchString mbOffset mbOnlyEnabled mbToDate mbVehicleOwnership mbVerified = do
  let normalizedLimit = Just $ clampLimit $ fromMaybe 10 mbLimit
      normalizedOffset = Just $ max 0 $ fromMaybe 0 mbOffset
      targetOpCity = defaultOpCityId
      mbApprovalFilter = approvalStatusToFilter <$> mbApprovalStatus
      mbEnabledEffective = maybe mbOnlyEnabled Just mbEnabled
      -- fleetType and vehicleOwnership narrow the same column: keep the fleet types matching both.
      mbFleetTypes =
        if isNothing mbFleetType && isNothing mbVehicleOwnership
          then Nothing -- no fleet-type filter
          else Just [ft | ft <- [minBound .. maxBound], maybe True (== ft) mbFleetType, maybe True (== FOI.vehicleOwnershipOf ft) mbVehicleOwnership]
  fleetOwnersWithPersons <- QFleetList.findFleetOwners targetOpCity mbFleetTypes mbFromDate mbSearchString mbBlocked mbToDate normalizedLimit normalizedOffset mbVerified mbApprovalFilter mbEnabledEffective
  let personMap = HM.fromList $ (\(_, p) -> (p.id, p)) <$> fleetOwnersWithPersons
  mapMaybeM (toApiItem personMap targetOpCity) (fst <$> fleetOwnersWithPersons)
  where
    clampLimit :: Int -> Int
    clampLimit = max 1 . min 50
    toApiItem personMap fallbackOpCityId fleetOwnerInfo = do
      case HM.lookup fleetOwnerInfo.fleetOwnerPersonId personMap of
        Nothing -> pure Nothing
        Just person -> do
          mobileNumber <- mapM decrypt person.mobileNumber
          let merchantOpCityId = fromMaybe fallbackOpCityId fleetOwnerInfo.merchantOperatingCityId
          pure $
            Just $
              API.FleetOwnerListItem
                { fleetOwnerId = fleetOwnerInfo.fleetOwnerPersonId,
                  fleetOwnerName = personName person,
                  merchantId = fleetOwnerInfo.merchantId,
                  merchantOperatingCityId = merchantOpCityId,
                  fleetType = fleetOwnerInfo.fleetType,
                  vehicleOwnership = Just (FOI.vehicleOwnershipOf fleetOwnerInfo.fleetType),
                  enabled = fleetOwnerInfo.enabled,
                  verified = fleetOwnerInfo.verified,
                  approved = fleetOwnerInfo.approved,
                  blocked = fleetOwnerInfo.blocked,
                  isEligibleForSubscription = fleetOwnerInfo.isEligibleForSubscription,
                  address = fleetOwnerInfo.stripeAddress,
                  fleetName = fleetOwnerInfo.fleetName,
                  mobileNumber = mobileNumber,
                  mobileCountryCode = person.mobileCountryCode,
                  email = person.email,
                  disabledReasonFlag = fleetOwnerInfo.disabledReasonFlag,
                  createdAt = Just fleetOwnerInfo.createdAt,
                  docsVerificationStatusUpdatedAt = fromMaybe fleetOwnerInfo.createdAt fleetOwnerInfo.docsVerificationStatusUpdatedAt
                }

    personName person@Person.Person {..} =
      let parts = filter (not . T.null) $ catMaybes [Just firstName, middleName, lastName]
       in if null parts then Id.getId person.id else T.intercalate " " parts

    approvalStatusToFilter :: CommonDriver.ApprovalStatusFilter -> Maybe Bool
    approvalStatusToFilter CommonDriver.ApprovedOnly = Just True
    approvalStatusToFilter CommonDriver.RejectedOnly = Just False
    approvalStatusToFilter CommonDriver.PendingOnly = Nothing
