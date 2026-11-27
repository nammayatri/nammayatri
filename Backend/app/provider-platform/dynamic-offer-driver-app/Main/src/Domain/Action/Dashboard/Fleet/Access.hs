{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Fleet.Access
  ( FleetOwnerInfo (..),
    checkRequestorAccessToFleet,
    checkRequestorAccessToBankAccountPerson,
  )
where

import qualified Domain.Action.Dashboard.Common as DCommon
import qualified Domain.Types.FleetOperatorAssociation as Fields
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.Person as DP
import qualified "lib-dashboard" Domain.Types.Person as DDashPerson
import Environment
import Kernel.Beam.Functions as B
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import "lib-dashboard" Storage.Beam.SchemaInstances ()
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.FleetOperatorAssociation as QFleetOperatorAssociation
import qualified Storage.Queries.Person as QP
import qualified "lib-dashboard" Storage.Queries.Person as QDashPerson
import Tools.Error

data FleetOwnerInfo = FleetOwnerInfo
  { fleetOwner :: DP.Person,
    mbOperator :: Maybe DP.Person
  }

checkRequestorAccessToFleet ::
  Bool ->
  Maybe Text ->
  Text ->
  Flow FleetOwnerInfo
checkRequestorAccessToFleet allowOtherRoles mbRequestorId fleetOwnerId = do
  fleetOwner <- B.runInReplica $ QP.findById (Id fleetOwnerId :: Id DP.Person) >>= fromMaybeM (FleetOwnerNotFound fleetOwnerId)
  unless (DCommon.checkFleetOwnerRole fleetOwner.role) $
    throwError (InvalidRequest "Invalid fleet owner")
  case mbRequestorId of
    Nothing -> pure $ FleetOwnerInfo {fleetOwner, mbOperator = Nothing} -- old flow
    Just requestorId -> do
      -- new flow
      mbRequestor <- B.runInReplica $ QP.findById (Id requestorId :: Id DP.Person)
      case mbRequestor of
        Nothing -> do
          -- No driver-app record. Only a known dashboard person who is not a fleet owner, an admin who is
          -- authorised by capability, passes. An id nobody holds, or a fleet owner's, is refused: it used to
          -- pass, so a requestor id the caller could choose was enough to reach any fleet.
          mbDashboardPerson <- runInDashboardDb $ QDashPerson.findById (Id requestorId :: Id DDashPerson.Person)
          unless (maybe False (not . DDashPerson.isFleetOwner) mbDashboardPerson) $ throwError AccessDenied
          pure $ FleetOwnerInfo {fleetOwner, mbOperator = Nothing}
        Just requestor -> do
          case requestor.role of
            role | DCommon.checkFleetOwnerRole role -> do
              unless (fleetOwner.id == requestor.id) $
                throwError (InvalidRequest "Invalid fleet owner")
              pure $ FleetOwnerInfo {fleetOwner, mbOperator = Nothing}
            DP.OPERATOR -> do
              association <-
                QFleetOperatorAssociation.findByFleetIdAndOperatorId fleetOwner.id.getId requestor.id.getId True
                  >>= fromMaybeM (InvalidRequest "FleetOperatorAssociation does not exist") -- TODO add error codes
              whenJust association.associatedTill $ \associatedTill -> do
                now <- getCurrentTime
                when (now > associatedTill) $
                  throwError (InvalidRequest "FleetOperatorAssociation expired")
              pure $ FleetOwnerInfo {fleetOwner, mbOperator = Just requestor}
            DP.ADMIN -> pure $ FleetOwnerInfo {fleetOwner, mbOperator = Nothing}
            _ -> if allowOtherRoles then pure $ FleetOwnerInfo {fleetOwner, mbOperator = Nothing} else throwError AccessDenied

checkRequestorAccessToBankAccountPerson :: Maybe Text -> Text -> Flow (Maybe DP.Person)
checkRequestorAccessToBankAccountPerson mbRequestorId targetId = do
  mbTarget <- B.runInReplica $ QP.findById (Id targetId :: Id DP.Person)
  mbRequestor <- maybe (pure Nothing) (\requestorId -> B.runInReplica $ QP.findById (Id requestorId :: Id DP.Person)) mbRequestorId
  case mbRequestor of
    Nothing -> pure mbTarget
    Just requestor -> case requestor.role of
      DP.ADMIN -> pure mbTarget
      DP.DRIVER -> do
        unless (Just targetId == mbRequestorId) $ throwError AccessDenied
        pure mbTarget
      _ -> do
        handlesTarget <- maybe (pure False) (handlesBankAccountOf requestor) mbTarget
        if handlesTarget
          then pure mbTarget
          else Just . (.fleetOwner) <$> checkRequestorAccessToFleet False mbRequestorId targetId
  where
    -- A fleet whose drivers run their own company (DriverOwned, e.g. a rental fleet) can do the bank account setup of a driver in it on their behalf.
    handlesBankAccountOf :: DP.Person -> DP.Person -> Flow Bool
    handlesBankAccountOf requestor target
      | DCommon.checkFleetOwnerRole requestor.role && target.role == DP.DRIVER = do
        companyOwnership <- QFDA.fleetCompanyOwnership requestor.id
        if companyOwnership == DFO.DriverOwned
          then isJust <$> QFDA.findByDriverIdAndFleetOwnerId target.id requestor.id.getId True
          else pure False
      | otherwise = pure False
