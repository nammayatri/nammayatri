{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module ParkingFineTests (tests) where

import qualified "rider-app" API.Types.UI.ParkingBooking as API
import Data.Maybe (fromJust)
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import "rider-app" SharedLogic.Towing (isOpenStage, stageOfRecovery)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import qualified VehicleRecovery.Domain.Types.VehicleRecovery as DVR
import Prelude

t :: String -> UTCTime
t = fromJust . iso8601ParseM

recovery :: DVR.RecoveryStatus -> DVR.RecoveryPaymentStatus -> DVR.VehicleRecovery
recovery status paymentStatus =
  DVR.VehicleRecovery
    { id = "r1",
      recoveryType = DVR.Clamping,
      sourceType = DVR.ViolationRequest,
      sourceId = "v1",
      ticketPlaceId = Just "p1",
      vehicleNumber = "TN01AB1234",
      vehicleType = Nothing,
      pickupLat = Nothing,
      pickupLon = Nothing,
      destinationName = Nothing,
      destinationLat = Nothing,
      destinationLon = Nothing,
      status = status,
      agencyId = Nothing,
      acceptedAt = Nothing,
      assignedBy = Nothing,
      agentId = Nothing,
      truckRegistration = Nothing,
      assignedAt = Nothing,
      deliveredAt = Nothing,
      closedAt = Nothing,
      cancelledAt = Nothing,
      cancelReason = Nothing,
      towingFee = 0,
      storageFeePerDay = 0,
      parkingFine = 200,
      totalFee = 200,
      paymentStatus = paymentStatus,
      paymentOrderId = Nothing,
      cashReceivedBy = Nothing,
      cashReceivedAt = Nothing,
      paidAt = Nothing,
      receiptNumber = Nothing,
      waivedBy = Nothing,
      waiveReason = Nothing,
      photos = [],
      releasedToName = Nothing,
      releasedToIdType = Nothing,
      releasedToRelation = Nothing,
      releasedToPhoneEncrypted = Nothing,
      releasedToPhoneHash = Nothing,
      releasedToIdNumberEncrypted = Nothing,
      releasedToIdNumberHash = Nothing,
      merchantId = "m1",
      merchantOperatingCityId = "c1",
      createdAt = t "2026-12-22T10:30:00Z",
      updatedAt = t "2026-12-22T10:30:00Z"
    }

tests :: TestTree
tests =
  testGroup
    "ParkingFine"
    [ testCase "clamping stages" $
        map
          (stageOfRecovery . uncurry recovery)
          [ (DVR.Requested, DVR.Unpaid),
            (DVR.Clamped, DVR.Unpaid),
            (DVR.Clamped, DVR.Paid),
            (DVR.Clamped, DVR.Waived),
            (DVR.Closed, DVR.Paid),
            (DVR.Cancelled, DVR.Unpaid)
          ]
          @?= [Just API.Approved, Just API.Clamped, Just API.Paid, Just API.Waived, Just API.Closed, Nothing],
      testCase "towing stages follow the status until the fee is paid" $
        map (stageOfRecovery . (`recovery` DVR.Unpaid)) [DVR.Accepted, DVR.Assigned, DVR.EnRoute, DVR.OnSite, DVR.InTransit, DVR.Delivered]
          @?= map Just [API.Approved, API.Assigned, API.EnRoute, API.OnSite, API.InTransit, API.Delivered],
      testCase "a violation is open until it is rejected, warned, settled or released" $
        map isOpenStage [API.Requested, API.Approved, API.Clamped, API.Delivered, API.Rejected, API.Warned, API.Waived, API.Paid, API.Closed]
          @?= [True, True, True, True, False, False, False, False, False]
    ]
