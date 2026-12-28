{-# LANGUAGE PackageImports #-}

module ParkingPushTests (tests) where

import "rider-app" Domain.Types.TranslationKeys (RiderPushKey (..))
import "rider-app" SharedLogic.Towing (recoveryPush)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import qualified VehicleRecovery.Domain.Types.VehicleRecovery as DVR
import Prelude

tests :: TestTree
tests =
  testGroup
    "parking recovery pushes"
    [ testCase "clamping the vehicle tells the rider" $
        recoveryPush DVR.Clamping (DVR.Requested, DVR.Unpaid) (DVR.Clamped, DVR.Unpaid) @?= Just RiderPush_Parking_Clamped,
      testCase "reaching the yard is a tow" $
        recoveryPush DVR.Towing (DVR.InTransit, DVR.Unpaid) (DVR.Delivered, DVR.Unpaid) @?= Just RiderPush_Parking_Towed,
      testCase "the steps on the way send nothing" $
        recoveryPush DVR.Towing (DVR.Assigned, DVR.Unpaid) (DVR.EnRoute, DVR.Unpaid) @?= Nothing,
      testCase "a payment and a waiver each tell the rider" $ do
        recoveryPush DVR.Clamping (DVR.Clamped, DVR.Unpaid) (DVR.Clamped, DVR.Paid) @?= Just RiderPush_Parking_Paid
        recoveryPush DVR.Clamping (DVR.Clamped, DVR.Unpaid) (DVR.Clamped, DVR.Waived) @?= Just RiderPush_Parking_Waived,
      testCase "release and cancel tell the rider" $ do
        recoveryPush DVR.Clamping (DVR.Clamped, DVR.Paid) (DVR.Closed, DVR.Paid) @?= Just RiderPush_Parking_Released
        recoveryPush DVR.Towing (DVR.Assigned, DVR.Unpaid) (DVR.Cancelled, DVR.Unpaid) @?= Just RiderPush_Parking_Cancelled,
      testCase "a write that changes neither sends nothing, so a webhook retry is quiet" $
        recoveryPush DVR.Clamping (DVR.Clamped, DVR.Paid) (DVR.Clamped, DVR.Paid) @?= Nothing,
      testCase "a breakdown recovery is not a violation" $
        recoveryPush DVR.BreakdownRecovery (DVR.InTransit, DVR.Unpaid) (DVR.Delivered, DVR.Unpaid) @?= Nothing
    ]
