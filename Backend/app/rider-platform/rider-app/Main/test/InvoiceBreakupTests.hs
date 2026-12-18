{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Tests for invoice fare breakup selection (final RIDE vs estimated BOOKING fallback)
--   and fare policy breakup tag mapping.
module InvoiceBreakupTests (tests) where

import Data.Text (Text)
import "rider-app" Domain.Action.UI.Invoice
  ( buildBreakupPairsFromInfo,
    buildGateFeePairsFromTitles,
    invoiceBreakupItems,
    resolveInvoiceFareBreakupItems,
  )
import "rider-app" Domain.Types.FareBreakupInfo (FareBreakupInfoItem (..))
import Kernel.Types.Common (Currency (INR), HighPrecMoney)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

mkItem :: Text -> HighPrecMoney -> FareBreakupInfoItem
mkItem desc amt =
  FareBreakupInfoItem
    { description = desc,
      amount = amt,
      currency = INR
    }

expected :: Text -> HighPrecMoney -> (Text, Text)
expected title amt = (title, show amt)

tests :: TestTree
tests =
  testGroup
    "invoice fare breakup resolution"
    [ testCase "prefers RIDE breakups over stale BOOKING estimate when RIDE breakups are non-empty" $ do
        let bookingEstimate = [mkItem "BASE_FARE" 410, mkItem "SERVICE_CHARGE" 80]
            rideFinal = [mkItem "BASE_FARE" 360, mkItem "SERVICE_CHARGE" 80, mkItem "CONGESTION_CHARGE" 15]
        resolveInvoiceFareBreakupItems (Just rideFinal) (Just bookingEstimate) @?= Just rideFinal,
      testCase "falls back to BOOKING breakups when RIDE breakups are Nothing" $ do
        let bookingEstimate = [mkItem "BASE_FARE" 147, mkItem "SERVICE_CHARGE" 40]
        resolveInvoiceFareBreakupItems Nothing (Just bookingEstimate) @?= Just bookingEstimate,
      testCase "falls back to BOOKING breakups when RIDE breakups are empty list" $ do
        let bookingEstimate = [mkItem "BASE_FARE" 133, mkItem "SERVICE_CHARGE" 40]
        resolveInvoiceFareBreakupItems (Just []) (Just bookingEstimate) @?= Just bookingEstimate,
      testCase "returns Nothing when neither RIDE nor BOOKING breakups exist" $
        resolveInvoiceFareBreakupItems Nothing Nothing @?= Nothing,
      testCase "maps SUV Slabs ride breakups without dropping service charge or night charges" $ do
        let specs = invoiceBreakupItems "GST" "Ride Edit Charge"
            rideItems =
              [ mkItem "BASE_FARE" 360,
                mkItem "SERVICE_CHARGE" 80,
                mkItem "NIGHT_CHARGES" 90
              ]
        buildBreakupPairsFromInfo specs rideItems
          @?= [ expected "Base Fare" 360,
                expected "Night Shift Charge" 90,
                expected "Service Charge" 80
              ],
      testCase "maps AC Cab progressive ride breakups including separate CONGESTION_CHARGE and DEAD_KILOMETER_FARE" $ do
        let specs = invoiceBreakupItems "GST" "Ride Edit Charge"
            rideItems =
              [ mkItem "BASE_FARE" 42,
                mkItem "DISTANCE_FARE" 107.31,
                mkItem "DEAD_KILOMETER_FARE" 30,
                mkItem "CONGESTION_CHARGE" 10,
                mkItem "SERVICE_CHARGE" 40,
                mkItem "RIDE_DURATION_FARE" 12.5
              ]
        buildBreakupPairsFromInfo specs rideItems
          @?= [ expected "Base Fare" 42,
                expected "Dead Kilometer Fare" 30,
                expected "Distance Fare" 107.31,
                expected "Congestion Charge" 10,
                expected "Ride duration Fare" 12.5,
                expected "Service Charge" 40
              ],
      testCase "maps Non-AC Cab optional night, waiting, and tax charges while ignoring internal tags" $ do
        let specs = invoiceBreakupItems "GST" "Ride Edit Charge"
            rideItems =
              [ mkItem "BASE_FARE" 152,
                mkItem "SERVICE_CHARGE" 40,
                mkItem "NIGHT_SHIFT_CHARGE" 38,
                mkItem "WAITING_CHARGES" 15,
                mkItem "RIDE_FARE_TAX" 9.5,
                mkItem "RIDE_FARE_TOTAL" 254.5
              ]
        buildBreakupPairsFromInfo specs rideItems
          @?= [ expected "Base Fare" 152,
                expected "Night Shift Charge" 38,
                expected "Service Charge" 40,
                expected "Waiting Charge" 15,
                expected "GST" 9.5
              ],
      testCase "extracts only GATE_FEE prefixed charges for gate fee breakup lines" $
        buildGateFeePairsFromTitles
          [ ("GATE_FEE:Airport Pickup Fee", "50"),
            ("RIDE_FARE_TOTAL", "250"),
            ("CONGESTION_CHARGE", "10")
          ]
          @?= [("Airport Pickup Fee", "50")]
    ]
