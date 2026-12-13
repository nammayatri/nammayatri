-- | Truth table for the pure One Pass coverage decision
-- (SharedLogic.Finance.PassPoints.coversQuote) — the single place both the search path and confirm
-- ask whether a term's points cover a quote, so the two cannot answer it differently.
module OnePassCoverageTests (tests) where

import qualified Domain.Types.PurchasedPass as DPurchasedPass
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import SharedLogic.Finance.PassPoints
import Test.Tasty
import Test.Tasty.HUnit

-- | One adult ticket at 40.
oneAdult :: [(HighPrecMoney, Int)]
oneAdult = [(40, 1)]

-- | Three adults at 40 — the multi-ticket case that costs three times the points.
threeAdults :: [(HighPrecMoney, Int)]
threeAdults = [(40, 3)]

-- | An adult and a child, priced differently, as a real quote's categories are.
adultAndChild :: [(HighPrecMoney, Int)]
adultAndChild = [(40, 1), (20, 1)]

noCaps :: HighPrecMoney -> [(HighPrecMoney, Int)] -> PointsCoverage
noCaps available = coversQuote available Nothing Nothing

tests :: TestTree
tests =
  testGroup
    "One Pass coverage"
    [ testGroup
        "balance"
        [ testCase "covers when the balance is ample" $
            noCaps 1000 oneAdult @?= CoversFully 40,
          testCase "covers when the balance is exactly the fare" $
            noCaps 40 oneAdult @?= CoversFully 40,
          testCase "is short by the smallest step below the fare" $
            noCaps 39.99 oneAdult @?= ShortOfPoints {available = 39.99, required = 40},
          testCase "is short with an empty purse" $
            noCaps 0 oneAdult @?= ShortOfPoints {available = 0, required = 40},
          testCase "charges once per ticket, not once per booking" $
            noCaps 1000 threeAdults @?= CoversFully 120,
          testCase "three tickets on a two-ticket balance are short" $
            noCaps 80 threeAdults @?= ShortOfPoints {available = 80, required = 120},
          testCase "sums categories priced differently" $
            noCaps 1000 adultAndChild @?= CoversFully 60
        ],
      testGroup
        "nothing to cover"
        [ testCase "no categories" $
            noCaps 1000 [] @?= NothingToCover,
          testCase "every category at zero quantity" $
            noCaps 1000 [(40, 0), (20, 0)] @?= NothingToCover
        ],
      testGroup
        "zero-quantity categories are not taken"
        [ testCase "cost no points" $
            noCaps 1000 [(40, 1), (20, 0)] @?= CoversFully 40,
          testCase "do not count against the ticket cap" $
            coversQuote 1000 Nothing (Just 1) [(40, 1), (20, 0)] @?= CoversFully 40,
          testCase "do not trip the fare cap" $
            coversQuote 1000 (Just 50) Nothing [(40, 1), (500, 0)] @?= CoversFully 40
        ],
      testGroup
        "fare cap"
        [ testCase "a ticket at the cap is covered" $
            coversQuote 1000 (Just 40) Nothing oneAdult @?= CoversFully 40,
          testCase "a ticket over the cap is refused" $
            coversQuote 1000 (Just 39) Nothing oneAdult
              @?= TicketOverFareCap {unitPrice = 40, fareCap = 39},
          testCase "the cap is per ticket, not per booking" $
            coversQuote 1000 (Just 40) Nothing threeAdults @?= CoversFully 120,
          testCase "names the offending category, not the first one" $
            coversQuote 1000 (Just 30) Nothing adultAndChild
              @?= TicketOverFareCap {unitPrice = 40, fareCap = 30}
        ],
      testGroup
        "ticket cap"
        [ testCase "a booking at the cap is covered" $
            coversQuote 1000 Nothing (Just 3) threeAdults @?= CoversFully 120,
          testCase "a booking over the cap is refused" $
            coversQuote 1000 Nothing (Just 2) threeAdults
              @?= TooManyTickets {requested = 3, ticketCap = 2},
          testCase "counts tickets across categories" $
            coversQuote 1000 Nothing (Just 1) adultAndChild
              @?= TooManyTickets {requested = 2, ticketCap = 1}
        ],
      testGroup
        "a permanent refusal is reported before a temporary one"
        [ -- Telling a rider to top up, when the pass will never cover this trip however many points
          -- they hold, is the worse of the two mistakes.
          testCase "ticket cap beats a short balance" $
            coversQuote 0 Nothing (Just 2) threeAdults
              @?= TooManyTickets {requested = 3, ticketCap = 2},
          testCase "fare cap beats a short balance" $
            coversQuote 0 (Just 39) Nothing oneAdult
              @?= TicketOverFareCap {unitPrice = 40, fareCap = 39},
          testCase "ticket cap beats the fare cap" $
            coversQuote 1000 (Just 39) (Just 2) threeAdults
              @?= TooManyTickets {requested = 3, ticketCap = 2}
        ],
      testGroup
        "multi-leg selection"
        [ testCase "sums every leg" $
            coversSelection 1000 Nothing Nothing [oneAdult, oneAdult, adultAndChild]
              @?= CoversFully 140,
          testCase "covers when the balance is exactly the selection total" $
            coversSelection 140 Nothing Nothing [oneAdult, oneAdult, adultAndChild]
              @?= CoversFully 140,
          testCase "refuses the whole selection rather than the legs that fit" $
            -- 100 would cover two of these three legs; booking a subset would strand the rider
            -- mid-journey, so the answer is the total and the rider re-picks.
            coversSelection 100 Nothing Nothing [oneAdult, oneAdult, adultAndChild]
              @?= ShortOfPoints {available = 100, required = 140},
          testCase "one leg behaves as coversQuote" $
            coversSelection 1000 Nothing Nothing [threeAdults] @?= CoversFully 120,
          testCase "an empty selection has nothing to cover" $
            coversSelection 1000 Nothing Nothing [] @?= NothingToCover,
          testCase "a selection of empty legs has nothing to cover" $
            coversSelection 1000 Nothing Nothing [[], []] @?= NothingToCover,
          testCase "an unpriced leg alongside a priced one does not block it" $
            coversSelection 1000 Nothing Nothing [oneAdult, []] @?= CoversFully 40,
          testCase "the ticket cap is per leg, not across the selection" $
            -- Three legs of two tickets each is fine under a two-ticket-per-booking cap; each leg is
            -- its own booking.
            coversSelection 1000 Nothing (Just 2) [[(40, 2)], [(40, 2)], [(40, 2)]]
              @?= CoversFully 240,
          testCase "a leg over the ticket cap fails the selection" $
            coversSelection 1000 Nothing (Just 2) [oneAdult, threeAdults]
              @?= TooManyTickets {requested = 3, ticketCap = 2},
          testCase "a leg over the fare cap fails the selection" $
            coversSelection 1000 (Just 30) Nothing [oneAdult, adultAndChild]
              @?= TicketOverFareCap {unitPrice = 40, fareCap = 30},
          testCase "a cap breach is reported even when the balance is also short" $
            -- Masking a permanent refusal behind "not enough points" would send the rider to top up
            -- for a trip the pass will never cover.
            coversSelection 0 (Just 30) Nothing [oneAdult]
              @?= TicketOverFareCap {unitPrice = 40, fareCap = 30}
        ],
      testGroup
        "spendable statuses"
        [ testCase "Active can spend" $
            isTermSpendable DPurchasedPass.Active @?= True,
          testCase "PreBooked can spend" $
            -- A term bought for a future start date still holds its points; the trip-day gate in
            -- filterCandidatesForLeg is what keeps it from being used early.
            isTermSpendable DPurchasedPass.PreBooked @?= True,
          testCase "Pending cannot spend" $
            isTermSpendable DPurchasedPass.Pending @?= False,
          testCase "PhotoPending cannot spend" $
            isTermSpendable DPurchasedPass.PhotoPending @?= False,
          testCase "Expired cannot spend" $
            isTermSpendable DPurchasedPass.Expired @?= False,
          testCase "Failed cannot spend" $
            isTermSpendable DPurchasedPass.Failed @?= False,
          testCase "no refund state can spend" $
            filter
              isTermSpendable
              [ DPurchasedPass.RefundPending,
                DPurchasedPass.RefundInitiated,
                DPurchasedPass.Refunded,
                DPurchasedPass.RefundFailed
              ]
              @?= []
        ]
    ]
