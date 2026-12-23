{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | A rider's saved One Pass journeys: the shortcut that turns "home to office, three legs" into one
-- booking call.
--
-- Purely a convenience. Nothing validates a booking against this list — a One Pass covers any FRFS
-- quote it can afford, from a plain search as readily as from a saved journey. Treating the list as a
-- whitelist would turn it into a restriction, which is the opposite of its purpose.
--
-- Stored as one jsonb column on @purchased_pass@ rather than its own table. It is rider-mutable
-- preference data, it generalizes the @preferredSource@ / @preferredDestination@ pair already there,
-- and living on the pass (not on a purchase of it) is what lets it survive a renewal and stay
-- editable afterwards.
module Domain.Types.OnePassJourney
  ( SavedJourney (..),
    SavedJourneyLeg (..),
    maxSavedJourneys,
    maxLegsPerJourney,
    validateSavedJourneys,
    sortedLegs,
  )
where

import qualified BecknV2.FRFS.Enums as Spec
import Data.Aeson
import qualified Data.List as List
import qualified Data.Text as T
import Kernel.Prelude
import Kernel.Utils.JSON (constructorsWithSnakeCase)

data SavedJourney = SavedJourney
  { id :: Text,
    label :: Text,
    legs :: [SavedJourneyLeg]
  }
  deriving (Generic, Show, Eq, ToSchema)

-- | One leg of a saved journey.
--
-- Deliberately carries neither a route code nor a service tier. A metro stop pair can be served by
-- more than one route and a bus stop pair by many, so a saved route would be wrong as often as
-- right; and the tier a bus fare is priced at comes from the vehicle the rider actually boards,
-- while metro and subway have one tier each. Both are resolved at booking time by the instant-book
-- flow, which already derives them.
data SavedJourneyLeg = SavedJourneyLeg
  { sequenceNumber :: Int,
    fromStopCode :: Text,
    toStopCode :: Text,
    vehicleType :: Spec.VehicleCategory
  }
  deriving (Generic, Show, Eq, ToSchema)

instance FromJSON SavedJourney where
  parseJSON = genericParseJSON constructorsWithSnakeCase

instance ToJSON SavedJourney where
  toJSON = genericToJSON constructorsWithSnakeCase

instance FromJSON SavedJourneyLeg where
  parseJSON = genericParseJSON constructorsWithSnakeCase

instance ToJSON SavedJourneyLeg where
  toJSON = genericToJSON constructorsWithSnakeCase

-- | Bounds on what one rider may store. The list lives in a single jsonb column read on the pass
-- screen, so it is capped rather than left to grow without limit.
maxSavedJourneys :: Int
maxSavedJourneys = 20

maxLegsPerJourney :: Int
maxLegsPerJourney = 8

-- | What is wrong with a rider's saved journeys, if anything. Pure, so the same rules hold wherever
-- the list is written.
validateSavedJourneys :: [SavedJourney] -> Either Text [SavedJourney]
validateSavedJourneys journeys
  | length journeys > maxSavedJourneys =
    Left $ "You can save at most " <> show maxSavedJourneys <> " journeys"
  | not (null duplicateIds) =
    Left $ "Two saved journeys share the id " <> T.intercalate ", " duplicateIds
  | Just bad <- List.find (null . (.legs)) journeys =
    Left $ "Journey \"" <> bad.label <> "\" has no legs"
  | Just bad <- List.find ((> maxLegsPerJourney) . length . (.legs)) journeys =
    Left $ "Journey \"" <> bad.label <> "\" has more than " <> show maxLegsPerJourney <> " legs"
  | any (T.null . T.strip . (.label)) journeys =
    Left "A saved journey needs a name"
  | Just bad <- List.find hasDuplicateSequence journeys =
    Left $ "Journey \"" <> bad.label <> "\" has two legs with the same sequence number"
  | Just (journey, leg) <- firstBadLeg = Left (legProblem journey leg)
  | otherwise = Right journeys
  where
    ids = map (.id) journeys
    duplicateIds = List.nub [journeyId | journeyId <- ids, length (filter (== journeyId) ids) > 1]

    hasDuplicateSequence journey =
      let seqNos = map (.sequenceNumber) journey.legs
       in length (List.nub seqNos) /= length seqNos

    firstBadLeg =
      listToMaybe
        [ (journey, leg)
          | journey <- journeys,
            leg <- journey.legs,
            isJust (legProblemOf leg)
        ]

    legProblem journey leg =
      "Journey \"" <> journey.label <> "\", leg " <> show leg.sequenceNumber <> ": " <> fromMaybe "is invalid" (legProblemOf leg)

    legProblemOf :: SavedJourneyLeg -> Maybe Text
    legProblemOf leg
      | T.null (T.strip leg.fromStopCode) = Just "the starting stop is missing"
      | T.null (T.strip leg.toStopCode) = Just "the destination stop is missing"
      | T.strip leg.fromStopCode == T.strip leg.toStopCode = Just "starts and ends at the same stop"
      | otherwise = Nothing

-- | A journey's legs in travel order. The stored order is whatever the client sent, and the booking
-- flow reserves and confirms in sequence, so it is normalised on the way out rather than trusted.
sortedLegs :: SavedJourney -> [SavedJourneyLeg]
sortedLegs journey = List.sortOn (.sequenceNumber) journey.legs
