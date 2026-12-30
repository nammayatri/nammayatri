{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | What a driver may report from in-app navigation (@POST /ui/navigation/issue@): the checks before it is kept.
module NavigationIssueTests (tests) where

import qualified Data.Text as T
import "dynamic-offer-driver-app" Domain.Action.UI.Route (NavigationIssueReq (..), navigationIssueErrors)
import "dynamic-offer-driver-app" Domain.Types.NavigationSdkIssue (NavigationSdkIssueType (..))
import "mobility-core" Kernel.External.Maps.Types (LatLong (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "navigation issue"
    [ testCase "a road issue with where the driver was, the road, its segments and the route ahead is kept" $
        navigationIssueErrors roadIssue @?= [],
      testCase "a road issue without any position is still kept" $
        navigationIssueErrors roadIssue {location = Nothing, segments = Nothing, routeGeometry = Nothing, roadName = Nothing} @?= [],
      testCase "written feedback needs a description" $ do
        navigationIssueErrors (feedback Nothing) @?= ["description is needed for written feedback"]
        navigationIssueErrors (feedback (Just "   ")) @?= ["description is needed for written feedback"]
        navigationIssueErrors (feedback (Just "The voice said left at a right turn")) @?= [],
      testCase "a description longer than is kept is refused" $
        navigationIssueErrors (feedback (Just (T.replicate 1001 "a"))) @?= ["description is too long"],
      testCase "a position off the globe is refused" $
        navigationIssueErrors roadIssue {location = Just (LatLong 120 77.6)} @?= ["location is not a valid position"],
      testCase "too many or too long segments are refused" $ do
        navigationIssueErrors roadIssue {segments = Just (replicate 51 "1-2")} @?= ["segments are too many or too long"]
        navigationIssueErrors roadIssue {segments = Just [T.replicate 51 "1"]} @?= ["segments are too many or too long"],
      testCase "a route longer than is kept is refused" $
        navigationIssueErrors roadIssue {routeGeometry = Just (T.replicate 20001 "a")} @?= ["routeGeometry is too long"]
    ]

roadIssue :: NavigationIssueReq
roadIssue =
  NavigationIssueReq
    { issueType = ROAD_ISSUE,
      rideId = Nothing,
      description = Nothing,
      roadName = Just "Thavarekere Main Road",
      location = Just (LatLong 12.93 77.61),
      segments = Just ["101-102", "102-103"],
      routeGeometry = Just "_p~iF~ps|U_ulLnnqC"
    }

feedback :: Maybe T.Text -> NavigationIssueReq
feedback text = roadIssue {issueType = WRITTEN_FEEDBACK, description = text}
