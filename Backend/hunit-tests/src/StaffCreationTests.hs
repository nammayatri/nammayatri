{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Tests for the rules a caller without admin.user.write is held to when adding parking staff
-- (city manager adds area managers and marshals, an agency adds tow agents) and when changing the
-- clusters of a person. The rules are pure so they are pinned here without a database; what they
-- protect is a person getting more reach than the caller has:
--
--   * a marshal with no cluster rows sees every cluster, so cluster roles must come with clusters,
--   * an agency must only grow its own entity,
--   * an admin role must never be assignable this way.
module StaffCreationTests (tests) where

import Data.Either (isLeft)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import "lib-dashboard" Domain.Action.Dashboard.Person
  ( BulkUpsertPerson (..),
    canChangeClustersOf,
    checkClusters,
    staffRow,
  )
import qualified "lib-dashboard" Domain.Types.Role as DRole
import Kernel.Types.Id (Id (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Prelude

epoch :: UTCTime
epoch = UTCTime (fromGregorian 2026 1 1) 0

role :: Text -> DRole.DashboardAccessType -> DRole.Role
role n accessType =
  DRole.Role
    { id = Id ("id-" <> n),
      name = n,
      dashboardAccessType = accessType,
      description = "",
      accessibleRoles = [],
      isBppSyncNeeded = Nothing,
      isDisabled = Nothing,
      twoFaExempt = False,
      createdAt = epoch,
      updatedAt = epoch
    }

marshal, areaManager, towingAgent, cityManager, admin :: DRole.Role
marshal = role "PARKING_MARSHAL" DRole.DASHBOARD_USER
areaManager = role "PARKING_AREA_MANAGER" DRole.DASHBOARD_USER
towingAgent = role "TOWING_AGENT" DRole.DASHBOARD_USER
cityManager = role "PARKING_CITY_MANAGER" DRole.DASHBOARD_USER
admin = role "SOME_ADMIN" DRole.DASHBOARD_ADMIN

row :: BulkUpsertPerson
row =
  BulkUpsertPerson
    { firstName = Just "A",
      lastName = Nothing,
      mobileNumber = Just "9999999999",
      mobileCountryCode = Just "+91",
      email = Nothing,
      roleName = Nothing,
      entityId = Nothing,
      entityIds = Nothing,
      tokenNo = Nothing,
      vpa = Nothing,
      clusterIds = Nothing
    }

assertLeft :: Show a => String -> Either Text a -> IO ()
assertLeft label r = assertBool (label <> ": expected a refusal, got " <> show r) (isLeft r)

tests :: TestTree
tests =
  testGroup
    "Parking staff creation"
    [ testGroup
        "checkClusters"
        [ testCase "an empty list is refused, the person would see every cluster" $
            assertLeft "empty" (checkClusters Nothing []),
          testCase "the wildcard is refused" $
            assertLeft "wildcard" (checkClusters Nothing ["*"]),
          testCase "a cluster outside the caller's own scope is refused" $
            assertLeft "outside" (checkClusters (Just ["c1"]) ["c1", "c2"]),
          testCase "clusters inside the caller's scope pass" $
            checkClusters (Just ["c1", "c2"]) ["c2"] @?= Right (),
          testCase "an unrestricted caller may name any cluster" $
            checkClusters Nothing ["c9"] @?= Right ()
        ],
      testGroup
        "canChangeClustersOf"
        [ testCase "a marshal the caller's role manages" $
            canChangeClustersOf False [marshal.id] marshal @?= True,
          testCase "a marshal the caller's role does not manage" $
            canChangeClustersOf False [areaManager.id] marshal @?= False,
          testCase "an admin may change any cluster role" $
            canChangeClustersOf True [] areaManager @?= True,
          testCase "a city manager cannot be targeted, even when listed as manageable" $
            canChangeClustersOf False [cityManager.id] cityManager @?= False,
          testCase "an admin role cannot be targeted" $
            canChangeClustersOf True [admin.id] admin @?= False,
          testCase "a tow agent is not a cluster role" $
            canChangeClustersOf False [towingAgent.id] towingAgent @?= False
        ],
      testGroup
        "staffRow, city manager (holds no entity)"
        [ testCase "an admin-tier role is refused" $
            assertLeft "admin role" (staffRow [] Nothing row admin),
          testCase "a marshal with clusters passes" $
            case staffRow [] Nothing row {clusterIds = Just ["c1"]} marshal of
              Right p -> p.clusterIds @?= Just ["c1"]
              Left e -> assertFailure (show e),
          testCase "a marshal without clusterIds is refused" $
            assertLeft "no clusters" (staffRow [] Nothing row marshal),
          testCase "an area manager with the wildcard is refused" $
            assertLeft "wildcard" (staffRow [] Nothing row {clusterIds = Just ["*"]} areaManager),
          testCase "clusters outside a restricted caller's scope are refused" $
            assertLeft "outside" (staffRow [] (Just ["c1"]) row {clusterIds = Just ["c2"]} marshal),
          testCase "naming an entity the caller does not hold is refused" $
            assertLeft "entity" (staffRow [] Nothing row {entityId = Just "e1", clusterIds = Just ["c1"]} marshal),
          testCase "a tow agent is refused: the caller holds no entity to attach it to" $
            assertLeft "no entity" (staffRow [] Nothing row towingAgent)
        ],
      testGroup
        "staffRow, agency"
        [ testCase "a tow agent with no entity named gets the agency's only entity" $
            case staffRow ["e1"] Nothing row towingAgent of
              Right p -> p.entityIds @?= Just ["e1"]
              Left e -> assertFailure (show e),
          testCase "naming the agency's own entity passes, the legacy field folded in" $
            case staffRow ["e1"] Nothing row {entityId = Just "e1"} towingAgent of
              Right p -> (p.entityId, p.entityIds) @?= (Nothing, Just ["e1"]),
          testCase "another agency's entity is refused" $
            assertLeft "other entity" (staffRow ["e1"] Nothing row {entityIds = Just ["e9"]} towingAgent),
          testCase "an account holding several entities is refused, the agent's entity would be ambiguous" $
            assertLeft "ambiguous" (staffRow ["e1", "e2"] Nothing row {entityId = Just "e1"} towingAgent),
          testCase "one own entity and one foreign entity is refused as a whole" $
            assertLeft "mixed" (staffRow ["e1"] Nothing row {entityIds = Just ["e1", "e9"]} towingAgent),
          testCase "clusterIds on a tow agent is refused" $
            assertLeft "clusters on agent" (staffRow ["e1"] Nothing row {clusterIds = Just ["c1"]} towingAgent),
          testCase "an agency cannot add a marshal without clusters" $
            assertLeft "marshal" (staffRow ["e1"] Nothing row marshal)
        ]
    ]
