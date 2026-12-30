module KaalChakraJobs (kaalChakraJobsTests) where

import qualified Data.Aeson as A
import Data.IORef (modifyIORef, newIORef, readIORef)
import Kernel.Prelude
import Kernel.Utils.Common
import Lib.Yudhishthira.Event.KaalChakra.Internal (BatchFailures (..), emptyPageMeansFinished, ruleUsesQueries, runEachWithRetries, shouldFailBatch)
import Lib.Yudhishthira.Event.KaalChakra.Jobs (getNextChakraTime, getUpdateTagsRetryDelay)
import qualified Lib.Yudhishthira.Types as LYT
import Test.Tasty
import Test.Tasty.HUnit

kaalChakraJobsTests :: TestTree
kaalChakraJobsTests =
  testGroup
    "Kaal chakra job tests"
    [ getNextChakraTimeTest,
      shouldFailBatchTest,
      updateTagsRetryDelayTest,
      failedQueryRetryTest,
      ruleUsesQueriesTest,
      emptyPageMeansFinishedTest
    ]

emptyPageMeansFinishedTest :: TestTree
emptyPageMeansFinishedTest =
  testCase "Only a query that pages over its final rows can finish early" $ do
    check "pages at the end" "SELECT driver_id AS userId FROM ride WHERE {usersSetCondition} ORDER BY driver_id LIMIT {limit} OFFSET {offset}" True
    check "other spacing, lower case and a semicolon" "select driver_id as userId from ride\n  limit {limit}\n  offset {offset} ;\n" True
    check "pages in a subquery" "SELECT userId FROM (SELECT driver_id AS userId FROM ride LIMIT {limit} OFFSET {offset}) WHERE userId != ''" False
    check "pages in a subquery and at the end" "SELECT userId FROM (SELECT driver_id AS userId FROM ride LIMIT {limit} OFFSET {offset}) LIMIT {limit} OFFSET {offset}" False
    check "union" "SELECT 1 AS userId UNION ALL SELECT 2 AS userId LIMIT {limit} OFFSET {offset}" False
  where
    check caseName queryText expected = assertEqual caseName expected $ emptyPageMeansFinished queryText

failedQueryRetryTest :: TestTree
failedQueryRetryTest =
  testCase "A failed query is tried again only after the others" $ do
    check "works on the second try" [1] [("q2", 1)] (["q1", "q3", "q2"], [], ["q1", "q2", "q3", "wait 1", "q2"])
    check "never works" [1, 2] [("q2", 5)] (["q1", "q3"], ["q2"], ["q1", "q2", "q3", "wait 1", "q2", "wait 2", "q2"])
    check "nothing fails" [1, 2] [] (["q1", "q2", "q3"], [], ["q1", "q2", "q3"])
  where
    -- failTimes: how many times a query fails before it works
    check :: String -> [Int] -> [(Text, Int)] -> ([Text], [Text], [Text]) -> IO ()
    check caseName delays failTimes expected = do
      stepsRef <- newIORef []
      let addStep step = modifyIORef stepsRef (<> [step])
          runQuery query = do
            earlierTries <- length . filter (== query) <$> readIORef stepsRef
            addStep query
            pure $ if earlierTries < fromMaybe 0 (lookup query failTimes) then Left () else Right query
      (results, failures) <- runEachWithRetries (\delay -> addStep $ "wait " <> show delay) delays runQuery ["q1", "q2", "q3"]
      steps <- readIORef stepsRef
      assertEqual caseName expected (results, fst <$> failures, steps)

ruleUsesQueriesTest :: TestTree
ruleUsesQueriesTest =
  testCase "Finds the tags whose rule uses a failed query" $ do
    check "uses the query" (rule "rating.total") True
    check "uses the whole query result" (rule "rating") True
    check "uses another query" (rule "rides.total") False
    check "another query whose name starts the same" (rule "rating_old.total") False
    check "with a default value" (A.object ["var" A..= [A.String "rating.total", A.Number 0]]) True
    check "another query with a default value" (A.object ["var" A..= [A.String "rides.total", A.Number 0]]) False
    check "computed name" (A.object ["var" A..= rule "rides.total"]) True
    check "all data at once" (A.object ["var" A..= A.String ""]) True
    assertEqual "no failed queries" False $ ruleUsesQueries [] (rule "rating.total")
  where
    rule name = A.object ["if" A..= [A.object [">=" A..= [A.object ["var" A..= A.String name], A.Number 5]], A.String "high", A.String "low"]]
    check caseName tagRule expected = assertEqual caseName expected $ ruleUsesQueries ["rating"] tagRule

shouldFailBatchTest :: TestTree
shouldFailBatchTest =
  testCase "Update tags batch fails only when many users fail" $ do
    check "one user of 1000" 1000 1 1 False
    check "one broken user in a small last batch" 3 1 1 False
    check "the only user of the last batch" 1 1 1 False
    check "every user of a small batch" 3 3 3 True
    check "exactly 10%" 1000 100 1 False
    check "more than 10%" 1000 101 1 True
    check "200 of 1000" 1000 200 1 True
    check "19 in a row" 1000 19 19 False
    check "20 in a row" 1000 20 20 True
  where
    check caseName totalUsers failed inARow expected =
      assertEqual caseName expected $ shouldFailBatch totalUsers BatchFailures {failedUsers = failed, failedInARow = inARow}

updateTagsRetryDelayTest :: TestTree
updateTagsRetryDelayTest =
  testCase "Update tags retry waits longer each time" $
    map getUpdateTagsRetryDelay [1, 2, 3, 4, 5] @?= [10, 30, 120, 300, 300]

data NextJobTestCase = NextJobTestCase
  { startTime :: Maybe String,
    finishTime :: String,
    dailyTime :: String,
    weeklyTime :: String,
    monthlyTime :: String,
    quarterlyTime :: String,
    message :: String
  }

nextJobTestCases :: [NextJobTestCase]
nextJobTestCases = do
  let dayTime = " 10:30:00 UTC"
      baseTime = "2025-02-11" <> dayTime
      mkTest finishTime d w m q = NextJobTestCase (Just baseTime) finishTime (d <> dayTime) (w <> dayTime) (m <> dayTime) (q <> dayTime)
      mkDefaultTest finishTime d w m q = NextJobTestCase Nothing finishTime (d <> " 19:30:00 UTC") (w <> " 20:30:00 UTC") (m <> " 21:30:00 UTC") (q <> " 22:30:00 UTC")
  [ mkTest "2025-02-11 20:05:00 UTC" "2025-02-12" "2025-02-18" "2025-03-13" "2025-05-12" "normal case",
    mkTest "2025-02-12 00:05:00 UTC" "2025-02-12" "2025-02-18" "2025-03-13" "2025-05-12" "next day case",
    mkTest "2025-02-11 10:30:00 UTC" "2025-02-12" "2025-02-18" "2025-03-13" "2025-05-12" "edge case",
    mkTest "2025-02-12 00:00:00 UTC" "2025-02-12" "2025-02-18" "2025-03-13" "2025-05-12" "edge case2",
    mkTest "2025-02-12 10:30:00 UTC" "2025-02-13" "2025-02-18" "2025-03-13" "2025-05-12" "edge case3",
    mkTest "2025-03-11 20:00:10 UTC" "2025-03-12" "2025-03-12" "2025-03-13" "2025-05-12" "many days case",
    mkTest "2025-02-10 20:30:00 UTC" "2025-02-12" "2025-02-18" "2025-03-13" "2025-05-12" "impossible case",
    mkDefaultTest "2025-02-11 23:05:00 UTC" "2025-02-12" "2025-02-18" "2025-03-13" "2025-05-12" "default normal case",
    mkDefaultTest "2025-02-11 21:05:00 UTC" "2025-02-12" "2025-02-18" "2025-03-12" "2025-05-11" "default next day case1",
    mkDefaultTest "2025-02-12 00:05:00 UTC" "2025-02-12" "2025-02-18" "2025-03-13" "2025-05-12" "default next day case2"
    ]

getNextChakraTimeTest :: TestTree
getNextChakraTimeTest = do
  testCase "Get next kaal-chakra time test" $ do
    forM_ nextJobTestCases \nextJobTestCase -> do
      startTime <- forM nextJobTestCase.startTime parseTime
      finishTime <- parseTime nextJobTestCase.finishTime
      assertEqual ("Daily job: " <> nextJobTestCase.message) (show $ getNextChakraTime startTime finishTime LYT.Daily) nextJobTestCase.dailyTime
      assertEqual ("Weekly job: " <> nextJobTestCase.message) (show $ getNextChakraTime startTime finishTime LYT.Weekly) nextJobTestCase.weeklyTime
      assertEqual ("Monthly job: " <> nextJobTestCase.message) (show $ getNextChakraTime startTime finishTime LYT.Monthly) nextJobTestCase.monthlyTime
      assertEqual ("Quarterly job: " <> nextJobTestCase.message) (show $ getNextChakraTime startTime finishTime LYT.Quarterly) nextJobTestCase.quarterlyTime

parseTime :: String -> IO UTCTime
parseTime str = maybe (assertFailure $ "Couldn't parse UTCTime: " <> str) pure (readMaybe str)
