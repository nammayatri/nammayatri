{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Concurrency and state-transition regression tests for driver ride assignment (#8112).
module DriverRideConcurrencyTests (tests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Exception (SomeException, fromException, try)
import Data.Either (isLeft, isRight)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import "dynamic-offer-driver-app" Domain.Types.Person (Person)
import "mobility-core" Kernel.Types.Id (Id (..))
import "mobility-core" Kernel.Utils.Common (throwError)
import "dynamic-offer-driver-app" SharedLogic.Ride
  ( driverRideAssignLockKey,
    isDriverAvailabilityEligible,
    withDriverRideAssignmentGuard,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import "dynamic-offer-driver-app" Tools.Error (DriverQuoteError (DriverOnRide, DriverTransactionTryAgain))
import Prelude

data DriverState = DriverState
  { dsOnRide :: Bool,
    dsHasAdvance :: Bool,
    dsActiveRides :: [T.Text]
  }
  deriving (Eq, Show)

data SimStore = SimStore
  { ssLocks :: TVar (Set.Set T.Text),
    ssDrivers :: TVar (Map.Map (Id Person) DriverState)
  }

newSimStore :: IO SimStore
newSimStore = SimStore <$> newTVarIO Set.empty <*> newTVarIO Map.empty

initDriver :: SimStore -> Id Person -> IO ()
initDriver store dId =
  atomically $
    modifyTVar' (ssDrivers store) $
      Map.insert dId (DriverState False False [])

cancelAllRides :: SimStore -> Id Person -> IO ()
cancelAllRides store dId =
  atomically $
    modifyTVar' (ssDrivers store) $
      Map.insert dId (DriverState False False [])

getDriverState :: SimStore -> Id Person -> IO DriverState
getDriverState store dId = do
  m <- readTVarIO (ssDrivers store)
  pure $ Map.findWithDefault (DriverState False False []) dId m

tryAcquireSimLock :: SimStore -> T.Text -> IO Bool
tryAcquireSimLock store key =
  atomically $ do
    locks <- readTVar (ssLocks store)
    if Set.member key locks
      then pure False
      else do
        writeTVar (ssLocks store) (Set.insert key locks)
        pure True

releaseSimLock :: SimStore -> T.Text -> IO ()
releaseSimLock store key =
  atomically $ modifyTVar' (ssLocks store) (Set.delete key)

assignRideWithGuard :: SimStore -> Id Person -> T.Text -> Int -> IO (Either SomeException T.Text)
assignRideWithGuard store driverId rideId workDelayMicros =
  let lockKey = driverRideAssignLockKey driverId
   in try $
        withDriverRideAssignmentGuard
          (tryAcquireSimLock store lockKey)
          (releaseSimLock store lockKey)
          ( do
              st <- getDriverState store driverId
              let isNotOnRide = null (dsActiveRides st)
              if isDriverAvailabilityEligible False False (dsOnRide st) (dsHasAdvance st) isNotOnRide
                then pure ()
                else throwError DriverOnRide
          )
          ( do
              -- Simulate DB/KV latency inside the critical section to widen any race window.
              if workDelayMicros > 0 then threadDelay workDelayMicros else pure ()
              atomically $
                modifyTVar' (ssDrivers store) $
                  Map.adjust
                    (\st -> st {dsOnRide = True, dsActiveRides = dsActiveRides st <> [rideId]})
                    driverId
              pure rideId
          )
          driverId

runConcurrentPair :: IO a -> IO b -> IO (a, b)
runConcurrentPair actA actB = do
  barrier <- newEmptyMVar
  doneA <- newEmptyMVar
  doneB <- newEmptyMVar
  _ <- forkIO $ takeMVar barrier >> actA >>= putMVar doneA
  _ <- forkIO $ takeMVar barrier >> actB >>= putMVar doneB
  putMVar barrier ()
  putMVar barrier ()
  (,) <$> takeMVar doneA <*> takeMVar doneB

expectDriverQuoteError :: (DriverQuoteError -> Bool) -> String -> Either SomeException a -> IO ()
expectDriverQuoteError _ label (Right _) =
  assertFailure $ label <> ": expected failure, but succeeded"
expectDriverQuoteError predicate label (Left exc) =
  case fromException @DriverQuoteError exc of
    Just err | predicate err -> pure ()
    other ->
      assertFailure $ label <> ": unexpected exception: " <> show other <> " (raw: " <> show exc <> ")"

tests :: TestTree
tests =
  testGroup
    "driver ride assignment concurrency (#8112)"
    [ testCase "Test 1: normal acceptance assigns one active ride" $ do
        store <- newSimStore
        let d1 = Id "driver-1"
        initDriver store d1
        res <- assignRideWithGuard store d1 "ride-1" 0
        assertBool "normal acceptance should succeed" (isRight res)
        st <- getDriverState store d1
        dsOnRide st @?= True
        dsActiveRides st @?= ["ride-1"],
      testCase "Test 2: second ride after assignment is rejected with DriverOnRide" $ do
        store <- newSimStore
        let d1 = Id "driver-1"
        initDriver store d1
        res1 <- assignRideWithGuard store d1 "ride-1" 0
        assertBool "first ride should succeed" (isRight res1)
        res2 <- assignRideWithGuard store d1 "ride-2" 0
        expectDriverQuoteError (== DriverOnRide) "second ride while on ride" res2
        st <- getDriverState store d1
        dsActiveRides st @?= ["ride-1"],
      testCase "Test 3A: concurrent acceptance of two different requests assigns at most one ride" $ do
        let d1 = Id "driver-1"
        -- Repeat across multiple trials to exercise OS thread interleavings.
        mapM_
          ( \trial -> do
              store <- newSimStore
              initDriver store d1
              (res1, res2) <-
                runConcurrentPair
                  (assignRideWithGuard store d1 ("ride-a-" <> T.pack (show trial)) 5000)
                  (assignRideWithGuard store d1 ("ride-b-" <> T.pack (show trial)) 5000)
              let successes = length $ filter isRight [res1, res2]
              assertBool ("expected at most 1 success, got " <> show successes) (successes == 1)
              let failure = if isLeft res1 then res1 else res2
              expectDriverQuoteError
                (\e -> e == DriverOnRide || case e of DriverTransactionTryAgain _ -> True; _ -> False)
                "concurrent second request"
                failure
              st <- getDriverState store d1
              length (dsActiveRides st) @?= 1
              locks <- readTVarIO (ssLocks store)
              Set.member (driverRideAssignLockKey d1) locks @?= False
          )
          ([1 .. 15] :: [Int]),
      testCase "Test 3B: concurrent duplicate acceptance of the same ride request assigns once" $ do
        store <- newSimStore
        let d1 = Id "driver-1"
        initDriver store d1
        (res1, res2) <-
          runConcurrentPair
            (assignRideWithGuard store d1 "ride-same" 5000)
            (assignRideWithGuard store d1 "ride-same" 5000)
        length (filter isRight [res1, res2]) @?= 1
        st <- getDriverState store d1
        dsActiveRides st @?= ["ride-same"],
      testCase "Test 4: different drivers accept separate rides concurrently without contention" $ do
        store <- newSimStore
        let d1 = Id "driver-1"
            d2 = Id "driver-2"
        initDriver store d1
        initDriver store d2
        (res1, res2) <-
          runConcurrentPair
            (assignRideWithGuard store d1 "ride-d1" 5000)
            (assignRideWithGuard store d2 "ride-d2" 5000)
        assertBool "driver 1 should succeed" (isRight res1)
        assertBool "driver 2 should succeed" (isRight res2)
        st1 <- getDriverState store d1
        st2 <- getDriverState store d2
        dsActiveRides st1 @?= ["ride-d1"]
        dsActiveRides st2 @?= ["ride-d2"],
      testCase "Test 5: cancellation clears active ride and allows subsequent reassignment" $ do
        store <- newSimStore
        let d1 = Id "driver-1"
        initDriver store d1
        res1 <- assignRideWithGuard store d1 "ride-1" 0
        assertBool "initial ride should succeed" (isRight res1)
        cancelAllRides store d1
        res2 <- assignRideWithGuard store d1 "ride-2" 0
        assertBool "reassigned ride after cancel should succeed" (isRight res2)
        st <- getDriverState store d1
        dsOnRide st @?= True
        dsActiveRides st @?= ["ride-2"],
      testCase "lock is released when assignment action throws and forward-ride rules stay intact" $ do
        store <- newSimStore
        let d1 = Id "driver-1"
            lockKey = driverRideAssignLockKey d1
        initDriver store d1
        failedRes <-
          try @_ @SomeException $
            withDriverRideAssignmentGuard
              (tryAcquireSimLock store lockKey)
              (releaseSimLock store lockKey)
              (pure ())
              (throwError DriverOnRide :: IO ())
              d1
        assertBool "thrown error should propagate" (isLeft failedRes)
        locks <- readTVarIO (ssLocks store)
        Set.member lockKey locks @?= False
        -- Subsequent normal accept succeeds after lock cleanup
        res <- assignRideWithGuard store d1 "ride-after-error" 0
        assertBool "accept after failed assignment should succeed" (isRight res)
        -- Pure eligibility checks for forward-ride feature
        isDriverAvailabilityEligible True True True False False @?= True
        isDriverAvailabilityEligible True True True True False @?= False
        isDriverAvailabilityEligible False False True False False @?= False
        isDriverAvailabilityEligible False False False False False @?= False
    ]
