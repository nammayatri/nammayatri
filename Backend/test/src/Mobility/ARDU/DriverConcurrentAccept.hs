{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Mobility.ARDU.DriverConcurrentAccept where

import Common
import Control.Concurrent.Async (concurrently)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import "dynamic-offer-driver-app" Domain.Types.Common (SearchRequestForDriverResponse (Accept))
import EulerHS.Prelude
import HSpec
import qualified Mobility.ARDU.APICalls as API
import Mobility.ARDU.Fixtures
import qualified Mobility.ARDU.Utils as Utils
import Mobility.AppBackend.Fixtures
import Mobility.Fixtures.Routes
import Network.HTTP.Types.Status (statusCode)
import Servant.Client (ClientError (FailureResponse), responseBody, responseStatusCode)
import qualified "dynamic-offer-driver-app" Storage.Queries.DriverQuote as QDrQuote
import qualified "dynamic-offer-driver-app" Storage.Queries.Ride as TQRide
import Utils

spec :: Spec
spec = do
  clients <- runIO $ mkMobilityClients getAppBaseUrl API.getDriverOfferBppBaseUrl
  describe "Driver ride acceptance concurrency (#8112)" $
    beforeAndAfter_
      ( do
          mapM_ Utils.resetDriver [arduDriver1, arduDriver2]
          Utils.resetCustomer appRegistrationToken
          Utils.resetCustomer appRegistrationToken2
      )
      $ do
        it "Test 1 & 2: single driver accepts one ride and is rejected on a second active ride" $
          secondRideAfterAssignmentRejected clients
        it "Test 3A: concurrent acceptance of two different ride requests assigns at most one ride" $
          concurrentDifferentRequestsSameDriver clients
        it "Test 3B: concurrent duplicate acceptance of the same ride request assigns at most one ride" $
          concurrentSameRequestSameDriver clients
        it "Test 4: different drivers accept separate ride requests concurrently" $
          concurrentDifferentDrivers clients
        it "Test 5: driver can accept a subsequent ride after cancellation" $
          cancellationAllowsSubsequentAccept clients

secondRideAfterAssignmentRejected :: ClientEnvs -> IO ()
secondRideAfterAssignmentRejected clients = withBecknClients clients $ do
  let (origin, _, searchReq') = karnatakaSearchReq
  Utils.setupDriver arduDriver1 origin

  scRes <- Utils.search'Confirm appRegistrationToken arduDriver1 searchReq'

  -- A second rider request must be rejected while the driver already has an active ride.
  Utils.setupDriver arduDriver2 origin
  quoteId2 <- Utils.search'Select appRegistrationToken2 searchReq'
  (searchReqForDriver2 :| _) <- Utils.getNearbySearchRequestForDriver arduDriver1 quoteId2

  eithRes <- Utils.respondQuoteEither arduDriver1 defaultAllowedDriverFee searchReqForDriver2.searchTryId Accept
  shouldReturnErrorCode "error: driver is already on ride" "DRIVER_ON_RIDE" eithRes

  activeRides <- liftIO $ runARDUFlow "verify single active ride" $ TQRide.findAllByDriverId (cast arduDriver1.driverId) Nothing Nothing (Just True) Nothing Nothing Nothing
  length activeRides `shouldBe` 1

  Utils.cancelRideByDriver arduDriver1 scRes.bapBookingId scRes.ride

concurrentDifferentRequestsSameDriver :: ClientEnvs -> IO ()
concurrentDifferentRequestsSameDriver clients = withBecknClients clients $ do
  let (origin, _, searchReq') = karnatakaSearchReq
  Utils.setupDriver arduDriver1 origin

  quoteId1 <- Utils.search'Select appRegistrationToken searchReq'
  quoteId2 <- Utils.search'Select appRegistrationToken2 searchReq'

  (searchReqForDriver1 :| _) <- Utils.getNearbySearchRequestForDriver arduDriver1 quoteId1
  (searchReqForDriver2 :| _) <- Utils.getNearbySearchRequestForDriver arduDriver1 quoteId2

  (res1, res2) <-
    liftIO $
      concurrently
        (withBecknClients clients $ Utils.respondQuoteEither arduDriver1 defaultAllowedDriverFee searchReqForDriver1.searchTryId Accept)
        (withBecknClients clients $ Utils.respondQuoteEither arduDriver1 defaultAllowedDriverFee searchReqForDriver2.searchTryId Accept)

  let successCount = length $ filter isRight [res1, res2]
  successCount `shouldSatisfy` (<= 1)
  successCount `shouldBe` 1

  let failedRes = if isLeft res1 then res1 else res2
  verifyConcurrentRejectError failedRes

  activeRides <- liftIO $ runARDUFlow "verify at most one active ride" $ TQRide.findAllByDriverId (cast arduDriver1.driverId) Nothing Nothing (Just True) Nothing Nothing Nothing
  length activeRides `shouldSatisfy` (<= 1)

  activeQuotes <- liftIO $ runARDUFlow "verify at most one active quote" $ QDrQuote.findActiveQuotesByDriverId (cast arduDriver1.driverId) 99999
  length activeQuotes `shouldSatisfy` (<= 1)

  void $ liftIO $ runARDUFlow "cleanup active quote 1" $ QDrQuote.setInactiveBySTId searchReqForDriver1.searchTryId
  void $ liftIO $ runARDUFlow "cleanup active quote 2" $ QDrQuote.setInactiveBySTId searchReqForDriver2.searchTryId

concurrentSameRequestSameDriver :: ClientEnvs -> IO ()
concurrentSameRequestSameDriver clients = withBecknClients clients $ do
  let (origin, _, searchReq') = karnatakaSearchReq
  Utils.setupDriver arduDriver1 origin

  quoteId1 <- Utils.search'Select appRegistrationToken searchReq'
  (searchReqForDriver1 :| _) <- Utils.getNearbySearchRequestForDriver arduDriver1 quoteId1

  (res1, res2) <-
    liftIO $
      concurrently
        (withBecknClients clients $ Utils.respondQuoteEither arduDriver1 defaultAllowedDriverFee searchReqForDriver1.searchTryId Accept)
        (withBecknClients clients $ Utils.respondQuoteEither arduDriver1 defaultAllowedDriverFee searchReqForDriver1.searchTryId Accept)

  length (filter isRight [res1, res2]) `shouldBe` 1
  let failedRes = if isLeft res1 then res1 else res2
  verifyConcurrentRejectError failedRes

  activeRides <- liftIO $ runARDUFlow "verify at most one active ride" $ TQRide.findAllByDriverId (cast arduDriver1.driverId) Nothing Nothing (Just True) Nothing Nothing Nothing
  length activeRides `shouldSatisfy` (<= 1)

  activeQuotes <- liftIO $ runARDUFlow "verify at most one active quote" $ QDrQuote.findActiveQuotesByDriverId (cast arduDriver1.driverId) 99999
  length activeQuotes `shouldSatisfy` (<= 1)

  void $ liftIO $ runARDUFlow "cleanup active quote" $ QDrQuote.setInactiveBySTId searchReqForDriver1.searchTryId

concurrentDifferentDrivers :: ClientEnvs -> IO ()
concurrentDifferentDrivers clients = withBecknClients clients $ do
  let (origin, _, searchReq') = karnatakaSearchReq
  Utils.setupDriver arduDriver1 origin
  Utils.setupDriver arduDriver2 origin

  quoteId1 <- Utils.search'Select appRegistrationToken searchReq'
  quoteId2 <- Utils.search'Select appRegistrationToken2 searchReq'

  (searchReqForDriver1 :| _) <- Utils.getNearbySearchRequestForDriver arduDriver1 quoteId1
  (searchReqForDriver2 :| _) <- Utils.getNearbySearchRequestForDriver arduDriver2 quoteId2

  (res1, res2) <-
    liftIO $
      concurrently
        (withBecknClients clients $ Utils.respondQuoteEither arduDriver1 defaultAllowedDriverFee searchReqForDriver1.searchTryId Accept)
        (withBecknClients clients $ Utils.respondQuoteEither arduDriver2 defaultAllowedDriverFee searchReqForDriver2.searchTryId Accept)

  res1 `shouldSatisfy` isRight
  res2 `shouldSatisfy` isRight

  void $ liftIO $ runARDUFlow "cleanup driver 1 quote" $ QDrQuote.setInactiveBySTId searchReqForDriver1.searchTryId
  void $ liftIO $ runARDUFlow "cleanup driver 2 quote" $ QDrQuote.setInactiveBySTId searchReqForDriver2.searchTryId

cancellationAllowsSubsequentAccept :: ClientEnvs -> IO ()
cancellationAllowsSubsequentAccept clients = withBecknClients clients $ do
  let (origin, _, searchReq') = karnatakaSearchReq
  Utils.setupDriver arduDriver1 origin

  scRes1 <- Utils.search'Confirm appRegistrationToken arduDriver1 searchReq'
  Utils.cancelRideByDriver arduDriver1 scRes1.bapBookingId scRes1.ride

  driverInfo <- Utils.getBPPDriverInformation (cast arduDriver1.driverId)
  driverInfo.onRide `shouldBe` False

  scRes2 <- Utils.search'Confirm appRegistrationToken2 arduDriver1 searchReq'
  activeRides <- liftIO $ runARDUFlow "verify single active ride after reassignment" $ TQRide.findAllByDriverId (cast arduDriver1.driverId) Nothing Nothing (Just True) Nothing Nothing Nothing
  length activeRides `shouldBe` 1

  Utils.cancelRideByDriver arduDriver1 scRes2.bapBookingId scRes2.ride

verifyConcurrentRejectError :: Either ClientError a -> ClientsM ()
verifyConcurrentRejectError (Right _) = expectationFailure "Expected concurrent accept to fail, but got 200 OK"
verifyConcurrentRejectError (Left (FailureResponse _ resp)) = do
  let code = statusCode (responseStatusCode resp)
      body = BL.toStrict (responseBody resp)
      expectedCodes :: [B.ByteString]
      expectedCodes =
        [ "DRIVER_TRANSACTION_TRY_AGAIN",
          "FOUND_ACTIVE_QUOTES",
          "DRIVER_ON_RIDE",
          "RIDE_REQUEST_ALREADY_ACCEPTED",
          "NO_SEARCH_REQUEST_FOR_DRIVER"
        ]
  code `shouldSatisfy` (\c -> c == 400 || c == 409)
  body `shouldSatisfy` (\b -> any (`B.isInfixOf` b) expectedCodes)
verifyConcurrentRejectError (Left err) =
  expectationFailure $ "Unexpected client error: " <> show err
