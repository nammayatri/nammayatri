-- | The list of completed cash manual fixed-price offer rides with their credit and payout status.
module Domain.Action.Dashboard.OfferPayoutList
  ( getOfferPayoutList,
  )
where

import qualified API.Types.Dashboard.AppManagement.DriverWallet as DDashboardDriverWallet
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Text as T
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.FleetOwnerInformation as DFOI
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideDetails as DRideDetails
import qualified Environment
import Kernel.Beam.Functions (runInReplica)
import Kernel.External.Encryption (EncryptedHashed (..), decrypt, getDbHash)
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerEntryExtra
import qualified Lib.Payment.Domain.Types.PayoutRequest as PR
import qualified Lib.Payment.Storage.Queries.PayoutRequestExtra as QPRExtra
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.Finance.OfferCredit as OfferCredit
import SharedLogic.Finance.Wallet (walletReferenceOfferAmount, walletReferencePayout)
import SharedLogic.Merchant (findMerchantByShortId)
import SharedLogic.TdsDistribution (personDisplayName)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRideDetails
import Tools.Error

-- | Completed cash manual fixed-price offer rides, with their credit and payout status. Sorted by ride date,
--   newest first unless asked otherwise. Rides with the same time follow their ids, so pages never repeat or
--   skip a ride.
getOfferPayoutList ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe DDashboardDriverWallet.OfferPayoutStatus ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Environment.Flow DDashboardDriverWallet.OfferPayoutListRes
getOfferPayoutList merchantShortId opCity mbStatus mbSearch mbFrom mbTo mbSortDesc mbLimit mbOffset = do
  rows <- loadOfferPayoutRows merchantShortId opCity mbSearch mbFrom mbTo
  let limit = min 100 (max 1 (fromMaybe 50 mbLimit))
      offset = max 0 (fromMaybe 0 mbOffset)
      sortRows =
        if fromMaybe True mbSortDesc
          then sortOn (\row -> (Down row.ride.createdAt, row.ride.id))
          else sortOn (\row -> (row.ride.createdAt, row.ride.id))
      matchingRows = sortRows (filter (\row -> maybe True (== row.status) mbStatus) rows)
      bucketFor status =
        let rowsInStatus = filter ((== status) . (.status)) rows
         in DDashboardDriverWallet.OfferPayoutStatusTotal {status, count = length rowsInStatus, totalAmount = sum (map offerPayoutRowAmount rowsInStatus)}
  let pageRows = take limit (drop offset matchingRows)
  -- A payout's first ledger entry is its hold, which records who asked for it; a later one is a reversal.
  payoutEntries <- QLedgerEntryExtra.findByReferenceTypesAndReferenceIds [walletReferencePayout] (mapMaybe (fmap (.id.getId) . (.latestPayout)) pageRows)
  let payoutHoldByRequestId = Map.fromListWith (\a b -> if a.createdAt <= b.createdAt then a else b) [(entry.referenceId, entry) | entry <- payoutEntries]
  items <- mapM (\row -> mkOfferPayoutItem row (row.latestPayout >>= \payout -> Map.lookup payout.id.getId payoutHoldByRequestId)) pageRows
  pure
    DDashboardDriverWallet.OfferPayoutListRes
      { items,
        totalCount = length matchingRows,
        buckets = map bucketFor [DDashboardDriverWallet.NOT_CREDITED, DDashboardDriverWallet.CREDITED, DDashboardDriverWallet.PAYING_OUT, DDashboardDriverWallet.PAID_OUT, DDashboardDriverWallet.PAYOUT_FAILED]
      }

-- | What a row moves: the credited amount, which a payout pays out in full, or the offer amount until it is
--   credited.
offerPayoutRowAmount :: OfferPayoutRow -> HighPrecMoney
offerPayoutRowAmount row = maybe row.amount (.amount) row.offerCredit

-- | The range the offer payout list reads: up to now unless given, the 7 days before its end
--   unless given, and at most 31 days.
offerPayoutRange :: Maybe UTCTime -> Maybe UTCTime -> Environment.Flow (UTCTime, UTCTime)
offerPayoutRange mbFrom mbTo = do
  now <- getCurrentTime
  let to = fromMaybe now mbTo
      from = fromMaybe (addUTCTime (-7 * 86400) to) mbFrom
  when (from >= to) $ throwError (InvalidRequest "from must be before to")
  when (diffUTCTime to from > 31 * 86400) $ throwError (InvalidRequest "The date range can be at most 31 days")
  pure (from, to)

-- | A completed manual fixed-price offer ride whose offer amount the ride-end ledger left out, with its
--   wallet owner and where its offer credit and payout stand.
data OfferPayoutRow = OfferPayoutRow
  { ride :: DRide.Ride,
    driver :: Maybe DP.Person,
    walletOwnerId :: Kernel.Types.Id.Id DP.Person,
    walletOwner :: Maybe DP.Person,
    vehicleNumber :: Maybe Text,
    amount :: HighPrecMoney,
    status :: DDashboardDriverWallet.OfferPayoutStatus,
    offerCredit :: Maybe LE.LedgerEntry,
    latestPayout :: Maybe PR.PayoutRequest
  }

-- | The offer payout rows of the rides created in the range (default: the last 7 days, at most 31 days),
--   matching the search: a ride id or short id, a driver name, a driver mobile number, or a vehicle number.
--   Every lookup is batched over the rides.
loadOfferPayoutRows ::
  Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Environment.Flow [OfferPayoutRow]
loadOfferPayoutRows merchantShortId opCity mbSearch mbFrom mbTo = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  (from, to) <- offerPayoutRange mbFrom mbTo
  discountedRides <- runInReplica $ QRide.findAllCompletedDiscountedByCityAndCreatedAt merchantOpCityId from to
  bookings <- runInReplica $ QBooking.findByIds (map (.bookingId) discountedRides)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  paymentMethods <- CQMPM.findAllByMerchantOpCityId merchantOpCityId
  let bookingById = Map.fromList [(booking.id, booking) | booking <- bookings]
      paymentInstrumentById = Map.fromList [(paymentMethod.id, paymentMethod.paymentInstrument) | paymentMethod <- paymentMethods]
      paidInCash booking = OfferCredit.offerCreditEligibility merchant transporterConfig (booking.paymentMethodId >>= (`Map.lookup` paymentInstrumentById)) booking == OfferCredit.PaidInCash
      offerRides = [ride | ride <- discountedRides, Just booking <- [Map.lookup ride.bookingId bookingById], FC.isManualOfferRedemption booking.fixedPriceIncludedCharges booking.fixedPriceRedemptionMethod (fromMaybe 0 ride.discountAmount), paidInCash booking]
      driverIds = nub (map (.driverId) offerRides)
      fleetOwnerIds = nub (mapMaybe (.fleetOwnerId) offerRides)
      rideIds = map (.id.getId) offerRides
  fleetOwnerInfos <- QFOI.findAllByPrimaryKeys fleetOwnerIds
  let fleetOwnerInfoById = Map.fromList [(fleetOwnerInfo.fleetOwnerPersonId, fleetOwnerInfo) | fleetOwnerInfo <- fleetOwnerInfos]
      financeFleetOwnerOf ride =
        ride.fleetOwnerId >>= \fleetOwnerId ->
          Kernel.Types.Id.Id <$> QFDA.financeFleetOwnerIdFor (QFDA.companyOwnershipOfFleet (Map.lookup fleetOwnerId fleetOwnerInfoById)) fleetOwnerId.getId
  offerCredits <- filter ((/= LE.VOIDED) . (.status)) <$> QLedgerEntryExtra.findByReferenceTypesAndReferenceIds [walletReferenceOfferAmount] rideIds
  payoutRequests <- QPRExtra.findAllByEntityRefIds rideIds
  persons <- QPerson.findAllByPersonIds (map (.getId) (nub (driverIds <> fleetOwnerIds)))
  rideDetails <- QRideDetails.findAllByRideIds (map (.id) offerRides)
  let searchText = mfilter (not . T.null) (T.strip <$> mbSearch)
  mbSearchHash <- forM searchText getDbHash
  let personById = Map.fromList [(person.id, person) | person <- persons]
      vehicleNumberByRideId = Map.fromList [(rideDetail.id, rideDetail.vehicleNumber) | rideDetail <- rideDetails]
      offerCreditByRideId = Map.fromList [(offerCredit.referenceId, offerCredit) | offerCredit <- offerCredits]
      payoutsByRideId = Map.fromListWith (<>) [(rideId, [payoutRequest]) | payoutRequest <- payoutRequests, Just rideId <- [payoutRequest.entityRefId]]
      mkRow ride =
        let mbFinanceFleetOwnerId = financeFleetOwnerOf ride
            walletOwnerId = fromMaybe ride.driverId mbFinanceFleetOwnerId
            offerCredit = Map.lookup ride.id.getId offerCreditByRideId
            ridePayouts = filter ((== walletOwnerId.getId) . (.beneficiaryId)) (Map.findWithDefault [] ride.id.getId payoutsByRideId)
            latestPayout = listToMaybe (sortOn (Down . (.createdAt)) ridePayouts)
         in OfferPayoutRow
              { ride,
                driver = Map.lookup ride.driverId personById,
                walletOwnerId,
                walletOwner = Map.lookup walletOwnerId personById,
                vehicleNumber = Map.lookup ride.id vehicleNumberByRideId,
                amount = OfferCredit.offerCreditAmount ride,
                status = offerPayoutStatus offerCredit latestPayout,
                offerCredit,
                latestPayout
              }
      matchesSearch row = case searchText of
        Nothing -> True
        Just text ->
          text `elem` [row.ride.id.getId, row.ride.shortId.getShortId]
            || maybe False (\driver -> T.toLower text `T.isInfixOf` T.toLower (personDisplayName driver) || ((.hash) <$> driver.mobileNumber) == mbSearchHash) row.driver
            || maybe False (matchesVehicleNumber text) row.vehicleNumber
      -- Case and spaces or dashes do not matter: "KA01 AB 1234" matches KA01AB1234.
      matchesVehicleNumber text vehicleNumber =
        let normalise = T.toLower . T.filter (`notElem` [' ', '-'])
            searchedNumber = normalise text
         in not (T.null searchedNumber) && searchedNumber `T.isInfixOf` normalise vehicleNumber
  pure (filter matchesSearch (map mkRow offerRides))

-- | No credit: NOT_CREDITED. A credit being paid out: PAYING_OUT, paid out: PAID_OUT. Otherwise
--   PAYOUT_FAILED when its latest payout failed or was cancelled, which both return the money to the wallet,
--   else CREDITED.
offerPayoutStatus :: Maybe LE.LedgerEntry -> Maybe PR.PayoutRequest -> DDashboardDriverWallet.OfferPayoutStatus
offerPayoutStatus Nothing _ = DDashboardDriverWallet.NOT_CREDITED
offerPayoutStatus (Just offerCredit) mbLatestPayout = case offerCredit.settlementStatus of
  Just LE.PROCESSING -> DDashboardDriverWallet.PAYING_OUT
  Just LE.PAID_OUT -> DDashboardDriverWallet.PAID_OUT
  _
    | maybe False ((`elem` [PR.AUTO_PAY_FAILED, PR.FAILED, PR.CANCELLED]) . (.status)) mbLatestPayout -> DDashboardDriverWallet.PAYOUT_FAILED
    | otherwise -> DDashboardDriverWallet.CREDITED

-- | A row of the list, with its latest payout's ledger hold entry.
mkOfferPayoutItem :: OfferPayoutRow -> Maybe LE.LedgerEntry -> Environment.Flow DDashboardDriverWallet.OfferPayoutItem
mkOfferPayoutItem row mbPayoutHold = do
  driverMobileNumber <- mapM decrypt (row.driver >>= (.mobileNumber))
  pure
    DDashboardDriverWallet.OfferPayoutItem
      { rideId = row.ride.id.getId,
        rideShortId = row.ride.shortId.getShortId,
        rideEndedAt = row.ride.tripEndTime,
        driverId = row.ride.driverId.getId,
        driverName = personDisplayName <$> row.driver,
        driverMobileNumber,
        vehicleNumber = row.vehicleNumber,
        walletOwnerId = row.walletOwnerId.getId,
        walletOwnerName = personDisplayName <$> row.walletOwner,
        amount = row.amount,
        creditedAmount = (.amount) <$> row.offerCredit,
        status = row.status,
        creditedAt = (.createdAt) <$> row.offerCredit,
        creditEntryId = (.id.getId) <$> row.offerCredit,
        creditedById = row.offerCredit >>= (.createdById),
        creditReason = row.offerCredit >>= (.metadataV2) >>= (.reason),
        payoutFailureReason = row.latestPayout >>= (.failureReason),
        payoutRequestedById = mbPayoutHold >>= (.createdById),
        paidOutAt = (.updatedAt) <$> mfilter ((== PR.CREDITED) . (.status)) row.latestPayout
      }
