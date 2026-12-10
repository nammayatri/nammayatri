module Domain.Utils where

import qualified BecknV2.OnDemand.Enums as Enums
import qualified Data.Text as T
import Data.Time
import qualified Domain.Types.Trip as DTrip
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (length, map)
import Kernel.Prelude (identity, last)
import Kernel.Types.Forkable
import Kernel.Types.Time
import Kernel.Types.TryException
import System.IO.Error (userError)

getVehicleAge :: Maybe Day -> UTCTime -> Maybe Months
getVehicleAge mfgDate now = fmap (\day -> Months $ monthDiff day (utctDay now)) mfgDate

-- TODO: Move below to SK Later
getYearFromDay :: Day -> Integer
getYearFromDay day = let (year, _, _) = toGregorian day in year

monthDiff :: Day -> Day -> Int
monthDiff day1 day2 =
  let (y1, m1, _) = toGregorian day1
      (y2, m2, _) = toGregorian day2
   in (fromIntegral y2 - fromIntegral y1) * 12 + (m2 - m1)

convertTextToUTC :: Maybe Text -> Maybe UTCTime
convertTextToUTC a = do
  a_ <- a
  parseTimeM True defaultTimeLocale "%Y-%-m-%-d" $ T.unpack a_

defaultAssociationEnd :: Maybe UTCTime
defaultAssociationEnd = convertTextToUTC (Just "2099-12-12")

utctTimeToDayOfWeek :: UTCTime -> DayOfWeek
utctTimeToDayOfWeek utcTime = dayOfWeek (utctDay utcTime)

safeLast :: [a] -> Maybe a
safeLast [] = Nothing
safeLast xs = Just $ last xs

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (x : _) = Just x

mapConcurrently :: (L.MonadFlow m, Forkable m) => (a -> m b) -> [a] -> m [b]
mapConcurrently fn ar = do
  awaitables <- mapM (awaitableFork "mapConcurrently" . fn) ar
  results <- rights <$> mapM (L.await Nothing) awaitables
  return results

mapConcurrentlyInChunks :: (L.MonadFlow m, Forkable m, MonadThrow m, TryException m) => Int -> Text -> (a -> m b) -> [a] -> m [b]
mapConcurrentlyInChunks _ _ action [item] = (: []) <$> action item
mapConcurrentlyInChunks chunkSize label action items = concat <$> mapM runChunk (chunksOf (max 1 chunkSize) items)
  where
    chunksOf n = takeWhile (not . null) . unfoldr (Just . splitAt n)
    runChunk chunk = do
      awaitables <- mapM (awaitableFork label . withTryCatch label . action) chunk
      results <- mapM (L.await Nothing) awaitables
      mapM (either (throwM . userError . show) (either throwM pure)) results

runConcurrentlyInChunks :: (L.MonadFlow m, Forkable m, MonadThrow m, TryException m) => Int -> Text -> [m ()] -> m ()
runConcurrentlyInChunks chunkSize label = void . mapConcurrentlyInChunks chunkSize label identity

castTravelModeToVehicleCategory :: DTrip.MultimodalTravelMode -> Enums.VehicleCategory
castTravelModeToVehicleCategory DTrip.Bus = Enums.BUS
castTravelModeToVehicleCategory DTrip.SharedCab = Enums.BUS -- shared cab rides the BUS FRFS rails
castTravelModeToVehicleCategory DTrip.Taxi = Enums.AUTO_RICKSHAW
castTravelModeToVehicleCategory DTrip.Walk = Enums.AUTO_RICKSHAW
castTravelModeToVehicleCategory DTrip.Metro = Enums.METRO
castTravelModeToVehicleCategory DTrip.Subway = Enums.SUBWAY
