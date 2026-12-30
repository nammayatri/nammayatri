-- | Features the driver's app says it supports. The app sends them in the @x-client-features@ header
-- (comma-separated names, e.g. @STOP_EDITS@) and they are saved on the person as sent, so a check made
-- outside a request from that app (a rider's edit, an allocator push) can read them. A feature the app
-- can't handle is gated on this list, never on the app's version: one version can't cover the Android,
-- iOS and white-label builds, and an over-the-air update changes what the app can do without changing
-- its bundle version.
--
-- An app that doesn't send the header leaves the saved list as it was; an empty header clears it. A
-- person with no saved list supports no feature.
module SharedLogic.ClientFeatures
  ( ClientFeature (..),
    parseClientFeatures,
    saveClientFeatures,
    supportsClientFeature,
    hasClientFeature,
  )
where

import qualified Data.List as List
import qualified Data.Text as T
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import Kernel.Utils.Common
import qualified Storage.Queries.Person as QPerson

-- | A feature an app can declare. The name sent in the header is the constructor's name.
data ClientFeature
  = -- | Takes a rider's stop change on a one-way ride (the stop-change overlay).
    STOP_EDITS
  | -- | Navigates rides with the app's in-app navigation (@/navigation/route@), so the drop leg's route is worth
    -- making while the driver waits at pickup.
    IN_APP_NAVIGATION
  | -- | Shows a shared-route run among the scheduled requests (the Requests tab), so the list includes the runs
    -- an app that can't show one would otherwise get.
    SHARED_ROUTE_REQUESTS
  | -- | Shows the offer fare split on a ride whose offer discount is credited to the wallet.
    OFFER_WALLET_SPLIT
  | -- | Shows a rider's AC upgrade request (the AC_UPGRADE_REQUEST overlay) and answers it, so a rider may ask
    -- this driver to turn the AC on for a fee.
    AC_UPGRADE
  | -- | Shows the wallet help flow, and the history lines that have no ledger entry yet (a scheduled
    -- AutoPay recharge).
    WALLET_HELP
  deriving stock (Show, Eq, Ord, Enum, Bounded)

-- | The names in an @x-client-features@ header value, trimmed and without empty or repeated ones.
-- Names this backend doesn't know are kept, so a newer app's features survive a save by an older pod.
parseClientFeatures :: Text -> [Text]
parseClientFeatures = List.nub . filter (not . T.null) . map T.strip . T.splitOn ","

-- | Saves the header's features on the person when the app sent the header and the list changed.
saveClientFeatures :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => DP.Person -> Maybe Text -> m ()
saveClientFeatures person mbHeader =
  whenJust mbHeader $ \header -> do
    let features = parseClientFeatures header
    unless (person.clientFeatures == Just features) $ QPerson.updateClientFeatures (Just features) person.id

supportsClientFeature :: ClientFeature -> DP.Person -> Bool
supportsClientFeature feature person = hasClientFeature feature person.clientFeatures

-- | Whether a saved list (as on 'DP.Person') has the feature. No saved list means no feature.
hasClientFeature :: ClientFeature -> Maybe [Text] -> Bool
hasClientFeature feature saved = show feature `elem` fromMaybe [] saved
