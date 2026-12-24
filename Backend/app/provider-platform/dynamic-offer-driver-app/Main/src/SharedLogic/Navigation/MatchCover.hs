{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Finds a navigation route that follows the route quoted at search, by matching the quote to OSRM's roads.
--
-- 'matchCover' sends the quote to /match, and when that covers too little of it tries the quote with fewer points,
-- fills the parts still missed, and cuts out loops, first where the route passes the same place twice and then
-- where it leaves the quote. "SharedLogic.Navigation.RouteChecks" does the measuring.
module SharedLogic.Navigation.MatchCover
  ( MatchedRoute (..),
    matchCover,
    matchedRouteResp,
    plainCoversAsMuch,
  )
where

import Control.Applicative ((<|>))
import Control.Monad ((>=>))
import Data.List (sortOn)
import Data.Ord (comparing)
import Data.Time (addUTCTime)
import qualified Kernel.External.Maps.Interface.Types as Maps
import qualified Kernel.External.Maps.OSRM.Config as OSRM
import qualified Kernel.External.Maps.OSRM.RoadsClient as OSRM
import qualified Kernel.External.Maps.Types as Maps
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Types.Time (MonadTime (..))
import Kernel.Types.TryException (withTryCatch)
import Kernel.Utils.Logging
import SharedLogic.Navigation.RouteChecks

-- | A route along the quote.
data MatchedRoute = MatchedRoute
  { route :: OSRM.NavigationRoute,
    -- | The points of 'route'.
    points :: Line,
    matchedPoints :: MatchedPoints,
    -- | How much of the quote it covers (see 'coverage').
    covered :: Double,
    -- | For logging: the trace that was matched, and what was done to it, e.g. @vertices+loopcut@.
    madeBy :: Text
  }

-- | What every step needs: where to send OSRM calls, the quote, and when to stop.
data MatchEnv = MatchEnv
  { entityId :: Maybe Text,
    cityId :: Text,
    matchUrl :: BaseUrl,
    routeUrl :: BaseUrl,
    quote :: SearchRoute,
    deadline :: UTCTime
  }

-- | The route that covers the quote best, or why OSRM's own route (@plain@) should be used instead.
matchCover :: ServiceFlow m r => Maybe Text -> Text -> OSRM.OSRMCfg -> SearchRoute -> OSRM.NavigationRouteResp -> m (Either Text MatchedRoute)
matchCover entityId cityId osrmCfg quote plain = do
  deadline <- addUTCTime maxMatchCoverTime <$> getCurrentTime
  -- /match goes to the permissive-profile OSRM when the city has one; routes stay on osrmUrl
  let env = MatchEnv {matchUrl = fromMaybe osrmCfg.osrmUrl osrmCfg.osrmPermissiveUrl, routeUrl = osrmCfg.osrmUrl, ..}
  mbBest <- bestMatch env >>= mapM (fillGaps env >=> removeLoops env)
  pure $ case mbBest of
    Nothing -> Left "no_match"
    Just best
      | plainCovered >= best.covered -> Left plainCoversAsMuch
      | otherwise -> Right best
  where
    plainCovered = maybe 0 (coverage quote . routeLine) (listToMaybe plain.routes)

-- | Why 'matchCover' gives no match: OSRM's own route covers the quote at least as well, so that route is on the
-- quote's roads.
plainCoversAsMuch :: Text
plainCoversAsMuch = "plain_covers_as_much"

matchedRouteResp :: MatchedRoute -> OSRM.NavigationRouteResp
matchedRouteResp matched = OSRM.NavigationRouteResp {code = "Ok", routes = [matched.route], tollsAvoided = False, followsSearchRoute = True}

-- Limits

-- | Once this long has passed no new step is started, and the best route so far is used.
maxMatchCoverTime :: NominalDiffTime
maxMatchCoverTime = 7.5

-- | A route covering this much of the quote needs no more improving.
goodCoverage :: Double
goodCoverage = 0.9

-- | Most points in one /match call: the OSRM servers' @--max-matching-size@.
maxMatchPoints :: Int
maxMatchPoints = 400

-- | How far from its road a point sent to /match may be: Google's and OpenStreetMap's drawings of a road are
-- usually within a few metres of each other.
matchRadiusMeters :: Int
matchRadiusMeters = 20

-- | Most gaps filled, or stretches off the quote cut, in one route.
maxRepairs :: Int
maxRepairs = 3

-- | Most points without a road that are dropped from one /match call.
maxDroppedPoints :: Int
maxDroppedPoints = 3

-- | Lines this close to each other need no road between them.
joinMeters :: Double
joinMeters = 15

-- Step 1: match the quote

-- | The quote's points as sent to /match, cheapest first: as they are, only the bends, not too close together, and
-- none near the ends.
traces :: SearchRoute -> [(Text, Line)]
traces quote =
  [ ("vertices", quoted),
    ("rdp", simplifyLine 12 quoted),
    ("mingap", dropCloserThan 10 quoted),
    ("trim", dropNearEnds 50 quoted)
  ]
  where
    quoted = thinTo maxMatchPoints quote.quotedPoints

-- | The best match of the quote, stopping at the first good one.
bestMatch :: ServiceFlow m r => MatchEnv -> m (Maybe MatchedRoute)
bestMatch env = go Nothing (traces env.quote)
  where
    go best [] = pure best
    go best ((name, sent) : rest)
      | maybe False isGood best = pure best
      | otherwise = do
        match <- matchQuote env name sent
        hasTime <- withinTime env
        go (better best match) (if hasTime then rest else [])
    better best match = case (best, match) of
      (Just old, Just new) | old.covered >= new.covered -> Just old
      _ -> match <|> best

-- | One trace's match, with any breaks in it joined by /route.
matchQuote :: ServiceFlow m r => MatchEnv -> Text -> Line -> m (Maybe MatchedRoute)
matchQuote env name sent =
  navigationMatch env sent >>= \case
    Nothing -> pure Nothing
    Just match -> do
      let landed = zip match.sentPoints (map (fmap (.location.getLatLong)) match.resp.tracepoints)
      case (match.resp.matchings, match.endsDropped) of
        ([matching], False) -> pure $ acceptable env (matchedRoute env landed name matching.route)
        (matchings, endsDropped) -> do
          let pieces = map (routeLine . (.route)) matchings
          mbWithEnds <- if endsDropped then withRoutedEnds env sent match.sentPoints pieces else pure (Just pieces)
          case mbWithEnds of
            Nothing -> pure Nothing
            Just withEnds -> joinPieces env withEnds >>= withTurns env landed (name <> "+joined")

-- | The matched pieces with the trip's ends put back: an end the match kept as it was sent, an end cut from it as
-- OSRM's /route from it onto the pieces (front) or from them to it (back). A cut end has no road near it, so a line
-- through it would not match again; /route ends on the road nearest to it. Nothing when no road to a cut end is found.
withRoutedEnds :: ServiceFlow m r => MatchEnv -> Line -> Line -> [Line] -> m (Maybe [Line])
withRoutedEnds env sent kept pieces = do
  mbFront <- endPiece (headMay sent) (headMay kept) (headMay matched) (routeBetween env [])
  mbBack <- endPiece (lastMay sent) (lastMay kept) (lastMay matched) (flip (routeBetween env []))
  pure $ (\front back -> [front] <> pieces <> [back]) <$> mbFront <*> mbBack
  where
    matched = concat pieces
    endPiece mbEnd mbKept mbOnto road = case (mbEnd, mbOnto) of
      (Just end, Just onto) | mbKept /= Just end -> road end onto
      (Just end, _) -> pure (Just [end])
      (Nothing, _) -> pure (Just [])

matchedRoute :: MatchEnv -> MatchedPoints -> Text -> OSRM.NavigationRoute -> MatchedRoute
matchedRoute env matchedPoints madeBy route = MatchedRoute {points = routePoints, covered = coverage env.quote routePoints, ..}
  where
    routePoints = routeLine route

-- | The route, unless it is too long to be the quoted one.
acceptable :: MatchEnv -> MatchedRoute -> Maybe MatchedRoute
acceptable env matched = if isTooLong env.quote matched.route.distance then Nothing else Just matched

isGood :: MatchedRoute -> Bool
isGood matched = matched.covered >= goodCoverage

-- Step 2: fill the parts of the quote the match missed

-- | The route with its 'maxRepairs' longest gaps filled, when it doesn't cover the quote well and that covers more of it.
fillGaps :: ServiceFlow m r => MatchEnv -> MatchedRoute -> m MatchedRoute
fillGaps env best = do
  hasTime <- withinTime env
  if isGood best || not hasTime || null longest
    then pure best
    else do
      -- back to front, so filling one gap doesn't move the ones before it
      filled <- foldM (fillGap env) best.points (reverse longest)
      mbFilled <- if filled == best.points then pure Nothing else withTurns env best.matchedPoints (best.madeBy <> "+filled") filled
      pure $ case mbFilled of
        Just new | new.covered > best.covered -> new
        _ -> best
  where
    gaps = zip [0 :: Int ..] (missedStretches env.quote best.points)
    longest = map snd . sortOn fst . take maxRepairs $ sortOn (negate . lineMeters . (.missedPoints) . snd) gaps

-- | The line with one gap replaced by the quote's road there ('repairBetween').
fillGap :: ServiceFlow m r => MatchEnv -> Line -> Gap -> m Line
fillGap env line gap = case (line `pointAt` start, line `pointAt` end) of
  (Just a, Just b) -> maybe line (\filled -> take (start + 1) line <> filled <> drop end line) <$> repairBetween env a b gap.missedPoints
  _ -> pure line
  where
    (start, end) = let (a, b) = (closestTo gap.gapStart, closestTo gap.gapEnd) in (min a b, max a b)
    closestTo point = maybe 0 snd (minimumMay (zip (map (metersBetween point) line) [0 ..]))
    pointAt xs index = listToMaybe (drop index xs)

-- | A road from @a@ to @b@ along the quote's @missed@ points between them: the first of these that is about as long
-- as the quote there, the points matched, matched more loosely, routed through, or just routed.
repairBetween :: ServiceFlow m r => MatchEnv -> Maps.LatLong -> Maps.LatLong -> Line -> m (Maybe Line)
repairBetween env a b missed = firstThat fits options
  where
    quoted = [a] <> missed <> [b]
    sent = thinTo maxMatchPoints (if length quoted < 6 then quoted else simplifyLine 12 quoted)
    fits filled = length filled >= 2 && not (isLongerBy 0.05 (lineMeters quoted) (lineMeters filled))
    options =
      [ surelyMatched matchRadiusMeters,
        surelyMatched (3 * matchRadiusMeters),
        routeBetween env (thinTo 8 missed) a b,
        routeBetween env [] a b
      ]
    surelyMatched radius =
      matchOnce env radius sent <&> \case
        Just (Right resp) | [matching] <- resp.matchings, matching.confidence >= 0.85 -> Just (routeLine matching.route)
        _ -> Nothing

-- | The first result that passes; the options after it are not run.
firstThat :: Monad m => (a -> Bool) -> [m (Maybe a)] -> m (Maybe a)
firstThat passes = \case
  [] -> pure Nothing
  option : rest ->
    option >>= \case
      Just result | passes result -> pure (Just result)
      _ -> firstThat passes rest

-- Step 3: cut out loops

-- | The route without its loops: first where it passes the same place twice ('cutLoops'), then, for any left, where
-- it leaves the quote ('cutOffQuote'). Together they may cost only the coverage one cut may.
removeLoops :: ServiceFlow m r => MatchEnv -> MatchedRoute -> m MatchedRoute
removeLoops env best = do
  cut <- cutLoops env best
  -- a cut moves the route off the matched points, so loops are then found without them
  let landed = if cut.points == best.points then best.matchedPoints else []
  cutOffQuote env (best.covered - coverageLossAllowed env.quote) landed cut

-- | Loops left in a line: how many kinds, and how many places with one.
loopCount :: MatchEnv -> MatchedPoints -> Line -> (Int, Int)
loopCount env landed line = let loops = findLoops env.quote landed line in (length (loopKinds loops), length (loopStretches loops))

-- | The route without its loops, when cutting them leaves fewer and costs little coverage.
cutLoops :: ServiceFlow m r => MatchEnv -> MatchedRoute -> m MatchedRoute
cutLoops env best = do
  hasTime <- withinTime env
  if null extents || not hasTime
    then pure best
    else do
      -- back to front, so cutting one loop doesn't move the ones before it
      cut <- foldM (cutLoop env best.matchedPoints) best.points (reverse extents)
      mbCut <- if cut == best.points then pure Nothing else withTurns env best.matchedPoints (best.madeBy <> "+loopcut") cut
      pure $ case mbCut of
        Just new | new.covered >= best.covered - coverageLossAllowed env.quote, hasFewerLoops new -> new
        _ -> best
  where
    loops = findLoops env.quote best.matchedPoints best.points
    extents = loopExtents env.quote best.points loops
    hasFewerLoops new =
      let leftover = findLoops env.quote best.matchedPoints new.points
       in length (loopKinds leftover) < length (loopKinds loops) || length (loopStretches leftover) < length (loopStretches loops)

-- | The line with one loop replaced by OSRM's own route from its start to its end. The loop may be a little longer
-- than it was found to be, so wider cuts are tried too, and of those that keep the most coverage the one with the
-- fewest loops left is used.
cutLoop :: ServiceFlow m r => MatchEnv -> MatchedPoints -> Line -> (Double, Double) -> m Line
cutLoop env landed line (from, to) = do
  cuts <- catMaybes <$> mapM cutWider [0, 30, 60, 90]
  let mostCovered = fromMaybe 0 (maximumMay (map fst cuts))
      candidates = map snd (filter (\(cutCovered, _) -> cutCovered >= mostCovered - coverageLossAllowed env.quote) cuts)
  pure $ if null candidates then line else minimumBy (comparing (loopCount env landed)) candidates
  where
    cutWider meters = do
      hasTime <- if meters > 0 then withinTime env else pure True
      let (before, _) = splitAtMeters env.quote (from - meters) line
          (_, after) = splitAtMeters env.quote (to + meters) line
      case (lastMay before, headMay after) of
        (Just start, Just end) | hasTime -> do
          mbJoin <- routeBetween env [] start end
          pure $ mbJoin <&> \joined -> let cut = before <> joined <> after in (coverage env.quote cut, cut)
        _ -> pure Nothing

-- | The route with the loops 'cutLoops' left cut out from where it leaves the quote to where it rejoins it, and the
-- quote's road put in their place ('repairBetween'). Reaches a wide way round, which never passes the same place
-- twice. Only stretches 'quoteCutExtraMeters' longer than the quote, the 'maxRepairs' longest. @leastCovered@ is the
-- coverage the route must keep, also once it is matched again for its turns; @landed@ are the matched points, if the
-- route wasn't cut.
cutOffQuote :: ServiceFlow m r => MatchEnv -> Double -> MatchedPoints -> MatchedRoute -> m MatchedRoute
cutOffQuote env leastCovered landed best = do
  hasTime <- withinTime env
  if fst (loopCount env landed best.points) == 0 || null stretches || not hasTime
    then pure best
    else do
      -- back to front, so cutting one stretch doesn't move the ones before it
      (cut, _) <- foldM (cutStretch env leastCovered landed) (best.points, Nothing) (sortOn (negate . (.routeFrom)) stretches)
      mbCut <- if cut == best.points then pure Nothing else withTurns env best.matchedPoints (best.madeBy <> "+quotecut") cut
      pure $ case mbCut of
        Just new | new.covered >= leastCovered, loopCount env landed new.points < loopCount env landed best.points -> new
        _ -> best
  where
    stretches = take maxRepairs . sortOn (negate . (.extraMeters)) . filter ((>= quoteCutExtraMeters) . (.extraMeters)) $ offQuoteStretches env.quote best.points

-- | The line with one stretch off the quote cut out and repaired, widened by each of 'quoteCutWidths' in turn (a tight
-- cut often gets the same loop back from /route), keeping the cut with the fewest loops left. A cut must keep
-- @leastCovered@, not make the line longer, and leave fewer loops. @uncutFrom@ is where the line was already cut, which
-- a later cut must not reach. Returns the line and where it was cut.
cutStretch :: ServiceFlow m r => MatchEnv -> Double -> MatchedPoints -> (Line, Maybe Double) -> OffQuote -> m (Line, Maybe Double)
cutStretch env leastCovered landed (line, uncutFrom) stretch = maybe (line, uncutFrom) (\(_, cut, from) -> (cut, Just from)) <$> go Nothing quoteCutWidths
  where
    before = quoteCutLoops env landed line
    go best [] = pure best
    go best (meters : wider) = do
      hasTime <- withinTime env
      if not hasTime
        then pure best
        else do
          mbCut <- cutWider meters
          let best' = case (best, mbCut) of
                (Just (loops, _, _), Just (newLoops, _, _)) | loops <= newLoops -> best
                _ -> mbCut <|> best
          if maybe False (\(loops, _, _) -> loopsLeft loops == 0) best' then pure best' else go best' wider
    cutWider meters = do
      let from = max 0 (stretch.routeFrom - meters)
          widened = stretch.routeTo + meters
          to = maybe widened (min widened) uncutFrom
          (kept, _) = splitAtMeters env.quote from line
          (_, rest) = splitAtMeters env.quote to line
          quoted = lineBetween env.quote (stretch.quoteFrom - meters) (stretch.quoteTo + meters) env.quote.quotedPoints
          missed = insideEnds (resampleLine env.quote quoteCutSpacingMeters maxMatchPoints quoted)
      case (lastMay kept, headMay rest) of
        (Just a, Just b) | to > from -> do
          mbJoin <- repairBetween env a b missed
          pure $ do
            joined <- mbJoin
            let cut = withoutLast kept <> joined <> drop 1 rest
                loops = quoteCutLoops env landed cut
            guard (coverage env.quote cut >= leastCovered && lineMeters cut <= lineMeters line && loops < before)
            Just (loops, cut, from)
        _ -> pure Nothing
    withoutLast xs = take (length xs - 1) xs
    insideEnds = drop 1 . withoutLast
    loopsLeft = maybe 0 fst . listToMaybe

-- | The loops 'cutStretch' compares: found without the matched points, then with them (the same once the route was
-- cut), so a cut must first leave fewer loops that need no matched points.
quoteCutLoops :: MatchEnv -> MatchedPoints -> Line -> [(Int, Int)]
quoteCutLoops env landed line = [loopCount env [] line, loopCount env landed line]

-- | How much further than the quote a stretch off it must be for 'cutOffQuote' to cut it.
quoteCutExtraMeters :: Double
quoteCutExtraMeters = 40

-- | How much wider at each end 'cutStretch' tries a cut, in turn.
quoteCutWidths :: [Double]
quoteCutWidths = [0, 60, 150, 300]

-- | The spacing of the quote's points sent to repair a cut (see 'resampleLine').
quoteCutSpacingMeters :: Double
quoteCutSpacingMeters = 40

-- | How much coverage cutting loops may cost: more on a short trip, where the same loop is a larger part of it.
coverageLossAllowed :: SearchRoute -> Double
coverageLossAllowed quote = if quote.quotedMeters < 2000 then 0.075 else 0.03

-- Joining lines

-- | The lines in order, with OSRM's own route across each break between them.
joinPieces :: ServiceFlow m r => MatchEnv -> [Line] -> m Line
joinPieces env = \case
  [] -> pure []
  piece : pieces -> foldM addPiece piece pieces
  where
    addPiece line piece = case (lastMay line, headMay piece) of
      (Just end, Just start) | metersBetween end start > joinMeters -> do
        bridge <- routeBetween env [] end start
        pure $ line <> fromMaybe [] bridge <> piece
      _ -> pure $ line <> piece

-- | The route along a line that was put together from several: matched once more, as the turns come only from OSRM.
-- The line has few enough points for that once its straights are thinned.
withTurns :: ServiceFlow m r => MatchEnv -> MatchedPoints -> Text -> Line -> m (Maybe MatchedRoute)
withTurns env landed madeBy line =
  matchOnce env matchRadiusMeters (thinTo maxMatchPoints (simplifyLine 5 line)) <&> \case
    Just (Right resp) | [matching] <- resp.matchings -> acceptable env (matchedRoute env landed madeBy matching.route)
    _ -> Nothing

-- OSRM calls

-- | A match, with the points OSRM was able to use.
data UsableMatch = UsableMatch
  { sentPoints :: Line,
    resp :: OSRM.NavigationMatchResp,
    -- | The first or last points had no road, so the match starts or ends short of the trip.
    endsDropped :: Bool
  }

-- | The points' match. Points without a road are dropped and the rest matched again: the few OSRM names, or, when
-- it fits none of them, the ones before the first and after the last it can place.
navigationMatch :: ServiceFlow m r => MatchEnv -> Line -> m (Maybe UsableMatch)
navigationMatch env = go maxDroppedPoints
  where
    go dropsLeft sent =
      matchOnce env matchRadiusMeters sent >>= \case
        Just (Right resp) -> pure $ Just UsableMatch {sentPoints = sent, endsDropped = False, ..}
        Just (Left refusal)
          | Just index <- refusal.unplacedPoint, dropsLeft > 0, length sent > 3 -> go (dropsLeft - 1) (take index sent <> drop (index + 1) sent)
          | refusal.reason == "NoMatch" -> matchPlaceable sent
        _ -> pure Nothing
    matchPlaceable sent = do
      placed <- osrmCall "matched points" $ OSRM.getOsrmMatchedPoints env.entityId (Just env.cityId) env.matchUrl Maps.CAR matchRadiusMeters sent
      let placeable = dropUnplaced (reverse (dropUnplaced (reverse (zip sent (fromMaybe [] placed)))))
          dropUnplaced = dropWhile (isNothing . snd)
          inner = map fst placeable
      if length inner < 2 || length inner == length sent
        then pure Nothing
        else
          matchOnce env matchRadiusMeters inner <&> \case
            Just (Right resp) -> Just UsableMatch {sentPoints = inner, endsDropped = True, ..}
            _ -> Nothing

matchOnce :: ServiceFlow m r => MatchEnv -> Int -> Line -> m (Maybe (Either OSRM.NavigationMatchRefusal OSRM.NavigationMatchResp))
matchOnce env radiusMeters sent = osrmCall "match" $ OSRM.getOsrmNavigationMatch env.entityId (Just env.cityId) env.matchUrl Maps.CAR radiusMeters sent

-- | OSRM's own route between two points, through @via@. Nothing when OSRM could only route without @via@
-- (@followsSearchRoute@ false), as that route isn't the one asked for.
routeBetween :: ServiceFlow m r => MatchEnv -> Line -> Maps.LatLong -> Maps.LatLong -> m (Maybe Line)
routeBetween env via start end = do
  resp <- osrmCall "route" $ OSRM.getOsrmNavigationRoute env.entityId (Just env.cityId) env.routeUrl Maps.CAR start [end] options
  pure $ routeLine <$> (mfilter (\routed -> null via || routed.followsSearchRoute) resp >>= listToMaybe . (.routes))
  where
    options = OSRM.NavigationRouteOptions {originBearing = Nothing, avoidTolls = False, viaPoints = map (`OSRM.ViaPoint` Nothing) via}

-- | A failed OSRM call is only a step that didn't work out. The error isn't logged here, as it holds the URL.
osrmCall :: ServiceFlow m r => Text -> m a -> m (Maybe a)
osrmCall name call =
  withTryCatch ("matchCover:" <> name) call >>= \case
    Right result -> pure $ Just result
    Left _ -> do
      logWarning $ "Navigation match-cover: OSRM " <> name <> " call failed"
      pure Nothing

withinTime :: ServiceFlow m r => MatchEnv -> m Bool
withinTime env = (< env.deadline) <$> getCurrentTime
