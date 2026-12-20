-- | Find scenes in an existing rehearsal. Results carry event references or
-- time ranges that a reader can follow back to the same trace.
module Itonami.Discovery
  ( RouteLeg(..), RouteChange(..), routeChanges
  , RepeatedBlock(..), repeatedBlocks
  , PrivateStay(..), firstPrivateStays
  , RecordedRead(..), recordedReadsFrom
  ) where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Ord (Down(..))
import qualified Data.Set as S
import Itonami.Observe (reference)
import Itonami.Project
  ( Event(..), EventRef, Key, Outcome(..), Project(..), Resident(..), Trace(..) )

-- | A successful departure between different landmarks.
data RouteLeg = RouteLeg
  { legFrom :: !Key, legTo :: !Key, legEvent :: !EventRef }
  deriving (Eq, Show)

data RouteChange = RouteChange
  { routeResident :: !Key, changedDay :: !Int
  , previousRoute :: [RouteLeg], currentRoute :: [RouteLeg] }
  deriving (Eq, Show)

-- | Compare the ordered routes on adjacent complete days, numbered from
-- zero. A leg belongs to its departure day. Timing, waits, and failed
-- attempts do not themselves change a route. The empty route is meaningful.
routeChanges :: Project -> Trace -> [RouteChange]
routeChanges project trace
  | dayLength <= 0 = []
  | completeDays <= 1 = []
  | otherwise = L.sortOn (\change -> (changedDay change, routeResident change))
                 (concatMap different (M.toAscList legs))
  where
    dayLength = period project
    completeDays = div (ticks trace) dayLength
    legs = L.foldl' collect M.empty (events trace)
    collect byActor e
      | travelled e && time e >= 0 && day < completeDays =
          let leg = RouteLeg (departed e) (arrived e) (reference e)
          in M.insertWith (IM.unionWith (++)) (who e) (IM.singleton day [leg]) byActor
      | otherwise = byActor
      where day = div (time e) dayLength
    different (actor, latestFirst) =
      let daily = IM.map reverse latestFirst
          travelDays = IM.keysSet daily
          candidates = IS.union travelDays (IS.mapMonotonic (+1) travelDays)
          route d = IM.findWithDefault [] d daily
          stops = map (\leg -> (legFrom leg, legTo leg))
      in [RouteChange actor day prior today
         | day <- IS.toAscList candidates, 0 < day, day < completeDays
         , let prior = route (day - 1), let today = route day
         , stops prior /= stops today]

data RepeatedBlock = RepeatedBlock
  { blockedResident :: !Key, blockedRule :: !Key, blockedAttempts :: [EventRef] }
  deriving (Eq, Show)

-- | Group failed attempts at the same rule by the same resident. Count
-- across the observed history, including attempts separated by successes.
-- At least two attempts are required. The most frequent groups come first.
repeatedBlocks :: Int -> Trace -> [RepeatedBlock]
repeatedBlocks minimumAttempts trace =
  [RepeatedBlock actor rule (reverse refs)
  | (_, actor, rule, refs) <- L.sortOn rank qualifying]
  where
    rank (n, actor, rule, _) = (Down n, actor, rule)
    grouped = M.fromListWith (++)
      [((who e, action e), [reference e]) | e <- events trace, outcome e == Blocked]
    qualifying =
      [(n, actor, rule, refs) | ((actor, rule), refs) <- M.toAscList grouped
      , let n = length refs, n >= max 2 minimumAttempts]

-- | A positive, half-open interval with exactly these two residents at the
-- landmark. The pair is in ascending ID order.
data PrivateStay = PrivateStay
  { stayResidents :: !(Key, Key), stayPlace :: !Key
  , stayFrom :: !Int, stayUntil :: !Int }
  deriving (Eq, Show)

type Boundary = M.Map Key Int
type Calendar = M.Map Key (IM.IntMap Boundary)

-- | The first interval alone together for each unordered pair, sorted by
-- start tick, place and pair. Travel occupies @[time,end)@. A start and an
-- arrival at the same tick are applied together before measuring occupancy.
-- Include residents already in place at tick zero, and clip to the trace end.
firstPrivateStays :: Project -> Trace -> [PrivateStay]
firstPrivateStays project trace
  | stop <= 0 = []
  | otherwise = L.sortOn stayOrder (M.elems firsts)
  where
    stop = ticks trace
    homes = M.fromListWith S.union
      [(home actor, S.singleton (residentId actor)) | actor <- residents project]
    cast = S.fromList (map residentId (residents project))
    calendar = L.foldl' book M.empty (events trace)
    book plan e
      | travelled e && time e >= 0 && time e < stop && end e > time e
        && S.member (who e) cast =
          let leaving = mark (departed e) (time e) (who e) (-1) plan
          in if end e < stop then mark (arrived e) (end e) (who e) 1 leaving else leaving
      | otherwise = plan
    locations = S.union (M.keysSet homes) (M.keysSet calendar)
    firsts = S.foldl' scan M.empty locations
    scan found landmarkId =
      let starting = M.findWithDefault S.empty landmarkId homes
          timetable = M.findWithDefault IM.empty landmarkId calendar
      in L.foldl' keep found (staysAt landmarkId stop starting (IM.toAscList timetable))
    keep found stay = M.insertWith earlier (stayResidents stay) stay found
    earlier a b = if stayOrder a < stayOrder b then a else b
    stayOrder stay = (stayFrom stay, stayPlace stay, stayResidents stay)

mark :: Key -> Int -> Key -> Int -> Calendar -> Calendar
mark landmarkId t actor delta =
  M.insertWith (IM.unionWith (M.unionWith (+))) landmarkId
    (IM.singleton t (M.singleton actor delta))

staysAt :: Key -> Int -> S.Set Key -> [(Int, Boundary)] -> [PrivateStay]
staysAt landmarkId stop starting = go 0 starting (onlyPair starting)
  where
    go start _ pair [] = finish start stop pair []
    go start occupants pair ((t, edits):remaining) =
      let nextOccupants = M.foldlWithKey' update occupants edits
          nextPair = onlyPair nextOccupants
      in if nextPair == pair
         then go start nextOccupants pair remaining
         else finish start t pair (go t nextOccupants nextPair remaining)
    finish a b (Just pair) rest | a < b = PrivateStay pair landmarkId a b : rest
    finish _ _ _ rest = rest
    update peopleHere actor delta
      | delta < 0 = S.delete actor peopleHere
      | delta > 0 = S.insert actor peopleHere
      | otherwise = peopleHere
    onlyPair occupants
      | S.size occupants == 2
      , [a, b] <- S.toAscList occupants = Just (a, b)
      | otherwise = Nothing

data RecordedRead = RecordedRead
  { sourceEvent :: !EventRef, readingEvent :: !EventRef }
  deriving (Eq, Show)

-- | Direct references to this resident's earlier events from another
-- resident's recorded decisions. A same-tick world read can refer to an
-- event that settled earlier at that tick. These edges describe the
-- recorded rehearsal. An intervention requires replaying a modified input.
recordedReadsFrom :: Key -> Trace -> [RecordedRead]
recordedReadsFrom actor = walk S.empty . events
  where
    walk _ [] = []
    walk known (e:remaining)
      | who e == actor = walk (S.insert ref known) remaining
      | otherwise =
          [RecordedRead cause ref
          | cause <- S.toAscList (S.fromList (causes e)), S.member cause known]
          ++ walk known remaining
      where ref = reference e

travelled :: Event -> Bool
travelled e = outcome e == Done && departed e /= arrived e
