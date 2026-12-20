module DiscoverySpec (tests) where

import Data.Function ((&))
import qualified Data.Map.Strict as M
import Itonami.Discovery
import Itonami.Project

tests :: [(String, Bool)]
tests =
  [ ("route change includes the preceding day's itinerary", check routes 24 $ \trace ->
      routeChanges routes trace ==
        [RouteChange "courier" 1
          [RouteLeg "home" "bridge" (1,"courier","go-bridge")
          ,RouteLeg "bridge" "home" (5,"courier","return-bridge")]
          [RouteLeg "home" "quay" (10,"courier","go-quay")
          ,RouteLeg "quay" "home" (13,"courier","return-quay")]])
  , ("a partial last day does not produce a route comparison", check routes 15 $ \trace ->
      null (routeChanges routes trace))
  , ("a day without travel differs from a route on the previous day", check oneTrip 32 $ \trace ->
      routeChanges oneTrip trace ==
        [RouteChange "courier" 1 [RouteLeg "home" "quay" (0,"courier","depart")] []])
  , ("waits, changed rule IDs and timing without a change of stops are the same route",
      check routes 24 $ \trace -> map changedDay (routeChanges routes trace) == [1])
  , ("repeated blocks stay separated by resident and rule",
      repeatedBlocks 2 refusals ==
        [RepeatedBlock "a" "ride" [(0,"a","ride"), (5,"a","ride"), (9,"a","ride")]
        ,RepeatedBlock "b" "ride" [(1,"b","ride"), (6,"b","ride")]])
  , ("minimum repeated blocks counts failures only",
      map blockedResident (repeatedBlocks 3 refusals) == ["a"] && null (repeatedBlocks 4 refusals))
  , ("simultaneous arrivals and departures define a single occupancy", check meeting 12 $ \trace ->
      filter ((== ("a","b")) . stayResidents) (firstPrivateStays meeting trace) ==
        [PrivateStay ("a","b") "home" 4 7])
  , ("a resident who arrives and leaves at the same boundary never stops there",
      check throughTrip 12 $ \trace -> null (firstPrivateStays throughTrip trace))
  , ("an interval already present at tick zero clips to the end of the trace",
      check stationary 3 $ \trace ->
        firstPrivateStays stationary trace == [PrivateStay ("a","b") "home" 0 3])
  , ("a trace with no ticks contains no occupied interval", check stationary 0 $ \trace ->
      null (firstPrivateStays stationary trace))
  , ("private stays match a tick-by-tick occupancy projection",
      check meeting 20 $ \trace -> all (agreesAtEveryTick meeting trace) [("a","b"),("c","d"),("b","c")])
  , ("only a direct recorded read reaches the next person's decision",
      check signals 8 $ \trace ->
        recordedReadsFrom "a" trace == [RecordedRead (0,"a","signal") (1,"b","relay")])
  , ("a world read sees earlier settlement at the same tick, even when it blocks the reader",
      check signals 8 $ \trace -> recordedReadsFrom "b" trace ==
        [RecordedRead (1,"b","relay") (1,"c","take")
        ,RecordedRead (1,"b","relay") (1,"d","take")])
  , ("one long rehearsal finds repeated denials without inventing route changes or stays",
      check longRehearsal 20000 $ \trace ->
        length (events trace) == 30000 && null (routeChanges longRehearsal trace)
        && null (firstPrivateStays longRehearsal trace)
        && null (recordedReadsFrom "courier" trace)
        && map (length . blockedAttempts) (repeatedBlocks 10 trace) == [10000])
  ]

check :: Project -> Int -> (Trace -> Bool) -> Bool
check p n predicate = either (const False) predicate (run p n)

atlas :: [Place]
atlas =
  [landmark "home" (0,0), landmark "quay" (4,0), landmark "bridge" (0,4), landmark "market" (4,4)]

journey :: Key -> Int -> Key -> Key -> Int -> Rule
journey key start from to took =
  ((activity key start) {origin=Just from}) & toward to & taking took

routes :: Project
routes = village 8 atlas
  [resident "courier" "home" & living
    [journey "go-bridge" 1 "home" "bridge" 1
       & whenKnown (stage 0) & leaving [Self "stage" (Set 1)]
    ,journey "go-quay" 2 "home" "quay" 1
       & whenKnown (stage 1) & leaving [Self "stage" (Set 2)]
    ,journey "go-quay-later" 3 "home" "quay" 1 & whenKnown (stage 2)
    ,journey "return-bridge" 5 "bridge" "home" 1
    ,journey "return-quay" 5 "quay" "home" 1]]
  where stage n = Condition "stage" Equal n Nothing

oneTrip :: Project
oneTrip = village 8 atlas
  [resident "courier" "home" & living [journey "depart" 0 "home" "quay" 2]]

refusals :: Trace
refusals = Trace 12
  [at 0 "a" "ride" Blocked, at 1 "b" "ride" Blocked, at 2 "a" "buy" Blocked
  ,at 3 "a" "ride" Done, at 5 "a" "ride" Blocked, at 6 "b" "ride" Blocked
  ,at 9 "a" "ride" Blocked] M.empty [] []
  where at t k r status = Event t k r r status "home" "home" (t+1) "" [] []

meeting :: Project
meeting = village 20 atlas
  [resident "a" "home"
  ,resident "b" "quay" & living
    [journey "come" 1 "quay" "home" 3, journey "go" 10 "home" "market" 2]
  ,resident "c" "home" & living
    [journey "go" 4 "home" "bridge" 1, journey "return" 6 "bridge" "home" 1]
  ,resident "d" "home" & living [journey "go" 4 "home" "bridge" 1]]

throughTrip :: Project
throughTrip = village 20 atlas
  [resident "a" "home"
  ,resident "b" "quay" & living
    [journey "enter" 1 "quay" "home" 3, journey "leave" 4 "home" "market" 1]]

stationary :: Project
stationary = village 20 atlas
  [resident "a" "home" & living [activity "sit" 0 & taking 4]
  ,resident "b" "home" & living
    [journey "leave" 1 "home" "quay" 2 & whenPossible (listensFor "clear")]]

-- A small reference model rescans the history for each tick. It gives a
-- distance-independent reading of who was actually at a landmark.
agreesAtEveryTick :: Project -> Trace -> (Key, Key) -> Bool
agreesAtEveryTick p trace pair = actual == expected
  where
    steps = [0 .. ticks trace - 1]
    located t actor = foldl update (Just (home actor))
      [e | e <- events trace, who e == residentId actor, time e <= t
       , outcome e == Done, departed e /= arrived e]
      where update _ e = if t < end e then Nothing else Just (arrived e)
    occupancy t = M.fromListWith (++)
      [(spot,[residentId actor]) | actor <- residents p, Just spot <- [located t actor]]
    discoveries =
      [(t,spot) | t <- steps, (spot,occupants) <- M.toList (occupancy t)
       , occupants == [fst pair, snd pair] || occupants == [snd pair, fst pair]]
    expected = case discoveries of
      [] -> []
      (t, spot):more ->
        let continuous = takeWhile (\(u,(v,q)) -> u == v && q == spot) (zip [t+1..] more)
        in [PrivateStay pair spot t (t + 1 + length continuous)]
    actual = filter ((== pair) . stayResidents) (firstPrivateStays p trace)

signals :: Project
signals = village 8 atlas
  [resident "a" "home" & living
    [activity "signal" 0 & leaving [Say "bell" 1 0], activity "continue" 2]
  ,resident "b" "home" & living
    [(activity "relay" 1) {priority=1}
      & whenKnown (listensFor "bell") & leaving [World "seat" (Set 1)]]
  ,resident "c" "quay" & living [activity "take" 1 & whenPossible (listensFor "seat")]
  ,resident "d" "quay" & living
    [activity "take" 1 & whenPossible (Condition "seat" Greater 1 Nothing)]]

longRehearsal :: Project
longRehearsal = village 2 atlas
  [resident "courier" "home" & living
    [journey "go" 0 "home" "quay" 1, journey "back" 1 "quay" "home" 1]
  ,resident "neighbour" "market" & living [activity "try" 0 & whenPossible (listensFor "clear")]]
