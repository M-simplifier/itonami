module JourneySpec (tests) where

import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Itonami.Journey

data Place = Home | Ridge | Square | Quay | Bank | Island | Outside
  deriving (Eq, Ord, Show)

data Mode = Walk | Boat
  deriving (Eq, Show)

places :: [Place]
places = [Home, Ridge, Square, Quay, Bank, Island]

walk :: String -> Place -> Place -> Tick -> Link Place Mode
walk name from to time = Link (LinkId name) from to Walk (OnDemand time) normalService

boat :: Schedule -> Link Place Mode
boat schedule = Link (LinkId "ferry") Quay Island Boat schedule normalService

withNetwork :: [Link Place Mode] -> (Network Place Mode -> Bool) -> Bool
withNetwork links check = either (const False) check (buildNetwork places links)

arrival :: Either (RouteFailure Place) (Journey Place Mode) -> Maybe Tick
arrival = either (const Nothing) (Just . journeyArrival)

tests :: [(String, Bool)]
tests =
  [ ("journey agrees with a time-expanded reference across schedules and policies", referenceCases)
  , ("journey samples boarding, motion, transfer and arrival boundaries", movementBoundaries)
  , ("journey accounts for overtaking and per-run seats", overtaking)
  , ("journey preserves half-open closure boundaries", closureBoundaries)
  , ("journey jumps across a very long closure on a repeating service", longClosure)
  , ("journey boards the delayed last run at its actual departure", lastRun)
  , ("journey preserves early and cheap routes until the destination", preferenceFrontier)
  , ("journey distinguishes a late arrival from an impossible trip", failureReasons)
  , ("journey checks old passages after topology and service edits", inspections)
  , ("journey meets early and uses the available slack for individual preferences", partyApproachesWithSlack)
  , ("journey honors a timed meeting, group capacity, and each member's rules", partyConstraints)
  , ("journey rejects malformed networks and requests", validation)
  , ("journey chooses the same tied plan regardless of link order", stableTies)
  ]

movementBoundaries :: Bool
movementBoundaries =
  withNetwork [walk "approach" Home Quay 4, boat (Every 10 20 5 3)] $ \network ->
    case planJourney network defaultPolicy (Request Home Island 3 (Just 13) 1) of
      Right journey
        | [onFoot, onBoat] <- journeyLegs journey ->
            and
              [ journeyDeparture journey == 3
              , journeyArrival journey == 13
              , sampleJourney 2 journey == BeforeJourney Home 3
              , sampleJourney 3 journey == Traveling onFoot 0
              , sampleJourney 5 journey == Traveling onFoot 0.5
              , sampleJourney 7 journey == WaitingAt Quay 10
              , sampleJourney 10 journey == Traveling onBoat 0
              , sampleJourney 13 journey == AtDestination Island
              ]
      _ -> False

overtaking :: Bool
overtaking =
  let schedule = Timetable [Departure 3 10 0 Nothing, Departure 4 2 4 (Just 2), Departure 5 2 0 (Just 1)]
  in withNetwork [boat schedule] $ \network ->
    let route people = planJourney network defaultPolicy (Request Quay Island 2 Nothing people)
    in case (route 1, route 2) of
      (Right solo, Right pair) ->
        map legScheduledAt (journeyLegs solo) == [Just 5]
          && journeyArrival solo == 7
          && map legScheduledAt (journeyLegs pair) == [Just 4]
          && journeyDeparture pair == 8
          && journeyArrival pair == 10
      _ -> False

closureBoundaries :: Bool
closureBoundaries =
  let lane = (walk "causeway" Home Quay 4)
        { linkState = normalService { closedWindows = [(13, 14), (4, 9), (2, 7)] } }
  in withNetwork [lane] $ \network ->
    let route time = planJourney network defaultPolicy (Request Home Quay time Nothing 1)
    in arrival (route (-2)) == Just 2 && arrival (route 0) == Just 13
      && arrival (route 9) == Just 13 && arrival (route 10) == Just 18

longClosure :: Bool
longClosure =
  let end = 10 ^ (30 :: Int)
      ferry = (boat (Every 0 end 1 1))
        { linkState = normalService { closedWindows = [(0, end)] } }
  in withNetwork [ferry] $ \network ->
    arrival (planJourney network defaultPolicy (Request Quay Island 0 Nothing 1)) == Just (end + 1)

lastRun :: Bool
lastRun =
  let ferry = (boat (Every (-3) 6 4 2))
        { linkState = normalService { delayDepartures = 2, delayTravel = 1 } }
  in withNetwork [ferry] $ \network ->
    let route time = planJourney network defaultPolicy (Request Quay Island time Nothing 1)
    in case (route 7, route 8) of
      (Right lastBoat, Left (Unreachable Quay Island [Obstruction (LinkId "ferry") NoDeparture])) ->
        map legScheduledAt (journeyLegs lastBoat) == [Just 5]
          && journeyDeparture lastBoat == 7 && journeyArrival lastBoat == 10
      _ -> False

preferenceFrontier :: Bool
preferenceFrontier =
  let links = [walk "direct" Home Quay 2, walk "via" Home Bank 2, walk "bank" Bank Quay 3]
      policy = Policy (\link -> Permit 0 (if linkId link == LinkId "direct" then 20 else 0)) LeastPenalty
  in withNetwork (boat (Every 6 6 1 2) : links) $ \network ->
    let legacy = planJourney network defaultPolicy (Request Home Island 0 Nothing 1)
        preferred = planJourney network policy (Request Home Island 0 (Just 8) 1)
        combined = planJourney network (policy { routeOrder = TimePlusPenalty })
          (Request Home Island 0 Nothing 1)
        tight = planJourney network policy (Request Home Quay 0 (Just 2) 1)
        preferredLinks = map LinkId ["via", "bank", "ferry"]
    in case (legacy, preferred, combined, tight) of
      (Right early, Right cheap, Right weighted, Right deadline) ->
        map legLink (journeyLegs early) == map LinkId ["direct", "ferry"]
          && map legLink (journeyLegs cheap) == preferredLinks
          && cheap == weighted
          && journeyPenalty cheap == 0
          && journeyPenalty deadline == 20
          && journeyArrival deadline == 2
      _ -> False

failureReasons :: Bool
failureReasons =
  withNetwork [boat (Every 5 5 1 3)] $ \network ->
    let route policy time deadline = planJourney network policy (Request Quay Island time deadline 1)
        choices = defaultPolicy { routeOrder = LeastPenalty }
    in route defaultPolicy 4 (Just 7) == Left (MissedDeadline 7 8)
      && route choices 4 (Just 7) == Left (MissedDeadline 7 8)
      && route defaultPolicy 6 (Just 5) == Left (DeadlinePassed 5 6)
      && route defaultPolicy 6 Nothing
        == Left (Unreachable Quay Island [Obstruction (LinkId "ferry") NoDeparture])
      && route (Policy (const Forbid) Soonest) 4 Nothing
        == Left (Unreachable Quay Island [Obstruction (LinkId "ferry") ForbiddenByPolicy])

inspections :: Bool
inspections =
  let bridge = walk "bridge" Home Quay 2
      service = boat (Timetable [Departure 5 2 0 Nothing])
      edits =
        [ (bridge { linkTo = Bank }, LinkChanged)
        , (service { linkSchedule = Timetable [] }, DepartureRemoved)
        , (service { linkState = normalService { delayDepartures = 2, delayTravel = 1 } }, PassageRetimed 7 10)
        , (service { linkState = normalService { availableSeats = Just 0 } }, PassageBlocked (InsufficientSeats 0))
        , (bridge { linkState = normalService { closedWindows = [(1, 2)] } }, PassageBlocked ClosedDuringTrip)
        ]
  in withNetwork [bridge, service] $ \network ->
    case planJourney network defaultPolicy (Request Home Island 0 Nothing 1) of
      Right journey ->
        null (inspectJourney network journey)
          && map snd (inspectJourney (removeLink (LinkId "bridge") network) journey) == [LinkRemoved]
          && all (matchesEdit network journey) edits
      Left _ -> False
  where
    matchesEdit network journey (edited, issue) =
      case putLink edited network of
        Left _ -> False
        Right changed -> map snd (inspectJourney changed journey) == [issue]

partyNetwork :: [Link Place Mode]
partyNetwork =
  [ walk "straight" Home Square 2
  , walk "via-1" Home Bank 2
  , walk "via-2" Bank Square 2
  , walk "hill" Ridge Square 5
  , walk "quay" Square Quay 1
  , (boat (Every 8 12 4 5)) { linkState = normalService { availableSeats = Just 2 } }
  ]

partyApproachesWithSlack :: Bool
partyApproachesWithSlack =
  withNetwork partyNetwork $ \network ->
    let preference = Policy choose LeastPenalty
        choose link = Permit 0 (if linkId link == LinkId "straight" then 10 else 0)
        travelers = Traveler False Home 0 preference :| [Traveler True Ridge 0 defaultPolicy]
        meeting = Meeting Square Nothing Island (Just 13)
    in case planParty network travelers meeting of
      Right group ->
        partyMeetingAt group == 5
          && journeyArrival (partySharedJourney group) == 13
          && fmap journeyArrival (Map.lookup False (partyApproaches group)) == Just 4
          && sampleParty 4 False group == Just (WaitingAt Square 5)
          && sampleParty 7 True group == Just (WaitingAt Quay 8)
          && sampleParty 13 True group == Just (AtDestination Island)
      Left _ -> False

partyConstraints :: Bool
partyConstraints =
  withNetwork partyNetwork $ \network ->
    let pace link = Permit (if linkMode link == Boat then 3 else 0) 0
        allowed = Traveler 'a' Home 0 (defaultPolicy { useLink = pace })
        walkingOnly = defaultPolicy { useLink = \link -> if linkMode link == Walk then Permit 0 0 else Forbid }
        other policy = Traveler 'b' Ridge 0 policy
        fixed = Meeting Square (Just 9) Island (Just 20)
        group = planParty network (allowed :| [other defaultPolicy]) fixed
        large = planParty network (allowed :| [other defaultPolicy, Traveler 'c' Square 0 defaultPolicy]) fixed
    in either (const False) ((== 20) . journeyArrival . partySharedJourney) group
      && planParty network (allowed :| [other walkingOnly]) fixed
        == Left (CouldNotTravelTogether
          (Unreachable Square Island [Obstruction (LinkId "ferry") ForbiddenByPolicy]))
      && large == Left (CouldNotTravelTogether
          (Unreachable Square Island [Obstruction (LinkId "ferry") (InsufficientSeats 2)]))
      && planParty network (allowed :| [other defaultPolicy]) (fixed { meetingTime = Just 4 })
        == Left (CouldNotMeet 'b' (MissedDeadline 4 5))
      && planParty network (allowed :| [allowed]) fixed == Left (DuplicateTraveler 'a')

validation :: Bool
validation =
  let lane = walk "lane" Home Square 2
      key = linkId lane
      rejects links problem = case buildNetwork places links of
        Left actual -> actual == problem
        Right _ -> False
  in and
    [ rejects [lane, lane] (DuplicateLink key)
    , rejects [lane { linkTo = Outside }] (UnknownEndpoint key Outside)
    , rejects [lane { linkSchedule = OnDemand 0 }] (NonPositiveDuration key 0)
    , rejects [lane { linkSchedule = Every 0 10 0 1 }] (NonPositiveInterval key 0)
    , rejects [lane { linkSchedule = Every 5 3 1 2 }] (ReversedServiceWindow key 5 3)
    , rejects [lane { linkSchedule = Timetable [Departure 8 1 0 Nothing, Departure 8 2 0 Nothing] }]
        (DuplicateDeparture key 8)
    , rejects [lane { linkState = normalService { delayTravel = -1 } }] (NegativeDelay key (-1))
    , rejects [lane { linkState = normalService { availableSeats = Just (-1) } }] (NegativeCapacity key (-1))
    , rejects [lane { linkState = normalService { closedWindows = [(5, 5)] } }] (InvalidClosure key 5 5)
    , withNetwork [lane] $ \network ->
        let route from to people = planJourney network defaultPolicy (Request from to 0 Nothing people)
        in route Outside Home 1 == Left (UnknownOrigin Outside)
          && route Home Outside 1 == Left (UnknownDestination Outside)
          && route Home Square 0 == Left (InvalidPartySize 0)
          && arrival (route Home Home 1) == Just 0
    ]

stableTies :: Bool
stableTies =
  let links = [walk "b" Home Quay 2, walk "a" Home Quay 2, walk "onward" Quay Island 4]
  in withNetwork links $ \first ->
      withNetwork (reverse links) $ \second ->
        let route network = planJourney network defaultPolicy (Request Home Island 0 Nothing 1)
        in case route first of
          Right chosen ->
            map legLink (journeyLegs chosen) == map LinkId ["a", "onward"]
              && Right chosen == route second
          Left _ -> False

-- The reference advances one tick at a time. Its state holds the cheapest
-- way to occupy each place at precisely that tick, including explicit waits.
-- The planner can skip long waits and retain only nondominated arrival labels.
reference
  :: [Link Place Mode]
  -> Policy Place Mode
  -> Request Place
  -> Tick
  -> Maybe (Integer, Tick)
reference links policy request limit =
  case sort scores of
    [] -> Nothing
    best : _ -> Just best
  where
    start = requestReadyAt request
    goal = requestDestination request
    initial = Map.singleton (start, requestOrigin request) 0
    states = foldl advance initial [start .. limit]
    advance state time = foldl (occupy time) state places
    occupy time state place = case Map.lookup (time, place) state of
      Nothing -> state
      Just paid ->
        let next =
              ((time + 1, place), paid)
                : [ ((time + duration, linkTo link), paid + charge)
                  | link <- links
                  , linkFrom link == place
                  , Permit extra penalty <- [useLink policy link]
                  , let charge = toInteger penalty
                  , (duration, _) <- departuresAt (requestPartySize request) link time (toInteger extra)
                  ]
        in foldl add state next
    add state ((time, place), paid)
      | time <= limit = Map.insertWith min (time, place) paid state
      | otherwise = state
    scores =
      [ score policy time paid
      | time <- [start .. limit]
      , Just paid <- [Map.lookup (time, goal) states]
      ]

-- Enumerate legal departure times and check each tick of the trip.
departuresAt :: Int -> Link Place Mode -> Tick -> Tick -> [(Tick, Maybe Tick)]
departuresAt people link actual extra =
  [ (total, run)
  | (duration, seats, run) <- departures
  , all (maybe True (>= people)) [seats, availableSeats state]
  , let total = duration + delayTravel state + extra
  , all open [actual .. actual + total - 1]
  ]
  where
    state = linkState link
    nominal = actual - delayDepartures state
    open tick = all (\(begin, end) -> tick < begin || tick >= end) (closedWindows state)
    departures = case linkSchedule link of
      OnDemand duration -> [(duration, Nothing, Nothing)]
      Every first final period duration ->
        [(duration, Nothing, Just nominal) | any (== nominal) (takeWhile (<= final) [first, first + period ..])]
      Timetable runs ->
        [ (departureDuration run, departureSeats run, Just (departureAt run))
        | run <- runs
        , nominal == departureAt run + departureDelay run
        ]

validPath :: [Link Place Mode] -> Policy Place Mode -> Request Place -> Journey Place Mode -> Bool
validPath links policy request journey =
  go (requestOrigin request) (requestReadyAt request) 0 (journeyLegs journey)
  where
    go place time paid [] =
      place == requestDestination request && time == journeyArrival journey && paid == journeyPenalty journey
    go place time paid (leg : rest) = or
      [ go (legTo leg) (legArrival leg) (paid + penalty) rest
      | link <- links
      , linkId link == legLink leg
      , linkFrom link == place && legFrom leg == place
      , linkTo link == legTo leg && linkMode link == legMode leg
      , legDeparture leg >= time
      , Permit extra penalty <- [useLink policy link]
      , (legArrival leg - legDeparture leg, legScheduledAt leg) `elem`
          departuresAt (requestPartySize request) link (legDeparture leg) (toInteger extra)
      ]

score :: Policy place mode -> Tick -> Integer -> (Integer, Tick)
score policy time penalty = case routeOrder policy of
  Soonest -> (time, time)
  LeastPenalty -> (penalty, time)
  TimePlusPenalty -> (time + penalty, time)

referenceCases :: Bool
referenceCases =
  and
    [ withNetwork (links variant) $ \network ->
        let rules = policy variant order
            request = Request home destination ready (Just deadline) people
            planned = either (const Nothing) Just (planJourney network rules request)
            actual = fmap (\route -> score rules (journeyArrival route) (toInteger (journeyPenalty route))) planned
        in actual == reference (links variant) rules request deadline
             && maybe True (validPath (links variant) rules request) planned
    | variant <- [0 .. 7]
    , order <- [Soonest, LeastPenalty, TimePlusPenalty]
    , (home, destination) <- [(Home, Island), (Bank, Ridge), (Island, Quay)]
    , ready <- [-2, 0, 5, 11]
    , deadline <- [12, 20]
    , people <- [1, 2]
    ]
  where
    links variant =
      [ walk "access" Home Quay (2 + mod variant 3)
      , walk "bank" Home Bank 1
      , walk "detour" Bank Quay 4
      , walk "return" Quay Home 3
      , walk "far" Island Ridge 2
      , (boat (Timetable [Departure 2 5 variant (Just 1), Departure 6 3 1 (Just 2),
          Departure 9 8 0 Nothing, Departure 12 2 0 Nothing]))
          { linkState = normalService { closedWindows = [(3 + variant, 4 + variant)] } }
      , (Link (LinkId "shortcut") Bank Ridge Boat (Every 1 16 4 2) normalService)
          { linkState = normalService { delayDepartures = mod variant 3, availableSeats = Just 1 } }
      , Link (LinkId "return-ferry") Island Quay Boat (Every 2 15 3 2)
          (normalService { closedWindows = [(5, 8)], delayTravel = mod variant 2 })
      ]

    policy variant order = Policy choose order
      where
        choose link
          | variant == 3 && linkMode link == Boat = Forbid
          | linkId link == LinkId "access" = Permit 0 5
          | linkMode link == Walk = Permit (fromInteger (mod variant 2)) 1
          | otherwise = Permit 0 0
