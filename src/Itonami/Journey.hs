-- | Plan and sample movement on a game's clock. The caller supplies locations,
-- travel modes, access rules and the current snapshot of each connection.
module Itonami.Journey
  ( Tick
  , LinkId (..)
  , Departure (..)
  , Schedule (..)
  , ServiceState (..)
  , normalService
  , Link (..)
  , Network
  , NetworkError (..)
  , buildNetwork
  , putLink
  , removeLink
  , Request (..)
  , LinkUse (..)
  , RouteOrder (..)
  , Policy (..)
  , defaultPolicy
  , BlockReason (..)
  , Obstruction (..)
  , RouteFailure (..)
  , Leg
  , legLink
  , legFrom
  , legTo
  , legMode
  , legDeparture
  , legArrival
  , legScheduledAt
  , Journey
  , journeyOrigin
  , journeyDestination
  , journeyReadyAt
  , journeyDeparture
  , journeyArrival
  , journeyPenalty
  , journeyLegs
  , planJourney
  , LegIssue (..)
  , inspectJourney
  , Movement (..)
  , sampleJourney
  , Traveler (..)
  , Meeting (..)
  , PartyFailure (..)
  , PartyPlan
  , partyMeetingAt
  , partySharedJourney
  , partyApproaches
  , planParty
  , planPartyWith
  , sampleParty
  ) where

import qualified Data.Foldable as Foldable
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Ratio ((%))
import Data.Set (Set)
import qualified Data.Set as Set
import Itonami.Journey.Network
import Numeric.Natural (Natural)

-- | Start and deadline are inclusive. A request for a party counts every
-- member against the remaining seats on each passage.
data Request place = Request
  { requestOrigin :: !place
  , requestDestination :: !place
  , requestReadyAt :: !Tick
  , requestArriveBy :: !(Maybe Tick)
  , requestPartySize :: !Int
  }
  deriving (Eq, Show)

-- | The game can reject a link or allow it with additional travel time
-- and a preference penalty. Both quantities are nonnegative.
data LinkUse = Forbid | Permit !Natural !Natural
  deriving (Eq, Show)

data RouteOrder
  = Soonest         -- ^ Minimize arrival time.
  | LeastPenalty    -- ^ Minimize total penalty, then arrival time.
  | TimePlusPenalty -- ^ Minimize arrival plus total penalty, then arrival.
  deriving (Eq, Show)

-- | A policy is evaluated against each link in the snapshot. It can
-- close over traveler attributes such as permissions and walking pace.
data Policy place mode = Policy
  { useLink :: Link place mode -> LinkUse
  , routeOrder :: !RouteOrder
  }

-- | Every link is allowed, and the earliest arrival wins.
defaultPolicy :: Policy place mode
defaultPolicy = Policy (const (Permit 0 0)) Soonest

-- | A connection that offered no passage at a reached place.
data Obstruction = Obstruction !LinkId !BlockReason
  deriving (Eq, Ord, Show)

data RouteFailure place
  = UnknownOrigin !place
  | UnknownDestination !place
  | InvalidPartySize !Int
  | DeadlinePassed !Tick !Tick    -- ^ Deadline and ready time.
  | MissedDeadline !Tick !Tick   -- ^ Deadline and earliest possible arrival.
  | Unreachable !place !place ![Obstruction]
  deriving (Eq, Show)

-- | A timed traversal of one directed link.
data Leg place mode = Leg
  { plannedLink :: !LinkId
  , plannedFrom :: !place
  , plannedTo :: !place
  , plannedMode :: !mode
  , plannedDeparture :: !Tick
  , plannedArrival :: !Tick
  , plannedRun :: !(Maybe Tick)
  , plannedExtraTime :: !Tick
  }
  deriving (Eq, Show)

legLink :: Leg place mode -> LinkId
legLink = plannedLink

legFrom :: Leg place mode -> place
legFrom = plannedFrom

legTo :: Leg place mode -> place
legTo = plannedTo

legMode :: Leg place mode -> mode
legMode = plannedMode

legDeparture :: Leg place mode -> Tick
legDeparture = plannedDeparture

legArrival :: Leg place mode -> Tick
legArrival = plannedArrival

-- | Identity of the scheduled run before delay. On-demand movement has
-- no scheduled run.
legScheduledAt :: Leg place mode -> Maybe Tick
legScheduledAt = plannedRun

-- | The plan and its timetable as calculated from one network snapshot.
data Journey place mode = Journey
  { plannedOrigin :: !place
  , plannedDestination :: !place
  , plannedReadyAt :: !Tick
  , plannedJourneyDeparture :: !Tick
  , plannedJourneyArrival :: !Tick
  , plannedPenalty :: !Natural
  , plannedPartySize :: !Int
  , legsByDeparture :: Map Tick (Leg place mode)
  }
  deriving (Eq, Show)

journeyOrigin :: Journey place mode -> place
journeyOrigin = plannedOrigin

journeyDestination :: Journey place mode -> place
journeyDestination = plannedDestination

journeyReadyAt :: Journey place mode -> Tick
journeyReadyAt = plannedReadyAt

-- | The actual departure of the first leg, or the ready time for a
-- journey that stays at its origin.
journeyDeparture :: Journey place mode -> Tick
journeyDeparture = plannedJourneyDeparture

journeyArrival :: Journey place mode -> Tick
journeyArrival = plannedJourneyArrival

journeyPenalty :: Journey place mode -> Natural
journeyPenalty = plannedPenalty

-- | Legs in traversal order.
journeyLegs :: Journey place mode -> [Leg place mode]
journeyLegs = Map.elems . legsByDeparture

-- | Plan the best journey according to the chosen order. A latest arrival
-- filters feasible journeys. A missed deadline includes the earliest
-- possible arrival so the caller can decide whether to reschedule.
planJourney
  :: Ord place
  => Network place mode
  -> Policy place mode
  -> Request place
  -> Either (RouteFailure place) (Journey place mode)
planJourney network policy request
  | not (hasPlace network origin) = Left (UnknownOrigin origin)
  | not (hasPlace network destination) = Left (UnknownDestination destination)
  | requestPartySize request <= 0 = Left (InvalidPartySize (requestPartySize request))
  | Just deadline <- cutoff
  , deadline < ready = Left (DeadlinePassed deadline ready)
  | routeOrder policy == Soonest = earliest
  | otherwise = case search network policy request cutoff of
      Right journey -> Right journey
      Left _ | Just _ <- cutoff -> earliest
      Left obstructions -> unreachable obstructions
  where
    origin = requestOrigin request
    destination = requestDestination request
    ready = requestReadyAt request
    cutoff = requestArriveBy request
    unreachable = Left . Unreachable origin destination . Set.toAscList

    earliest = case search network (policy { routeOrder = Soonest }) request Nothing of
      Left obstructions -> unreachable obstructions
      Right journey
        | Just deadline <- cutoff
        , journeyArrival journey > deadline -> Left (MissedDeadline deadline (journeyArrival journey))
        | otherwise -> Right journey

data Label place mode = Label
  { labelPlace :: !place
  , labelArrival :: !Tick
  , labelPenalty :: !Natural
  , reversedLegs :: ![Leg place mode]
  }

type Priority place = (Integer, Tick, place, Natural)

data SearchState place mode = SearchState
  { pending :: !(Map (Priority place) (Label place mode))
  , alternatives :: !(Map place (Map Tick Natural))
  , blockers :: !(Set Obstruction)
  }

-- Since a resident can wait, an earlier arrival can catch every passage a
-- later arrival can catch. Keep the earlier label unless the later one
-- offers a lower penalty that might matter to the final route.
search
  :: Ord place
  => Network place mode
  -> Policy place mode
  -> Request place
  -> Maybe Tick
  -> Either (Set Obstruction) (Journey place mode)
search network policy request cutoff =
  visit (offer order startingPoint (SearchState Map.empty Map.empty Set.empty))
  where
    order = routeOrder policy
    size = requestPartySize request
    startingPoint = Label (requestOrigin request) (requestReadyAt request) 0 []

    visit state = case Map.minView (pending state) of
      Nothing -> Left (blockers state)
      Just (label, later)
        | not (isCurrent label) -> visit remaining
        | labelPlace label == requestDestination request -> Right (finish request label)
        | otherwise -> visit $ Foldable.foldl' (extend label) remaining (linksFrom network (labelPlace label))
        where
          remaining = state { pending = later }
          isCurrent current =
            (Map.lookup (labelPlace current) (alternatives state)
              >>= Map.lookup (labelArrival current)) == Just (countedPenalty order current)

    extend label state prepared =
      case useLink policy link of
        Forbid -> blocked ForbiddenByPolicy
        Permit extra price ->
          case nextTrip prepared size (toInteger extra) (labelArrival label) of
            Left reason -> blocked reason
            Right trip
              | maybe False (tripArrival trip >) cutoff -> state
              | otherwise ->
                  let leg = Leg
                        { plannedLink = linkId link
                        , plannedFrom = linkFrom link
                        , plannedTo = linkTo link
                        , plannedMode = linkMode link
                        , plannedDeparture = tripDeparture trip
                        , plannedArrival = tripArrival trip
                        , plannedRun = tripScheduledAt trip
                        , plannedExtraTime = toInteger extra
                        }
                      candidate = Label
                        (linkTo link) (tripArrival trip) (labelPenalty label + price)
                        (leg : reversedLegs label)
                  in offer order candidate state
      where
        link = linkDefinition prepared
        blocked reason = state { blockers = Set.insert (Obstruction (linkId link) reason) (blockers state) }

countedPenalty :: RouteOrder -> Label place mode -> Natural
countedPenalty Soonest = const 0
countedPenalty _ = labelPenalty

offer :: Ord place => RouteOrder -> Label place mode -> SearchState place mode -> SearchState place mode
offer order label state =
  case Map.lookupLE arrival existing of
    Just (_, previous) | previous <= penalty -> state
    _ ->
      let remaining = dropDominated (Map.insert arrival penalty existing)
          score = case order of
            Soonest -> arrival
            LeastPenalty -> toInteger penalty
            TimePlusPenalty -> arrival + toInteger penalty
      in state
        { pending = Map.insert (score, arrival, place, penalty) label (pending state)
        , alternatives = Map.insert place remaining (alternatives state)
        }
  where
    place = labelPlace label
    arrival = labelArrival label
    penalty = countedPenalty order label
    existing = Map.findWithDefault Map.empty place (alternatives state)

    -- The frontier has strictly decreasing penalties as arrival increases.
    dropDominated frontier = case Map.lookupGT arrival frontier of
      Just (later, price) | price >= penalty -> dropDominated (Map.delete later frontier)
      _ -> frontier

finish :: Request place -> Label place mode -> Journey place mode
finish request label =
  let legs = reverse (reversedLegs label)
      depart = case legs of
        [] -> requestReadyAt request
        first : _ -> legDeparture first
  in Journey
    { plannedOrigin = requestOrigin request
    , plannedDestination = requestDestination request
    , plannedReadyAt = requestReadyAt request
    , plannedJourneyDeparture = depart
    , plannedJourneyArrival = labelArrival label
    , plannedPenalty = labelPenalty label
    , plannedPartySize = requestPartySize request
    , legsByDeparture = Map.fromDistinctAscList [(legDeparture leg, leg) | leg <- legs]
    }

data LegIssue
  = LinkRemoved
  | LinkChanged
  | DepartureRemoved
  | PassageBlocked !BlockReason
  | PassageRetimed !Tick !Tick -- ^ Updated departure and arrival.
  deriving (Eq, Show)

-- | Check each planned traversal against a newer snapshot, using the
-- original party size and travel allowance. Results follow the journey.
inspectJourney
  :: (Eq place, Eq mode)
  => Network place mode
  -> Journey place mode
  -> [(Leg place mode, LegIssue)]
inspectJourney network journey = mapMaybe inspect (journeyLegs journey)
  where
    inspect leg =
      let issue = case lookupLink network (legLink leg) of
            Nothing -> Just LinkRemoved
            Just prepared
              | let link = linkDefinition prepared
              , linkFrom link /= legFrom leg || linkTo link /= legTo leg || linkMode link /= legMode leg
                -> Just LinkChanged
              | otherwise -> compareTrip leg prepared
      in fmap (leg,) issue

    compareTrip leg prepared =
      case tripForDeparture prepared (plannedPartySize journey) (plannedExtraTime leg)
             (legScheduledAt leg) (legDeparture leg) of
        Nothing -> Just DepartureRemoved
        Just (Left reason) -> Just (PassageBlocked reason)
        Just (Right trip)
          | tripDeparture trip /= legDeparture leg || tripArrival trip /= legArrival leg
            -> Just (PassageRetimed (tripDeparture trip) (tripArrival trip))
          | otherwise -> Nothing

data Movement place mode
  = BeforeJourney !place !Tick         -- ^ Origin and ready tick.
  | WaitingAt !place !Tick             -- ^ Place and next departure.
  | Traveling !(Leg place mode) !Double -- ^ Leg and fractional progress.
  | AtDestination !place
  deriving (Eq, Show)

-- | Sample the plan at an absolute tick. At departure a leg starts at
-- progress zero. At arrival the resident waits, starts the next leg, or
-- reaches the final destination.
sampleJourney :: Tick -> Journey place mode -> Movement place mode
sampleJourney time journey
  | time < journeyReadyAt journey =
      BeforeJourney (journeyOrigin journey) (journeyReadyAt journey)
  | time >= journeyArrival journey = AtDestination (journeyDestination journey)
  | Just (_, leg) <- Map.lookupLE time (legsByDeparture journey)
  , time < legArrival leg =
      Traveling leg (fromRational ((time - legDeparture leg) % (legArrival leg - legDeparture leg)))
  | Just (next, leg) <- Map.lookupGT time (legsByDeparture journey) =
      WaitingAt (legFrom leg) next
  | otherwise = AtDestination (journeyDestination journey)

-- | A traveler has a location, a ready tick, and the rules for their own
-- legs as well as the shared portion of a party journey.
data Traveler person place mode = Traveler
  { travelerId :: !person
  , travelerPlace :: !place
  , travelerReadyAt :: !Tick
  , travelerPolicy :: !(Policy place mode)
  }

-- | An optional fixed meeting tick and a deadline at the final destination.
-- Without a fixed tick, the group forms as early as all members can meet.
data Meeting place = Meeting
  { meetingPlace :: !place
  , meetingTime :: !(Maybe Tick)
  , meetingDestination :: !place
  , meetingArriveBy :: !(Maybe Tick)
  }
  deriving (Eq, Show)

data PartyFailure person place
  = DuplicateTraveler !person
  | CouldNotMeet !person !(RouteFailure place)
  | CouldNotTravelTogether !(RouteFailure place)
  deriving (Eq, Show)

data PartyPlan person place mode = PartyPlan
  { plannedApproaches :: !(Map person (Journey place mode))
  , plannedTogether :: !(Journey place mode)
  }
  deriving (Eq, Show)

partyMeetingAt :: PartyPlan person place mode -> Tick
partyMeetingAt = journeyReadyAt . plannedTogether

partySharedJourney :: PartyPlan person place mode -> Journey place mode
partySharedJourney = plannedTogether

partyApproaches :: PartyPlan person place mode -> Map person (Journey place mode)
partyApproaches = plannedApproaches

-- | Plan each traveler's approach and minimize the shared arrival time.
planParty
  :: (Ord place, Ord person)
  => Network place mode
  -> NonEmpty (Traveler person place mode)
  -> Meeting place
  -> Either (PartyFailure person place) (PartyPlan person place mode)
planParty network = planPartyWith network Soonest

-- | Plan a party using an explicit ranking for its shared journey.
-- Every member must allow a shared link. The largest travel allowance
-- sets its pace, and penalties sum across members.
planPartyWith
  :: (Ord place, Ord person)
  => Network place mode
  -> RouteOrder
  -> NonEmpty (Traveler person place mode)
  -> Meeting place
  -> Either (PartyFailure person place) (PartyPlan person place mode)
planPartyWith network order travelers meeting = do
  checkMembers Set.empty (NonEmpty.toList travelers)
  (meet, approaches) <- case meetingTime meeting of
    Just fixed -> do
      scheduled <- traverse (\member -> approach (travelerPolicy member) (Just fixed) member) travelers
      pure (fixed, scheduled)
    Nothing -> do
      fastest <- traverse (\member -> approach (soonest member) Nothing member) travelers
      let firstMeeting = maximum (fmap journeyArrival fastest)
      preferred <- traverse (preferApproach firstMeeting) (NonEmpty.zip travelers fastest)
      pure (firstMeeting, preferred)
  let sharedRequest =
        Request (meetingPlace meeting) (meetingDestination meeting) meet
          (meetingArriveBy meeting) (NonEmpty.length travelers)
  case planJourney network (Policy sharedUse order) sharedRequest of
    Left failure -> Left (CouldNotTravelTogether failure)
    Right shared -> Right $ PartyPlan
      (Map.fromList (NonEmpty.toList (NonEmpty.zip (fmap travelerId travelers) approaches)))
      shared
  where
    checkMembers _ [] = Right ()
    checkMembers seen (member : rest)
      | Set.member (travelerId member) seen = Left (DuplicateTraveler (travelerId member))
      | otherwise = checkMembers (Set.insert (travelerId member) seen) rest

    soonest member = (travelerPolicy member) { routeOrder = Soonest }

    approach policy cutoff member =
      case planJourney network policy (Request (travelerPlace member) (meetingPlace meeting)
             (travelerReadyAt member) cutoff 1) of
        Left failure -> Left (CouldNotMeet (travelerId member) failure)
        Right journey -> Right journey

    preferApproach time (member, earliest)
      | routeOrder (travelerPolicy member) == Soonest = Right earliest
      | otherwise = approach (travelerPolicy member) (Just time) member

    sharedUse link = Foldable.foldl' combine (Permit 0 0) travelers
      where
        combine Forbid _ = Forbid
        combine (Permit extra price) member = case useLink (travelerPolicy member) link of
          Forbid -> Forbid
          Permit memberExtra memberPrice -> Permit (max extra memberExtra) (price + memberPrice)

-- | Track a member through their approach, the wait at the meeting point,
-- and the shared journey. Unknown members return 'Nothing'.
sampleParty
  :: Ord person
  => Tick
  -> person
  -> PartyPlan person place mode
  -> Maybe (Movement place mode)
sampleParty time person party = do
  approach <- Map.lookup person (partyApproaches party)
  let group = partySharedJourney party
  pure
    ( if time >= partyMeetingAt party
        then sampleJourney time group
        else if time >= journeyArrival approach
          then WaitingAt (journeyOrigin group) (journeyDeparture group)
          else sampleJourney time approach
    )
