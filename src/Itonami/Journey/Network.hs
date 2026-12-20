module Itonami.Journey.Network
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
  , hasPlace
  , linksFrom
  , lookupLink
  , PreparedLink
  , linkDefinition
  , BlockReason (..)
  , Trip (..)
  , nextTrip
  , tripForDeparture
  ) where

import Control.Monad (foldM)
import qualified Data.Foldable as Foldable
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- | An absolute time on the game's clock. Durations use the same units.
type Tick = Integer

-- | Stable identity of a directed link across network snapshots.
newtype LinkId = LinkId String
  deriving (Eq, Ord, Show)

-- | A run in an explicit timetable. Its scheduled time identifies it
-- within the link. Its actual departure includes both applicable delays.
data Departure = Departure
  { departureAt :: !Tick
  , departureDuration :: !Tick
  , departureDelay :: !Tick
  , departureSeats :: !(Maybe Int)
  }
  deriving (Eq, Show)

-- | Travel can start on demand or follow a schedule. 'Every' takes
-- the first time, the inclusive last bound, the interval, and the duration.
data Schedule
  = OnDemand !Tick
  | Every !Tick !Tick !Tick !Tick
  | Timetable ![Departure]
  deriving (Eq, Show)

-- | Closures cover half-open intervals. A passage must fit outside all
-- closures. 'Nothing' gives unlimited seats. Departure delay applies to
-- scheduled service and travel delay applies to all movement.
data ServiceState = ServiceState
  { closedWindows :: ![(Tick, Tick)]
  , delayDepartures :: !Tick
  , delayTravel :: !Tick
  , availableSeats :: !(Maybe Int)
  }
  deriving (Eq, Show)

-- | An open link, running on time, with unrestricted capacity.
normalService :: ServiceState
normalService = ServiceState [] 0 0 Nothing

-- | A directed connection. The game supplies the place and mode types.
data Link place mode = Link
  { linkId :: !LinkId
  , linkFrom :: !place
  , linkTo :: !place
  , linkMode :: !mode
  , linkSchedule :: !Schedule
  , linkState :: !ServiceState
  }
  deriving (Eq, Show)

data NetworkError place
  = DuplicateLink !LinkId
  | UnknownEndpoint !LinkId !place
  | NonPositiveDuration !LinkId !Tick
  | NonPositiveInterval !LinkId !Tick
  | ReversedServiceWindow !LinkId !Tick !Tick
  | DuplicateDeparture !LinkId !Tick
  | NegativeDelay !LinkId !Tick
  | NegativeCapacity !LinkId !Int
  | InvalidClosure !LinkId !Tick !Tick
  deriving (Eq, Show)

-- | A validated snapshot. Its adjacency index is shared by all route queries.
data Network place mode = Network
  { knownPlaces :: !(Set place)
  , linksById :: !(Map LinkId (PreparedLink place mode))
  , outgoingLinks :: !(Map place (Map LinkId (PreparedLink place mode)))
  }

data PreparedLink place mode = PreparedLink
  { linkDefinition :: !(Link place mode)
  , linkClosures :: !(Map Tick Tick)
  , serviceCapacity :: !(Maybe Int)
  , preparedSchedule :: !PreparedSchedule
  }

data PreparedSchedule
  = Anytime !Tick
  | Recurring !Tick !Tick !Tick !Tick !Tick
  | Listed !(Map Tick Trip) !(Map (Tick, Maybe Tick) Trip)

data Trip = Trip
  { tripScheduledAt :: !(Maybe Tick)
  , tripDeparture :: !Tick
  , tripArrival :: !Tick
  , tripSeats :: !(Maybe Int)
  }

-- | Why a connection offered no usable passage for the request.
data BlockReason
  = NoDeparture
  | ClosedDuringTrip
  | InsufficientSeats !Int
  | ForbiddenByPolicy
  deriving (Eq, Ord, Show)

-- | Index the connections after validating their times, capacities,
-- endpoints and identities. Include isolated places in the first argument.
buildNetwork
  :: Ord place
  => [place]
  -> [Link place mode]
  -> Either (NetworkError place) (Network place mode)
buildNetwork places = foldM insert (Network (Set.fromList places) Map.empty Map.empty)
  where
    insert network link
      | Map.member (linkId link) (linksById network) = Left (DuplicateLink (linkId link))
      | otherwise = putLink link network

-- | Insert or replace a link using its ID. Existing queries can keep
-- their original snapshot. Replacing a link can also change its endpoints.
putLink
  :: Ord place
  => Link place mode
  -> Network place mode
  -> Either (NetworkError place) (Network place mode)
putLink link network = do
  let key = linkId link
  validate (hasPlace network (linkFrom link)) (UnknownEndpoint key (linkFrom link))
  validate (hasPlace network (linkTo link)) (UnknownEndpoint key (linkTo link))
  prepared <- prepare link
  let withoutOld = removeLink key network
      insertOutgoing = Just . Map.insert key prepared . maybe Map.empty id
  pure withoutOld
    { linksById = Map.insert key prepared (linksById withoutOld)
    , outgoingLinks = Map.alter insertOutgoing (linkFrom link) (outgoingLinks withoutOld)
    }

-- | Remove a directed link. Removing an absent ID is harmless.
removeLink :: Ord place => LinkId -> Network place mode -> Network place mode
removeLink key network =
  case lookupLink network key of
    Nothing -> network
    Just previous -> network
      { linksById = Map.delete key (linksById network)
      , outgoingLinks =
          Map.update removeOutgoing (linkFrom (linkDefinition previous)) (outgoingLinks network)
      }
  where
    removeOutgoing adjacent =
      let remaining = Map.delete key adjacent
      in if Map.null remaining then Nothing else Just remaining

hasPlace :: Ord place => Network place mode -> place -> Bool
hasPlace network place = Set.member place (knownPlaces network)

linksFrom :: Ord place => Network place mode -> place -> [PreparedLink place mode]
linksFrom network place = maybe [] Map.elems (Map.lookup place (outgoingLinks network))

lookupLink :: Network place mode -> LinkId -> Maybe (PreparedLink place mode)
lookupLink network key = Map.lookup key (linksById network)

prepare :: Link place mode -> Either (NetworkError place) (PreparedLink place mode)
prepare link = do
  validateDelay (delayDepartures state)
  validateDelay (delayTravel state)
  validateCapacity (availableSeats state)
  mapM_ validateClosure (closedWindows state)
  schedule <- case linkSchedule link of
    OnDemand duration -> do
      validateDuration duration
      pure (Anytime (duration + delayTravel state))
    Every first final period duration -> do
      validate (final >= first) (ReversedServiceWindow key first final)
      validate (period > 0) (NonPositiveInterval key period)
      validateDuration duration
      pure (Recurring first final period (delayDepartures state) (duration + delayTravel state))
    Timetable departures -> do
      nominal <- foldM insertDeparture Map.empty departures
      let chronological = Map.fromList
            [ ((tripDeparture trip, tripScheduledAt trip), trip)
            | trip <- Map.elems nominal
            ]
      pure (Listed nominal chronological)
  pure PreparedLink
    { linkDefinition = link
    , linkClosures = mergeClosures (closedWindows state)
    , serviceCapacity = availableSeats state
    , preparedSchedule = schedule
    }
  where
    state = linkState link
    key = linkId link
    validateDuration duration = validate (duration > 0) (NonPositiveDuration key duration)
    validateDelay delay = validate (delay >= 0) (NegativeDelay key delay)
    validateCapacity = mapM_ (\capacity -> validate (capacity >= 0) (NegativeCapacity key capacity))
    validateClosure (begin, end) = validate (begin < end) (InvalidClosure key begin end)
    insertDeparture trips departure = do
      let scheduled = departureAt departure
          actual = scheduled + delayDepartures state + departureDelay departure
          arrival = actual + departureDuration departure + delayTravel state
      validate (Map.notMember scheduled trips) (DuplicateDeparture key scheduled)
      validateDuration (departureDuration departure)
      validateDelay (departureDelay departure)
      validateCapacity (departureSeats departure)
      pure (Map.insert scheduled (Trip (Just scheduled) actual arrival (departureSeats departure)) trips)

validate :: Bool -> problem -> Either problem ()
validate condition problem
  | condition = Right ()
  | otherwise = Left problem

mergeClosures :: [(Tick, Tick)] -> Map Tick Tick
mergeClosures =
  Map.fromDistinctAscList . reverse . Foldable.foldl' merge [] . Map.toAscList . Map.fromListWith max
  where
    merge ((begin, end) : finished) (nextBegin, nextEnd)
      | nextBegin <= end = (begin, max end nextEnd) : finished
    merge finished window = window : finished

-- The latest closure beginning before arrival has the latest end of
-- all possible conflicts. The intervals are disjoint after normalization.
closureEnd :: PreparedLink place mode -> Trip -> Maybe Tick
closureEnd link trip = do
  (_, end) <- Map.lookupLT (tripArrival trip) (linkClosures link)
  if end > tripDeparture trip then Just end else Nothing

checkSeats :: Int -> Maybe Int -> Either BlockReason ()
checkSeats people = mapM_ (\seats -> validate (people <= seats) (InsufficientSeats seats))

checkTrip :: PreparedLink place mode -> Int -> Trip -> Either BlockReason Trip
checkTrip link people trip = do
  checkSeats people (tripSeats trip)
  case closureEnd link trip of
    Nothing -> Right trip
    Just _ -> Left ClosedDuringTrip

withExtraTime :: Tick -> Trip -> Trip
withExtraTime extra trip = trip { tripArrival = tripArrival trip + extra }

-- | Earliest arrival over all departures the party can take. An explicit
-- timetable can overtake itself, so search continues while a later run
-- could still improve arrival.
nextTrip
  :: PreparedLink place mode
  -> Int
  -> Tick
  -> Tick
  -> Either BlockReason Trip
nextTrip link people extra ready = do
  checkSeats people (serviceCapacity link)
  case preparedSchedule link of
    Anytime duration ->
      acrossClosures (\start -> Just (Trip Nothing start (start + duration + extra) Nothing))
    Recurring first final period delay duration ->
      acrossClosures $ \start ->
        let index = max 0 (div (start - first - delay + period - 1) period)
            scheduled = first + index * period
            actual = scheduled + delay
        in if scheduled <= final
             then Just (Trip (Just scheduled) actual (actual + duration + extra) Nothing)
             else Nothing
    Listed _ chronological ->
      let (_, _, later) = Map.splitLookup (ready, Nothing) chronological
      in bestListed (Left NoDeparture) (Map.elems later)
  where
    acrossClosures propose = search NoDeparture ready
      where
        search unavailable start = case propose start of
          Nothing -> Left unavailable
          Just trip -> case closureEnd link trip of
            Nothing -> Right trip
            Just end -> search ClosedDuringTrip end

    bestListed best [] = best
    bestListed best (run : later)
      | Right incumbent <- best
      , tripDeparture run >= tripArrival incumbent = best
      | otherwise =
          let result = checkTrip link people (withExtraTime extra run)
          in bestListed (prefer best result) later

    prefer left right = case (left, right) of
      (Right previous, Right candidate)
        | tripArrival candidate < tripArrival previous -> right
      (Right _, _) -> left
      (_, Right _) -> right
      (Left first, Left second) -> Left (max first second)

-- | Check the original run. For on-demand movement the final parameter
-- is the planned departure itself. An absent run has no matching schedule.
tripForDeparture
  :: PreparedLink place mode
  -> Int
  -> Tick
  -> Maybe Tick
  -> Tick
  -> Maybe (Either BlockReason Trip)
tripForDeparture link people extra nominal departure = do
  trip <- case (preparedSchedule link, nominal) of
    (Anytime duration, Nothing) ->
      Just (Trip Nothing departure (departure + duration) Nothing)
    (Recurring first final period delay duration, Just scheduled)
      | first <= scheduled && scheduled <= final
      , mod (scheduled - first) period == 0 ->
          let actual = scheduled + delay
          in Just (Trip nominal actual (actual + duration) Nothing)
    (Listed nominalRuns _, Just scheduled) -> Map.lookup scheduled nominalRuns
    _ -> Nothing
  pure $ do
    checkSeats people (serviceCapacity link)
    checkTrip link people (withExtraTime extra trip)
