module Itonami.Mind.Memory
  ( Tick
  , Mind
  , newMind
  , observe
  , Outcome(..)
  , recordOutcome
  , Belief(..)
  , BeliefSource(..)
  , beliefs
  , Experience(..)
  , experienceOf
  , estimatedSuccess
  , Knowledge
  , knowledge
  , knows
  , truthOf
  , knownLiterals
  , projectEffects
  ) where

import qualified Data.Foldable as Foldable
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Ratio ((%))
import Data.Word (Word64)
import Numeric.Natural (Natural)

import Itonami.Mind.Perception
  ( Literal(..)
  , Observation
  , Sense
  , observationLiteral
  , observationSense
  , observationStrength
  )

type Tick = Word64

data BeliefSource = StartingKnowledge | Sensed !Sense !Double | ConfirmedOutcome
  deriving (Eq, Ord, Show)

data Belief = Belief
  { beliefTruth :: !(Maybe Bool)
  , beliefTick :: !(Maybe Tick)
  , beliefSource :: !BeliefSource
  } deriving (Eq, Show)

data Experience = Experience
  { successfulAttempts :: !Natural
  , failedAttempts :: !Natural
  } deriving (Eq, Show)

data Mind fact = Mind
  { retentionSpan :: !Tick
  , latestTick :: !Tick
  , evidence :: !(Map fact Belief)
  , experience :: !(Map String Experience)
  } deriving (Eq, Show)

-- | Create an actor with a maximum evidence age in ticks. Starting knowledge
-- has no expiry and can be revised by later evidence. Experience starts empty.
newMind :: Ord fact => Tick -> [Literal fact] -> Mind fact
newMind spanTicks initial =
  Mind spanTicks 0 (evidenceMap Nothing StartingKnowledge initial) Map.empty

-- | Update one actor's beliefs from a batch of evidence. An empty batch
-- advances the clock and can expire old evidence. Calls with an older tick
-- leave the mind as it was.
--
-- At equal ticks, confirmed outcomes take precedence over sight, which takes
-- precedence over hearing. Within a sense, stronger observations take
-- precedence. Conflicting evidence with the same precedence is inconclusive.
observe :: Ord fact => Tick -> [Observation fact] -> Mind fact -> Mind fact
observe tick observations mind
  | tick < latestTick mind = mind
  | otherwise =
      let advanced = advanceTo tick mind
      in advanced { evidence = Foldable.foldl' store (evidence advanced) observations }
  where
    store previous observation =
      insertEvidence (Just tick) source (observationLiteral observation) previous
      where
        source = Sensed (observationSense observation) (observationStrength observation)

-- | A report from the game's resolver. Either variant can carry facts
-- confirmed by the attempt, including evidence that an assumption was false.
data Outcome fact = Succeeded [Literal fact] | Failed [Literal fact]
  deriving (Eq, Show)

-- | Record one resolved attempt against its action ID, at the tick when the
-- actor receives the result. Submit one report per resolved attempt. The last
-- reported outcome wins for a fact confirmed by multiple outcomes in a tick.
recordOutcome :: Ord fact => Tick -> String -> Outcome fact -> Mind fact -> Mind fact
recordOutcome tick key outcome mind
  | tick < latestTick mind = mind
  | otherwise =
      let advanced = advanceTo tick mind
          reported = evidenceMap (Just tick) ConfirmedOutcome facts
          learned = countAttempt (experienceOf key mind)
      in advanced
          { evidence = Map.union reported (evidence advanced)
          , experience = Map.insert key learned (experience advanced)
          }
  where
    (facts, countAttempt) = case outcome of
      Succeeded confirmed ->
        (confirmed, \counts -> counts { successfulAttempts = successfulAttempts counts + 1 })
      Failed confirmed ->
        (confirmed, \counts -> counts { failedAttempts = failedAttempts counts + 1 })

-- | Retained evidence, including inconclusive entries, ordered by fact.
beliefs :: Mind fact -> [(fact, Belief)]
beliefs = Map.toAscList . evidence

experienceOf :: String -> Mind fact -> Experience
experienceOf key = Map.findWithDefault (Experience 0 0) key . experience

-- | An estimate with a prior equivalent to three successes and one failure.
-- The estimate starts at 0.75 and changes only after a reported outcome.
estimatedSuccess :: String -> Mind fact -> Double
estimatedSuccess key mind = fromRational ((successes + 3) % (successes + failures + 4))
  where
    counts = experienceOf key mind
    successes = toInteger (successfulAttempts counts)
    failures = toInteger (failedAttempts counts)

-- | The known truth values available to action authors. During search the
-- planner passes projected knowledge of the same form.
newtype Knowledge fact = Knowledge (Map fact Bool)
  deriving (Eq, Ord, Show)

knowledge :: Mind fact -> Knowledge fact
knowledge = Knowledge . Map.mapMaybe beliefTruth . evidence

knows :: Ord fact => Knowledge fact -> Literal fact -> Bool
knows view literal = truthOf view (literalFact literal) == Just (literalTruth literal)

truthOf :: Ord fact => Knowledge fact -> fact -> Maybe Bool
truthOf (Knowledge facts) fact = Map.lookup fact facts

knownLiterals :: Knowledge fact -> [Literal fact]
knownLiterals (Knowledge facts) = map toLiteral (Map.toAscList facts)
  where
    toLiteral (fact, True) = Positive fact
    toLiteral (fact, False) = Negative fact

projectEffects :: Ord fact => [Literal fact] -> Knowledge fact -> Knowledge fact
projectEffects effects (Knowledge facts) = Knowledge (Foldable.foldl' apply facts effects)
  where
    apply previous literal = Map.insert (literalFact literal) (literalTruth literal) previous

advanceTo :: Tick -> Mind fact -> Mind fact
advanceTo tick mind =
  mind { latestTick = tick, evidence = Map.filter fresh (evidence mind) }
  where
    fresh belief = case beliefTick belief of
      Nothing -> True
      Just observedAt -> tick - observedAt <= retentionSpan mind

evidenceMap :: Ord fact => Maybe Tick -> BeliefSource -> [Literal fact] -> Map fact Belief
evidenceMap tick source = Foldable.foldl' (flip (insertEvidence tick source)) Map.empty

insertEvidence
  :: Ord fact => Maybe Tick -> BeliefSource -> Literal fact -> Map fact Belief -> Map fact Belief
insertEvidence tick source literal =
  Map.insertWith strongest (literalFact literal) arriving
  where
    arriving = Belief (Just (literalTruth literal)) tick source

    strongest new old = case compare (priority new) (priority old) of
      GT -> new
      LT -> old
      EQ | beliefTruth new == beliefTruth old -> old
         | otherwise -> old { beliefTruth = Nothing }

    priority claim = (beliefTick claim, beliefSource claim)

literalFact :: Literal fact -> fact
literalFact (Positive fact) = fact
literalFact (Negative fact) = fact

literalTruth :: Literal fact -> Bool
literalTruth (Positive _) = True
literalTruth (Negative _) = False
