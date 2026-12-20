module Itonami.Mind.Planning
  ( Action(..)
  , action
  , Goal(..)
  , Policy(..)
  , defaultPolicy
  , DecisionKey(..)
  , Reason(..)
  , Attempt(..)
  , Decision(..)
  , decide
  ) where

import Data.Bits (shiftR, xor)
import Data.Char (ord)
import qualified Data.Foldable as Foldable
import Data.Function (on)
import Data.List (groupBy, partition, sortOn)
import Data.List.NonEmpty (NonEmpty((:|)))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (mapMaybe)
import Data.Ord (Down(..))
import qualified Data.Sequence as Seq
import Data.Sequence (ViewL(..), (|>))
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Word (Word64)

import Itonami.Mind.Memory (Knowledge, Mind, estimatedSuccess, knowledge, knows, projectEffects)
import Itonami.Mind.Perception (Literal(..))

-- | An authored action with an intent for the game to resolve. Preconditions
-- must all be known. Effects describe the projection used during search.
-- Give each grounded action a stable ID that identifies its target and verb.
data Action fact intent = Action
  { actionId :: !String
  , actionIntent :: intent
  , actionRequires :: [Literal fact]
  , actionEffects :: [Literal fact]
  , actionCost :: !Double
  } deriving (Eq, Show)

-- | Make an action with unit cost and empty preconditions and effects.
action :: String -> intent -> Action fact intent
action key intent = Action key intent [] [] 1

-- | A currently valued conjunction of facts. Recompute the value from the
-- actor's needs before each decision. A goal already known true requires no
-- action.
data Goal fact = Goal
  { goalName :: !String
  , goalValue :: !Double
  , goalConditions :: [Literal fact]
  } deriving (Eq, Show)

data Policy = Policy
  { maxPlanDepth :: !Int
  , maxProjectedStates :: !Int
  , jitterAmplitude :: !Double
  } deriving (Eq, Show)

defaultPolicy :: Policy
defaultPolicy = Policy 6 256 0.02

-- | World seed, stable actor label, and decision epoch. Keeping all three
-- constant preserves a plan's jitter when other options appear or disappear.
data DecisionKey = DecisionKey !Word64 !String !Word64
  deriving (Eq, Show)

data Reason fact intent = Reason
  { reasonGoal :: !(Goal fact)
  , reasonPlan :: !(NonEmpty (Action fact intent))
  , reasonSuccessEstimate :: !Double
  , reasonCost :: !Double
  , reasonJitter :: !Double
  , reasonScore :: !Double
  } deriving (Eq, Show)

data Attempt fact intent = Attempt
  { attemptAction :: !(Action fact intent)
  , attemptReason :: !(Reason fact intent)
  } deriving (Eq, Show)

data Decision fact intent = Decision
  { decisionAttempt :: !(Maybe (Attempt fact intent))
  , rankedReasons :: [Reason fact intent]
  , projectedStates :: !Int
  } deriving (Eq, Show)

-- | Search breadth first from an actor's beliefs. The action function sees
-- only the current or projected knowledge, and supplies a finite list at each
-- state. Distinct goal names and action IDs make ranking and search order
-- reproducible. Ambiguous duplicate keys are excluded from their lists.
--
-- A plan's score is goal value times estimated probability of success, minus
-- the sum of action costs, plus keyed jitter. Its success estimate multiplies
-- the individual probabilities as a planning approximation. A positive score
-- wins over idling. The game can execute the first intent and replan after
-- it resolves.
decide
  :: Ord fact
  => Policy
  -> DecisionKey
  -> [Goal fact]
  -> (Knowledge fact -> [Action fact intent])
  -> Mind fact
  -> Decision fact intent
decide policy key goals actionsFor mind =
  Decision best ranked visited
  where
    start = knowledge mind
    pendingGoals = filter worthy (uniqueBy goalName goals)
    worthy goal =
      finite (goalValue goal) && goalValue goal > 0
        && consistent (goalConditions goal)
        && not (satisfies start goal)

    first = Node start (Set.singleton start) [] pendingGoals 0 0 1
    (visited, reasons) = explore 0 (Seq.singleton first) []
    ranked = sortOn reasonOrder reasons
    best = case ranked of
      reason : _ | reasonScore reason > 0 ->
        Just (Attempt (NonEmpty.head (reasonPlan reason)) reason)
      _ -> Nothing

    limit = max 0 (maxProjectedStates policy)
    depthLimit = max 0 (maxPlanDepth policy)

    explore !count queue found
      | count >= limit = (count, found)
      | otherwise = case Seq.viewl queue of
          EmptyL -> (count, found)
          node :< rest
            | canExpand node ->
                let admitted = take (limit - count) (extend node)
                    (nextCount, nextQueue, nextFound) =
                      Foldable.foldl' admit (count, rest, found) admitted
                in explore nextCount nextQueue nextFound
            | otherwise -> explore count rest found

    canExpand node = nodeDepth node < depthLimit && not (null (nodeGoals node))

    extend node = mapMaybe (successor node) (uniqueBy actionId (actionsFor (nodeView node)))

    successor node option
      | finite (actionCost option) && actionCost option >= 0
      , finite newCost
      , all (knows (nodeView node)) (actionRequires option)
      , consistent (actionEffects option)
      , let projected = projectEffects (actionEffects option) (nodeView node)
      , Set.notMember projected (nodeAncestors node) =
          let plan = option :| nodeReversedPlan node
              (achieved, remaining) = partition (satisfies projected) (nodeGoals node)
              child = Node
                { nodeView = projected
                , nodeAncestors = Set.insert projected (nodeAncestors node)
                , nodeReversedPlan = NonEmpty.toList plan
                , nodeGoals = remaining
                , nodeDepth = nodeDepth node + 1
                , nodeCost = newCost
                , nodeSuccess = nodeSuccess node * estimatedSuccess (actionId option) mind
                }
          in Just (child, map (explain child (NonEmpty.reverse plan)) achieved)
      | otherwise = Nothing
      where
        newCost = nodeCost node + actionCost option

    admit (!count, !queue, !found) (node, reasonsHere) =
      ( count + 1
      , if canExpand node then queue |> node else queue
      , reasonsHere ++ found
      )

    explain node plan goal =
      let noise = keyedJitter (jitterAmplitude policy) key (goalName goal) (fmap actionId plan)
          expectedValue = goalValue goal * nodeSuccess node
          score = expectedValue - nodeCost node + noise
      in Reason goal plan (nodeSuccess node) (nodeCost node) noise (clampFinite score)

data Node fact intent = Node
  { nodeView :: !(Knowledge fact)
  , nodeAncestors :: !(Set (Knowledge fact))
  , nodeReversedPlan :: [Action fact intent]
  , nodeGoals :: [Goal fact]
  , nodeDepth :: !Int
  , nodeCost :: !Double
  , nodeSuccess :: !Double
  }

satisfies :: Ord fact => Knowledge fact -> Goal fact -> Bool
satisfies view = all (knows view) . goalConditions

consistent :: Ord fact => [Literal fact] -> Bool
consistent literals = all (\literal -> Set.notMember (opposite literal) present) literals
  where
    present = Set.fromList literals
    opposite (Positive fact) = Negative fact
    opposite (Negative fact) = Positive fact

uniqueBy :: Ord key => (value -> key) -> [value] -> [value]
uniqueBy key = mapMaybe single . groupBy ((==) `on` key) . sortOn key
  where
    single [value] = Just value
    single _ = Nothing

reasonOrder :: Reason fact intent -> (Down Double, String, NonEmpty String)
reasonOrder reason =
  (Down (reasonScore reason), goalName (reasonGoal reason), fmap actionId (reasonPlan reason))

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

clampFinite :: Double -> Double
clampFinite value = max (-largest) (min largest value)
  where
    digits = floatDigits value
    exponentLimit = snd (floatRange value)
    largest = encodeFloat (floatRadix value ^ digits - 1) (exponentLimit - digits)

keyedJitter :: Double -> DecisionKey -> String -> NonEmpty String -> Double
keyedJitter amplitude (DecisionKey seed actor epoch) goal plan
  | finite amplitude && amplitude > 0 = amplitude * (2 * unit - 1)
  | otherwise = 0
  where
    start = mix seed `xor` mix (epoch + 0x9e3779b97f4a7c15)
    keyed = Foldable.foldl' addText start (actor : goal : NonEmpty.toList plan)
    unit = fromIntegral (mix keyed `shiftR` 11) / 9007199254740992

    addText hash field = addCode (Foldable.foldl' addChar hash field) 0x110000
    addChar hash char = addCode hash (fromIntegral (ord char))
    addCode hash code = (hash `xor` code) * 1099511628211

    mix value =
      let first = (value `xor` (value `shiftR` 30)) * 0xbf58476d1ce4e5b9
          second = (first `xor` (first `shiftR` 27)) * 0x94d049bb133111eb
      in second `xor` (second `shiftR` 31)
