-- | Deterministic contention for finite capacity, with waiting time carried
-- across rounds and complete bundles granted together.
module Itonami.Society.Allocation
  ( Claim (..)
  , Allocation (..)
  , FairQueue
  , AllocationError (..)
  , emptyQueue
  , waitedRounds
  , allocate
  ) where

import qualified Data.Foldable as Foldable
import Data.List (find, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Numeric.Natural (Natural)

-- | One claimant and everything it needs for this round. A claimant may be
-- a single resident or a whole party. Each resource quantity must be positive.
data Claim claimant resource = Claim
  { claimant :: !claimant
  , claimNeeds :: !(Map resource Natural)
  }
  deriving (Eq, Show)

-- | Winners and waiting claimants in consideration order, with the capacity
-- left unclaimed. The remaining map includes zero balances.
data Allocation claimant resource = Allocation
  { allocationGranted :: ![Claim claimant resource]
  , allocationWaiting :: ![Claim claimant resource]
  , remainingCapacity :: !(Map resource Natural)
  }
  deriving (Eq, Show)

data AllocationError claimant resource
  = DuplicateClaim !claimant
  | EmptyClaim !claimant
  | ZeroClaimQuantity !claimant !resource
  deriving (Eq, Show)

-- | Consecutive unsuccessful rounds. Pass the returned queue to the next
-- round for the same pool of competitors.
newtype FairQueue claimant = FairQueue (Map claimant Natural)
  deriving (Eq, Show)

emptyQueue :: FairQueue claimant
emptyQueue = FairQueue Map.empty

waitedRounds :: Ord claimant => claimant -> FairQueue claimant -> Natural
waitedRounds who (FairQueue waits) = Map.findWithDefault 0 who waits

-- | Consider longer waits first and break equal waits by ascending claimant
-- key. A claim that cannot fit takes no capacity. Grants and absences reset
-- waiting time. Reordering valid input claims cannot change the result.
--
-- In a fixed pool of continuously submitted claims, a claimant whose bundle
-- fits the opening capacity in every round receives a grant within at most
-- the number of claimants in the pool. Each rejection requires an earlier
-- grant, which resets that competitor's wait. The greedy policy can leave
-- capacity unused after granting larger bundles first.
allocate
  :: (Ord claimant, Ord resource)
  => Map resource Natural
  -> [Claim claimant resource]
  -> FairQueue claimant
  -> Either (AllocationError claimant resource) (Allocation claimant resource, FairQueue claimant)
allocate capacity claims queue = do
  _ <- Foldable.foldlM checkClaim Set.empty claims
  let ordered = sortOn priority claims
      Allocation granted waiting remaining = Foldable.foldl' award (Allocation [] [] capacity) ordered
      next = FairQueue (Map.fromList [(who, waitedRounds who queue + 1) | Claim who _ <- waiting])
  pure (Allocation (reverse granted) (reverse waiting) remaining, next)
  where
    priority claim = (Down (waitedRounds (claimant claim) queue), claimant claim)

    checkClaim seen (Claim who needs)
      | Set.member who seen = Left (DuplicateClaim who)
      | Map.null needs = Left (EmptyClaim who)
      | otherwise = case find ((== 0) . snd) (Map.toAscList needs) of
          Just (resource, _) -> Left (ZeroClaimQuantity who resource)
          Nothing -> Right (Set.insert who seen)

    award (Allocation granted waiting available) claim
      | Map.isSubmapOfBy (<=) (claimNeeds claim) available =
          Allocation (claim : granted) waiting (Map.differenceWith remainingAfter available (claimNeeds claim))
      | otherwise = Allocation granted (claim : waiting) available

    remainingAfter available wanted = Just (available - wanted)
