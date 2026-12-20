-- | A directed graph and group memberships with a shared evidence history.
module Itonami.Society.Relations
  ( Relations
  , Snapshot
  , RelationChange (..)
  , RelationError (..)
  , emptyRelations
  , recordChanges
  , currentRelations
  , relationsAt
  , directedTie
  , outgoingTies
  , roleOf
  , membersOf
  , relationHistory
  ) where

import qualified Data.Foldable as Foldable
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq

-- | A change to an outgoing tie or a resident's place in a group. Each
-- constructor carries evidence of the caller's choosing. Observations can be
-- recorded even when nobody changes their mind about anybody else.
data RelationChange resident group tie membership evidence
  = SetTie !resident !resident !tie !evidence
  | ClearTie !resident !resident !evidence
  | ObserveTie !resident !resident !evidence
  | SetMembership !group !resident !membership !evidence
  | ClearMembership !group !resident !evidence
  deriving (Eq, Show)

data RelationError time = BackdatedChange
  { attemptedAt :: !time
  , newestAt :: !time
  }
  deriving (Eq, Show)

-- | A snapshot can be kept independently of the event history.
data Snapshot resident group tie membership = Snapshot
  !(Map resident (Map resident tie))
  !(Map group (Map resident membership))
  deriving (Eq, Show)

data Entry resident group tie membership evidence = Entry
  !(Snapshot resident group tie membership)
  !(Seq (RelationChange resident group tie membership evidence))
  deriving (Eq, Show)

-- | Changes and structurally shared snapshots ordered by the caller's time.
newtype Relations time resident group tie membership evidence = Relations
  (Map time (Entry resident group tie membership evidence))
  deriving (Eq, Show)

emptyRelations :: Relations time resident group tie membership evidence
emptyRelations = Relations Map.empty

-- | Apply all changes in the supplied order. Additional batches at the same
-- tick follow the earlier changes. Clearing an absent tie or membership still
-- records its evidence. A time earlier than the latest change is rejected.
recordChanges
  :: (Ord time, Ord resident, Ord group)
  => time
  -> NonEmpty (RelationChange resident group tie membership evidence)
  -> Relations time resident group tie membership evidence
  -> Either (RelationError time) (Relations time resident group tie membership evidence)
recordChanges time changes (Relations timeline) = case Map.lookupMax timeline of
  Just (latest, Entry snapshot earlier)
    | time < latest -> Left (BackdatedChange time latest)
    | time == latest -> append snapshot earlier
    | otherwise -> append snapshot Seq.empty
  Nothing -> append emptySnapshot Seq.empty
  where
    append snapshot earlier =
      let updated = Foldable.foldl' applyChange snapshot changes
          events = earlier <> Seq.fromList (Foldable.toList changes)
       in Right (Relations (Map.insert time (Entry updated events) timeline))

currentRelations
  :: Relations time resident group tie membership evidence
  -> Snapshot resident group tie membership
currentRelations (Relations timeline) = snapshotOf (Map.lookupMax timeline)

-- | Read the state after every change at or before the given time.
relationsAt
  :: Ord time
  => time
  -> Relations time resident group tie membership evidence
  -> Snapshot resident group tie membership
relationsAt time (Relations timeline) = snapshotOf (Map.lookupLE time timeline)

directedTie :: Ord resident => resident -> resident -> Snapshot resident group tie membership -> Maybe tie
directedTie from to = Map.lookup to . outgoingTies from

outgoingTies :: Ord resident => resident -> Snapshot resident group tie membership -> Map resident tie
outgoingTies from (Snapshot ties _) = Map.findWithDefault Map.empty from ties

roleOf
  :: (Ord group, Ord resident)
  => group -> resident -> Snapshot resident group tie membership -> Maybe membership
roleOf group resident = Map.lookup resident . membersOf group

membersOf :: Ord group => group -> Snapshot resident group tie membership -> Map resident membership
membersOf group (Snapshot _ memberships) = Map.findWithDefault Map.empty group memberships

-- | Changes in time order, then insertion order within each tick. Applying
-- this stream to 'emptyRelations' reproduces both the snapshots and history.
relationHistory
  :: Relations time resident group tie membership evidence
  -> [(time, RelationChange resident group tie membership evidence)]
relationHistory (Relations timeline) =
  [ (time, change)
  | (time, Entry _ events) <- Map.toAscList timeline
  , change <- Foldable.toList events
  ]

emptySnapshot :: Snapshot resident group tie membership
emptySnapshot = Snapshot Map.empty Map.empty

snapshotOf
  :: Maybe (time, Entry resident group tie membership evidence)
  -> Snapshot resident group tie membership
snapshotOf = maybe emptySnapshot (\(_, Entry snapshot _) -> snapshot)

applyChange
  :: (Ord resident, Ord group)
  => Snapshot resident group tie membership
  -> RelationChange resident group tie membership evidence
  -> Snapshot resident group tie membership
applyChange snapshot@(Snapshot ties memberships) change = case change of
  SetTie from to value _ -> Snapshot (edit from to (Just value) ties) memberships
  ClearTie from to _ -> Snapshot (edit from to Nothing ties) memberships
  ObserveTie {} -> snapshot
  SetMembership group resident membership _ -> Snapshot ties (edit group resident (Just membership) memberships)
  ClearMembership group resident _ -> Snapshot ties (edit group resident Nothing memberships)

edit :: (Ord outer, Ord inner) => outer -> inner -> Maybe value -> Map outer (Map inner value) -> Map outer (Map inner value)
edit outer inner value = Map.alter update outer
  where
    update existing =
      let edges = Map.alter (const value) inner (fromMaybe Map.empty existing)
       in if Map.null edges then Nothing else Just edges
