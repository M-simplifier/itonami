-- | Small, independent laws for a game clock, a person's memory and
-- simultaneous decisions. No IO, global random stream or frame rate.
module Itonami.Life
  ( Routine, routine, Span(..), current, at, phase, occasions, progress, fraction
  , Memory, empty, learn, recall, known, restore, forgetBefore
  , Claim(..), Decision(..), grant, step, change
  ) where

import Control.Monad (unless)
import Data.List (mapAccumL, sortBy)
import qualified Data.List as List
import qualified Data.Map.Strict as M
import Data.Ord (comparing, Down(..))
import qualified Data.Set as S

-- | Time within the day. A disabled clock has phase zero.
phase :: Int -> Int -> Int
phase period t | period > 0 = t `mod` period
               | otherwise = 0

-- | All crossings in @(previous,now]@, each exactly once, in order.
-- Observe a mark at zero by starting at -1. Invalid offsets are ignored.
-- Walk occurrences, not the intervening ticks.
occasions :: Int -> [Int] -> Int -> Int -> [(Int,Int)]
occasions period marks previous now
  | period <= 0 || now <= previous || null offsets = []
  | otherwise =
      [ (fromInteger t, off)
      | day <- [start `div` width .. finish `div` width]
      , off <- offsets
      , let t = day * width + toInteger off
      , t > start, t <= finish ]
  where
    start = toInteger previous
    finish = toInteger now
    width = toInteger period
    offsets = S.toAscList (S.fromList [x | x <- marks, x >= 0, x < period])

-- | Fraction of a timed action. A non-positive duration is instantaneous.
progress :: RealFloat s => Int -> Int -> Int -> s
progress start duration now
  | now < start = 0
  | duration <= 0 = 1
  | otherwise = min 1 (fromInteger (toInteger now - toInteger start) / fromIntegral duration)

data Routine a = Routine !Int !(M.Map Int a) !(Int,a) !(Int,a)
  deriving (Show, Eq, Functor)

-- | Absolute ticks, inclusive start and exclusive end, then the activity.
data Span a = Span !Int !Int a deriving (Eq, Show, Functor)

current :: Span a -> a
current (Span _ _ a) = a

fraction :: RealFloat s => Int -> Span a -> s
fraction t (Span start end _)
  | t < start = 0
  | t >= end = 1
  | otherwise = fromInteger (toInteger t - toInteger start) /
                fromInteger (toInteger end - toInteger start)

-- | Supply the length of a day and the phase at which each activity begins.
routine :: Int -> [(Int,a)] -> Either String (Routine a)
routine period entries
  | period <= 0 = Left "A day needs a positive number of ticks."
  | any (\(x,_) -> x < 0 || x >= period) entries = Left "Activity outside this day."
  | length entries /= M.size table = Left "Two activities start at the same tick."
  | otherwise = case (M.lookupMin table, M.lookupMax table) of
      (Just lo, Just hi) -> Right (Routine period table lo hi)
      _ -> Left "No activity in this day."
  where table = M.fromList entries

-- | Include the previous evening before the first activity. Boundaries
-- outside the representable range of the caller's clock saturate.
at :: Int -> Routine a -> Span a
at t (Routine period table (lo,_) (hi,lastActivity)) = Span (bound start) (bound end) label
  where
    offset = phase period t
    today = toInteger t - toInteger offset
    (start,label) = case M.lookupLE offset table of
      Just (x,a) -> (today + toInteger x, a)
      Nothing -> (today - toInteger period + toInteger hi, lastActivity)
    end = case M.lookupGT offset table of
      Just (x,_) -> today + toInteger x
      Nothing -> today + toInteger period + toInteger lo
    bound = fromInteger . max (toInteger (minBound :: Int)) . min (toInteger (maxBound :: Int))

newtype Memory k v = Memory (M.Map k (Int,v)) deriving (Show, Eq, Ord)

empty :: Memory k v
empty = Memory M.empty

-- | Last testimony at a tick wins. Delayed older testimony cannot overwrite it.
learn :: Ord k => Int -> k -> v -> Memory k v -> Memory k v
learn t key value (Memory m) = Memory (M.insertWith newer key (t,value) m)
  where newer a b = if fst a >= fst b then a else b

recall :: Ord k => k -> Memory k v -> Maybe (Int,v)
recall k (Memory m) = M.lookup k m

known :: Memory k v -> [(Int,k,v)]
known (Memory m) = [(t,k,v) | (k,(t,v)) <- M.toAscList m]

restore :: Ord k => [(Int,k,v)] -> Memory k v
restore = List.foldl' (\m (t,k,v) -> learn t k v m) empty

forgetBefore :: Int -> Memory k v -> Memory k v
forgetBefore t (Memory m) = Memory (M.filter ((>=t) . fst) m)

-- | Actor, resource, whole units, waiting since, priority.
data Claim a r = Claim !a !r !Int !Int !Int deriving (Eq, Show, Ord)
data Decision a r = Granted !(Claim a r) | Declined !(Claim a r) !Int
  deriving (Eq, Show)

-- | Declined parties leave capacity untouched. A missing resource has no
-- free units. Keep a refused party's original queue time in future rounds.
grant :: (Ord a, Ord r) => [(r,Int)] -> [Claim a r] -> Either String [Decision a r]
grant supply requests = do
  unless (length supply == M.size stock) (Left "Duplicate supply.")
  unless (all ((>=0) . snd) supply) (Left "Negative capacity.")
  unless (length requests == S.size (S.fromList [a | Claim a _ _ _ _ <- requests]))
    (Left "Only one claim per actor in a round.")
  unless (all (\(Claim _ _ n _ _) -> n>0) requests) (Left "A claim needs positive units.")
  pure (snd (mapAccumL allocate stock (sortBy (comparing rank) requests)))
  where
    stock = M.fromList supply
    rank (Claim a _ _ since priority) = (Down priority, since, a)
    allocate left c@(Claim _ r n _ _)
      | n <= free = (M.insert r (free-n) left, Granted c)
      | otherwise = (left, Declined c free)
      where free = M.findWithDefault 0 r left

-- | Every participant sees the same snapshot. Intention receives only
-- the chosen perception. Settle once, then apply each event once.
step :: Ord a => [a] -> (s -> a -> p) -> (a -> p -> i) -> (s -> [(a,i)] -> [e])
     -> (s -> e -> s) -> s -> (s,[e])
step actors perceive intend settle apply before = (List.foldl' apply before events, events)
  where
    intents = [(a,intend a (perceive before a)) | a <- S.toAscList (S.fromList actors)]
    events = settle before intents

-- | Opportunities gained and lost, with duplicates removed. This describes
-- a difference; replay with an intervention to distinguish possible causes.
change :: Ord a => [a] -> [a] -> ([a],[a])
change before after = (S.toAscList (b S.\\ a), S.toAscList (a S.\\ b))
  where
    a = S.fromList before
    b = S.fromList after
