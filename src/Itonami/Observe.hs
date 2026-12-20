-- | Search timelines from a character, a location, a signal or a failed
-- attempt. Queries compose without materialising the cross-product of a day.
module Itonami.Observe
  ( Query, Witness(..), event, acts, hears, visits, blocked, between
  , also, eitherOf, before, within, discover, preserve, search
  , reference, explain, firstDifference, Difference(..), changedLives
  ) where

import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Itonami.Project

-- | A nonempty sequence of events in chronological order.
data Witness = Witness { first :: !Event, rest :: [Event] } deriving (Eq, Show)
newtype Query = Query (Trace -> [Witness])

discover :: Query -> Trace -> [Witness]
discover (Query f) = f

event :: (Event -> Bool) -> Query
event matches = Query (map (\e -> Witness e []) . filter matches . events)

acts :: Key -> Key -> Query
acts actor what = event (\e -> who e == actor && performed e == what && outcome e == Done)

hears :: Key -> Key -> Query
hears listener sound = event (\e -> listener `elem` heard e && performed e == sound)

-- | Match departures bound for a landmark. The arrival tick is 'end'.
visits :: Key -> Query
visits k = event (\e -> arrived e == k && outcome e == Done)

blocked :: Query
blocked = event ((== Blocked) . outcome)

between :: Int -> Int -> Query -> Query
between a b q = Query (filter (\w -> let t = time (first w) in a<=t && t<b) . discover q)

also :: Query -> (Event -> Bool) -> Query
also q f = Query (filter (f . first) . discover q)

eitherOf :: Query -> Query -> Query
eitherOf a b = Query (\t -> L.sortOn (time . first) (discover a t ++ discover b t))

before :: Query -> Query -> Query
before a b = within maxBound a b

-- | For each left match, find the first right match strictly after its
-- final event and at most @gap@ ticks later. Same-tick settlement order
-- never counts as a later decision.
within :: Int -> Query -> Query -> Query
within gap a b = Query $ \t ->
  let index = M.fromListWith (flip const) [(time (first r),r) | r <- discover b t]
  in [Witness (first l) (rest l ++ (first r : rest r))
     | l <- discover a t
     , let lastTime = L.foldl' (\_ e -> time e) (time (first l)) (rest l)
     , Just (u,r) <- [M.lookupGT lastTime index], u - lastTime <= gap]

-- | Return one concrete reason to keep a version. No match is not an error.
preserve :: Query -> Trace -> Maybe Witness
preserve q t = case discover q t of [] -> Nothing; w:_ -> Just w

-- | Keep validation failures separate from valid versions with no match.
search :: Query -> Int -> [(label,Project)] -> [(label,Either String (Maybe Witness))]
search q n versions = [(label,preserve q <$> run p n) | (label,p) <- versions]

reference :: Event -> EventRef
reference e = (time e,who e,action e)

-- | Follow actual recorded reads, preceding actions and last writers only.
-- Includes the selected event. A replay under a changed input is a separate test.
explain :: EventRef -> Trace -> [Event]
explain ref t = filter (\e -> S.member (reference e) wanted) (events t)
  where
    wanted = visit S.empty [ref]
    ix = M.fromList [(reference e,causes e) | e <- events t]
    visit !seen [] = seen
    visit !seen (k:ks)
      | S.member k seen = visit seen ks
      | otherwise = visit (S.insert k seen) (M.findWithDefault [] k ix ++ ks)

data Difference = Difference { original :: !(Maybe Event), alternative :: !(Maybe Event) }
  deriving (Eq,Show)

firstDifference :: Trace -> Trace -> Maybe Difference
firstDifference a b = go (events a) (events b)
  where
    go [] [] = Nothing
    go (u:_) [] = Just (Difference (Just u) Nothing)
    go [] (v:_) = Just (Difference Nothing (Just v))
    go (u:us) (v:vs) | u == v = go us vs
                     | otherwise = Just (Difference (Just u) (Just v))

-- | People with different events, final memories, locations or outgoing ties.
changedLives :: Trace -> Trace -> [Key]
changedLives a b =
  let peopleBy t = M.fromList [(personId p,p) | p <- people t]
      actsBy t = M.fromListWith (++) [(who e,[e]) | e <- events t]
      tiesBy t = M.fromListWith (++) [(source s,[s]) | s <- finalTies t]
      l = peopleBy a; r = peopleBy b
      u = actsBy a; v = actsBy b
      f = tiesBy a; g = tiesBy b
  in [k | k <- S.toAscList (S.union (M.keysSet l) (M.keysSet r))
        , M.lookup k l /= M.lookup k r || M.lookup k u /= M.lookup k v || M.lookup k f /= M.lookup k g]
