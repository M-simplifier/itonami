-- | A discrete event interpreter. A clock tick is a decision boundary, not
-- a frame: an actor with no new information sleeps until a rule can fire.
module Itonami.Project.Engine
  ( Rehearsal, begin, advanceTo, snapshot, run, inspectAt, EventRef, Decision(..)
  ) where

import Control.Monad (foldM, when)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down(..))
import qualified Data.Set as S
import Itonami.Project.Types
import Itonami.Project.Codec (validate)
import Itonami.Life (phase, progress)

type EventRef = (Int, Key, Key)
type Bond = (Key, Key, Key)
type PlaceMap = M.Map Key (Double,Double)
data Actor = Actor
  { state :: !Person, lastTrip :: !(Maybe Event)
  , attempted :: !(M.Map Key Int), learned :: !(M.Map Key EventRef) }

data Town = Town
  { stock :: !Values, bonds :: !(M.Map Bond Int), actors :: !(M.Map Key Actor)
  , changed :: !(M.Map Key EventRef), related :: !(M.Map Bond EventRef)
  , records :: ![Event], count :: !Int, listeners :: !Int }

-- | An opaque checkpoint. Forks are ordinary values. No cache lives outside it.
data Rehearsal = Rehearsal
  { day :: !Int, atlas :: !PlaceMap, scripts :: !(M.Map Key [Rule]), town :: !Town
  , clock :: !Int, agenda :: !(M.Map Int (S.Set Key)), due :: !(M.Map Key Int) }

data Decision = Decision
  { candidate :: !Key, obstacles :: [String], evidence :: [EventRef] }
  deriving (Eq, Show)

begin :: Project -> Either String Rehearsal
begin p = do
  validate p
  let landscape = M.fromList [(placeId b,(x b,y b)) | b <- places p]
      ties0 = M.fromList [((source b,relation b,target b),strength b) | b <- ties p]
      cast = M.fromList [(residentId a, initial a) | a <- residents p]
      initial a = Actor (Person (residentId a) (home a) 0 (memory a)) Nothing M.empty M.empty
      orders = M.fromList [(residentId a, L.sortOn rank (rules a)) | a <- residents p]
      rank a = (Down (priority a),ruleId a)
      start = Town (facts p) ties0 cast M.empty M.empty [] 0 0
      scene = Rehearsal (period p) landscape orders start 0 M.empty M.empty
  pure (L.foldl' (schedule 0) scene (M.keys cast))

snapshot :: Rehearsal -> Trace
snapshot s = Trace (clock s) (reverse (records w)) (stock w)
  [Tie a b k n | ((a,k,b),n) <- M.toAscList (bonds w)] (map state (M.elems (actors w)))
  where w = town s

-- | Run decisions for times [0,n). All successful changes occur at departure.
run :: Project -> Int -> Either String Trace
run p n = snapshot <$> (begin p >>= advanceTo n)

satisfies :: Int -> Op -> Int -> Bool
satisfies n op = case op of
  Equal -> (n ==); Different -> (n /=); Less -> (n <)
  AtMost -> (n <=); Greater -> (n >); AtLeast -> (n >=)

symbol :: Op -> String
symbol op = case op of
  Equal -> "=="; Different -> "!="; Less -> "<"
  AtMost -> "<="; Greater -> ">"; AtLeast -> ">="

value :: Ord k => k -> M.Map k Int -> Int
value = M.findWithDefault 0

-- | A resident may read only their own knowledge and outgoing ties.
knownValue :: Town -> Actor -> Condition -> (Int, Maybe EventRef)
knownValue w a (Condition key _ _ whom) = case whom of
  Nothing -> (value key (remembers (state a)), M.lookup key (learned a))
  Just b -> let edge = (personId (state a),key,b)
            in (value edge (bonds w), M.lookup edge (related w))

willing :: Town -> Actor -> Condition -> Bool
willing w a c@(Condition _ op n _) = satisfies (fst (knownValue w a c)) op n

atOrigin :: Actor -> Rule -> Bool
atOrigin a r = maybe True (== place (state a)) (origin r)

unused :: Int -> Int -> Actor -> Rule -> Bool
unused t len a r = M.lookup (ruleId r) (attempted a) /= Just (t `div` len)

-- Find the very next decision. A change to a listener's memory invalidates
-- its appointment; failure of a world-side condition is an observable attempt.
nextTime :: Int -> Rehearsal -> Actor -> Rule -> Maybe Int
nextTime earliest s a r
  | not (atOrigin a r && all (willing (town s) a) (wants r)) = Nothing
  | phase len t < untilTick r && unused t len a r = Just (max t (midnight + starts r))
  | otherwise = Just (midnight + len + starts r)
  where
    len = day s
    t = max earliest (free (state a))
    midnight = t - phase len t

schedule :: Int -> Rehearsal -> Key -> Rehearsal
schedule earliest s k = case M.lookup k (actors (town s)) of
  Nothing -> s
  Just a ->
    let choices = mapMaybe (nextTime earliest s a) (M.findWithDefault [] k (scripts s))
        prior = case M.lookup k (due s) of
          Nothing -> agenda s
          Just t -> M.update remove t (agenda s)
        remove group = let rest = S.delete k group in if S.null rest then Nothing else Just rest
    in case choices of
      [] -> s {agenda=prior,due=M.delete k (due s)}
      t:ts -> let first = L.foldl' min t ts
              in s { agenda=M.insertWith S.union first (S.singleton k) prior
                   , due=M.insert k first (due s) }

-- | A diagnostic at the next decision boundary, including why rules did
-- not become candidates. Hard world requirements are checked later.
inspectAt :: Key -> Rehearsal -> Either String [Decision]
inspectAt k s = case M.lookup k (actors w) of
  Nothing -> Left ("Unknown resident " ++ k)
  Just a -> Right [explain a r | r <- M.findWithDefault [] k (scripts s)]
  where
    w = town s
    t = clock s
    offset = phase (day s) t
    explain a r = Decision (ruleId r)
      (["busy until " ++ show (free (state a)) | t < free (state a)] ++
       ["outside time window" | offset < starts r || offset >= untilTick r] ++
       ["already attempted today" | not (unused t (day s) a r)] ++
       ["not at departure place" | not (atOrigin a r)] ++
       [conflict "personal" c (fst (knownValue w a c)) | c <- wants r, not (willing w a c)])
      (mapMaybe (snd . knownValue w a) (wants r))

conflict :: String -> Condition -> Int -> String
conflict label (Condition key op n other) actual =
  label ++ " " ++ key ++ maybe "" (" toward " ++) other ++ " was " ++ show actual
    ++ ", expected " ++ symbol op ++ " " ++ show n

-- | Jump to an absolute tick. Concatenating jumps has the same result as
-- a single jump. Snapshots at the boundary exclude events at that tick.
advanceTo :: Int -> Rehearsal -> Either String Rehearsal
advanceTo stop initial
  | stop < clock initial = Left "Cannot advance backwards. Branch from an earlier checkpoint."
  | stop > 1000000 = Left "Studio rehearsal exceeds one million ticks."
  | otherwise = go initial
  where
    go !s = case M.minViewWithKey (agenda s) of
      Just ((t,group),rest) | t < stop -> do
        let apply w k = do
              a <- M.lookup k (actors w)
              r <- L.find ((== Just t) . nextTime t s a) (M.findWithDefault [] k (scripts s))
              pure (k,r,mapMaybe (snd . knownValue w a) (wants r))
            proposals = L.sortOn (\(k,r,_) -> (Down (priority r),k))
              (mapMaybe (apply (town s)) (S.toAscList group))
        when (null proposals) (Left "Inconsistent decision queue.")
        (w,affected) <- foldM (settle (atlas s) (day s) t) (town s,group) proposals
        let done = s {town=w,clock=t+1,agenda=rest,due=M.withoutKeys (due s) group}
        go (S.foldl' (schedule (t+1)) done affected)
      _ -> Right s {clock=stop}

settle :: PlaceMap -> Int -> Int -> (Town,S.Set Key) -> (Key,Rule,[EventRef])
       -> Either String (Town,S.Set Key)
settle atlas0 len t (w,affected) (k,r,proof) = do
  when (count w >= 100000) (Left "Studio rehearsal exceeds 100000 events.")
  a <- maybe (Left "Missing performer.") Right (M.lookup k (actors w))
  let test c@(Condition key op n _) = let actual = value key (stock w)
                                      in if satisfies actual op n then Nothing else Just (conflict "world" c actual)
      failed = mapMaybe test (requires r)
      start = place (state a)
      (status,finish,stop,why) = case failed of
        [] -> (Done,fromMaybe start (destination r),t+duration r,"ready")
        message:_ -> (Blocked,start,t+1,message)
      seen = mapMaybe (\(Condition key _ _ _) -> M.lookup key (changed w)) (requires r)
      dependencies = maybe [] (\e -> [(time e,who e,action e)]) (lastTrip a)
      ticket = (t,k,ruleId r)
      edge = Event t k (ruleId r) (verb r) status start finish stop why []
               (S.toAscList (S.fromList (dependencies ++ proof ++ seen)))
      active = a {state=(state a){place=finish,free=stop},lastTrip=Just edge
                 , attempted=M.insert (ruleId r) (t `div` len) (attempted a)}
      initial = w {actors=M.insert k active (actors w)}
  (updated,audience) <- foldM (perform atlas0 ticket) (initial,S.empty)
    (if status == Done then effects r else [])
  let event = edge {heard=S.toAscList audience}
  pure (updated {records=event:records w,count=count w+1},S.union affected audience)

position :: Int -> PlaceMap -> Actor -> (Double,Double)
position t geometry a = case lastTrip a of
  Just e | t < end e ->
    let (x0,y0) = point (departed e)
        (x1,y1) = point (arrived e)
        f = progress (time e) (end e-time e) t
    in (x0+(x1-x0)*f, y0+(y1-y0)*f)
  _ -> point (place (state a))
  where point k = M.findWithDefault (0,0) k geometry

edit :: Ord k => k -> Update -> M.Map k Int -> Either String (M.Map k Int)
edit k update old =
  let n = case update of Set m -> m; Add m -> value k old + m
  in if n < -1000000000 || n > 1000000000
     then Left "Effect exceeds the portable integer range."
     else Right (M.insert k n old)

perform :: PlaceMap -> EventRef -> (Town,S.Set Key) -> Effect -> Either String (Town,S.Set Key)
perform geometry ref@(t,k,_) (w,heardSoFar) effect = case effect of
  World key update -> do
    result <- edit key update (stock w)
    pure (w {stock=result,changed=M.insert key ref (changed w)},heardSoFar)
  Relate kind0 other update -> do
    let pair = (k,kind0,other)
    result <- edit pair update (bonds w)
    pure (w {bonds=result,related=M.insert pair ref (related w)},heardSoFar)
  Self key update -> do
    a <- actor
    result <- edit key update (remembers (state a))
    pure (w {actors=M.insert k (store key result a) (actors w)},heardSoFar)
  Say key n radius -> do
    a <- actor
    let (x0,y0) = position t geometry a
        nearby b = let (x1,y1) = position t geometry b
                       dx = x1-x0
                       dy = y1-y0
                   in dx*dx + dy*dy <= radius*radius
        audience = M.keysSet (M.filterWithKey (\i b -> i /= k && nearby b) (actors w))
        tell b = store key (M.insert key n (remembers (state b))) b
        total = listeners w + S.size audience
    when (total > 1000000) (Left "Studio rehearsal exceeds one million delivered signals.")
    pure (w {actors=S.foldl' (\m i -> M.adjust tell i m) (actors w) audience,listeners=total}
         , S.union heardSoFar audience)
  where
    actor = maybe (Left "Missing performer.") Right (M.lookup k (actors w))
    store key m b = b {state=(state b){remembers=m},learned=M.insert key ref (learned b)}
