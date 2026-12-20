-- | The CLI and stdio server use precisely the same pure transformations.
module Commands (dispatch, applyEdits, comparison, bundle, summary) where

import Control.Monad (foldM, unless, when)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import Itonami.Json
import Itonami.Project
import qualified Itonami.Observe as O
import qualified Itonami.Discovery as D

type Fields = [(String,J)]

integer :: String -> J -> Either String Int
integer _ (Num d) | d >= 0, d <= 1000000, fromIntegral (floor d :: Int) == d = Right (floor d)
integer k _ = Left (k ++ " needs an integer from 0 to 1000000.")

number :: Int -> J
number = Num . fromIntegral

required :: String -> Fields -> Either String J
required key = maybe (Left ("Missing " ++ key)) Right . lookup key

asId :: J -> Either String Key
asId (Str k) = Right k
asId _ = Left "Expected an ID."

summary :: Project -> J
summary p = Obj
  [("title",Str (title p)),("period",number (period p)),("people",number (length (residents p)))
  ,("places",number (length (places p))),("ties",number (length (ties p)))
  ,("rules",number (sum (map (length . rules) (residents p))))]

-- A guarded edit addresses arrays with stable IDs, never by array offset.
-- Validate once after all edits, so renaming and updating references is atomic.
applyEdits :: Project -> J -> Either String Project
applyEdits p (Arr changes) = foldM apply (projectJson p) changes >>= parseProject
  where
    apply j (Obj fs) = do
      unless (all (flip elem ["path","value","was"] . fst) fs) (Left "Unknown edit property.")
      path <- required "path" fs >>= \v -> case v of
        Arr ps | not (null ps) && length ps <= 12 -> traverse asId ps
        _ -> Left "Expected a path of one to twelve names."
      new <- required "value" fs
      rewrite path (lookup "was" fs) new j
    apply _ _ = Left "Expected an edit object."
applyEdits _ _ = Left "Expected an array of edits."

rewrite :: [String] -> Maybe J -> J -> J -> Either String J
rewrite [] expected new old = case expected of
  Just prior | prior /= old -> Left "Edit precondition failed. Inspect the current value."
  _ -> Right new
rewrite (k:ks) expected new (Obj fs) = case lookup k fs of
  Nothing | null ks, isNothing expected -> Right (Obj ((k,new):fs))
  Nothing -> Left ("Unknown field " ++ k)
  Just old -> do
    v <- rewrite ks expected new old
    pure (Obj [(q,if q == k then v else a) | (q,a) <- fs])
rewrite (k:ks) expected new (Arr xs) =
  let match (Obj fs) = lookup "id" fs == Just (Str k)
      match _ = False
  in case break match xs of
    (prefix,old:rest) -> do
      v <- rewrite ks expected new old
      pure (Arr (prefix ++ v:rest))
    _ -> Left ("No item with ID " ++ k)
rewrite (k:_) _ _ _ = Left ("Cannot descend through " ++ k)

bundle :: Project -> Int -> Maybe Project -> Either String J
bundle p n alt = do
  t <- run p n
  extra <- case alt of
    Nothing -> pure []
    Just q -> do
      u <- run q n
      pure [("alternate",projectJson q),("comparison",traceJson u)]
  pure (Obj ([("project",projectJson p),("trace",traceJson t)] ++ extra))

comparison :: Project -> Project -> Int -> Either String J
comparison p q n = do
  a <- run p n
  b <- run q n
  let divergence = case O.firstDifference a b of
        Nothing -> Null
        Just (O.Difference l r) -> Obj [("before",maybe Null eventJson l),("after",maybe Null eventJson r)]
      changedKeys = M.keys (M.differenceWith (\u v -> if u == v then Nothing else Just u)
                               (finalFacts a) (finalFacts b)) ++ M.keys (M.difference (finalFacts b) (finalFacts a))
      blockedBy t = length (O.discover O.blocked t)
  pure (Obj [("ticks",number n),("firstDifference",divergence)
            ,("changedLives",Arr (map Str (O.changedLives a b))),("changedFacts",Arr (map Str (L.sort changedKeys)))
            ,("blockedBefore",number (blockedBy a)),("blockedAfter",number (blockedBy b))])

page :: Fields -> [J] -> Either String J
page fs xs = do
  offset <- maybe (Right 0) (integer "offset") (lookup "offset" fs)
  limit <- maybe (Right 50) (integer "limit") (lookup "limit" fs)
  unless (limit >= 1 && limit <= 1000) (Left "limit must be between 1 and 1000.")
  pure (Obj [("count",number (length xs)),("offset",number offset),("items",Arr (take limit (drop offset xs)))])

knownId :: Project -> Fields -> Either String Key
knownId p fs = do
  a <- required "who" fs >>= asId
  unless (any ((==a) . residentId) (residents p)) (Left ("Unknown resident " ++ a))
  pure a

refJson :: EventRef -> J
refJson (t,a,k) = Arr [number t,Str a,Str k]

-- Keep answers small even when a route spans hundreds of legs. The
-- opening tick is also the deep link used by the offline review.
discovery :: Project -> Fields -> Trace -> Either String J
discovery p fs t = do
  mode <- required "kind" fs >>= asId
  unless (mode == "reads" || isNothing (lookup "who" fs))
    (Left "Only reads takes who, the source resident.")
  unless (mode == "blocks" || isNothing (lookup "min" fs))
    (Left "Only blocks takes min.")
  let item a now extra = Obj ([("who",Str a),("time",number now)] ++ extra)
      firstTime ((n,_,_):_) = n
      firstTime [] = 0
      countRefs refs = [("count",number (length refs)),("firstRefs",Arr (map refJson (take 8 refs)))]
      route legs = Obj (countRefs (map D.legEvent legs) ++
         [("firstLegs",Arr [Arr [Str (D.legFrom l),Str (D.legTo l)] | l <- take 8 legs])])
      changed r = item (D.routeResident r) (D.changedDay r * period p)
        [("day",number (D.changedDay r)),("previous",route (D.previousRoute r))
        ,("current",route (D.currentRoute r))]
      pair s = let (a,b) = D.stayResidents s in item a (D.stayFrom s)
        [("with",Str b),("place",Str (D.stayPlace s)),("until",number (D.stayUntil s))]
      blocks b = item (D.blockedResident b) (firstTime (D.blockedAttempts b))
        (("rule",Str (D.blockedRule b)):countRefs (D.blockedAttempts b))
      edge r = let (n,k,_) = D.readingEvent r in item k n
        [("source",refJson (D.sourceEvent r)),("read",refJson (D.readingEvent r))]
  case mode of
    "routes" -> page fs (map changed (D.routeChanges p t))
    "pairs" -> page fs (map pair (D.firstPrivateStays p t))
    "blocks" -> do
      threshold <- maybe (Right 3) (integer "min") (lookup "min" fs)
      unless (threshold >= 2) (Left "Use a minimum of at least two attempts.")
      page fs (map blocks (D.repeatedBlocks threshold t))
    "reads" -> do
      a <- knownId p fs
      page fs (map edge (D.recordedReadsFrom a t))
    _ -> Left "Choose routes, pairs, blocks or reads."

dispatch :: Project -> String -> J -> Either String J
dispatch p command (Obj fields) = case command of
  "inspect" -> case lookup "who" fields of
    Nothing -> pure (summary p)
    Just _ -> do
      a <- knownId p fields
      case projectJson p of
        Obj fs | Just (Arr cast) <- lookup "residents" fs
               , Just entry <- L.find (identified a) cast -> Right entry
        _ -> Left "No matching resident."
  "roster" -> page fields
    [Obj [("id",Str (residentId a)),("name",Str (name a)),("at",Str (home a))
         ,("rules",number (length (rules a)))] | a <- residents p]
  "discover" -> horizon >>= run p >>= discovery p fields
  "find" -> do
    n <- horizon
    t <- run p n
    actor <- traverse asId (lookup "who" fields)
    listener <- traverse asId (lookup "listener" fields)
    what <- traverse asId (lookup "verb" fields)
    status <- traverse asId (lookup "status" fields)
    where0 <- traverse asId (lookup "place" fields)
    unless (status == Nothing || status == Just "ok" || status == Just "blocked") (Left "Unknown status.")
    let matches e = and
          [ maybe True (==who e) actor, maybe True (flip elem (heard e)) listener
          , maybe True (==performed e) what, maybe True (\k -> k == arrived e || k == departed e) where0
          , maybe True (\k -> (k=="ok") == (outcome e == Done)) status ]
    page fields (map eventJson (filter matches (events t)))
  "explain" -> do
    a <- knownId p fields
    now <- required "time" fields >>= integer "time"
    s <- begin p >>= advanceTo now
    choices <- inspectAt a s
    t <- snapshot <$> advanceTo (now+1) s
    let justNow = L.find (\e -> who e == a && time e == now) (reverse (events t))
        reads0 = maybe [] (\e -> O.explain (O.reference e) t) justNow
        why d = Obj [("rule",Str (candidate d)),("obstacles",Arr (map Str (obstacles d)))
                    ,("evidence",Arr (map refJson (evidence d)))]
    pure (Obj [("who",Str a),("time",number now),("choices",Arr (map why choices))
              ,("attempt",maybe Null eventJson justNow)
              ,("chainLength",number (length reads0)),("recentChain",Arr (map eventJson (reverse (take 100 (reverse reads0)))))])
  "preview_edits" -> projectJson <$> (required "edits" fields >>= applyEdits p)
  "compare" -> do
    q <- required "edits" fields >>= applyEdits p
    horizon >>= comparison p q
  "explore" -> do
    n <- horizon
    a <- knownId p fields
    v <- required "verb" fields >>= asId
    variants <- required "variants" fields
    case variants of
      Arr xs -> do
        when (length xs > 128) (Left "At most 128 variants.")
        let probe i edits = do
              q <- applyEdits p edits
              t <- run q n
              pure (Obj [("index",number i),("witness",maybe Null (eventJson . O.first) (O.preserve (O.acts a v) t))])
        outcome0 <- sequence (zipWith probe [0..] xs)
        pure (Obj [("variants",Arr outcome0)])
      _ -> Left "Expected an array of edit arrays."
  _ -> Left ("Unknown operation " ++ command)
  where
    horizon = maybe (Right (period p)) (integer "ticks") (lookup "ticks" fields)
    identified k (Obj fs) = lookup "id" fs == Just (Str k)
    identified _ _ = False
dispatch _ _ _ = Left "Expected an object."
