-- | Seekable small flocks. Give 'sample' the same dated environment on
-- every visit. A bounded window covers each animal and its parent at birth.
-- The game supplies positions, locomotion, contacts and rendering.
module Itonami.Ecology
  ( Kind (..), Habitat (..), Flock, FlockError (..), flock
  , AnimalId (..), Stage (..), Activity (..), Animal
  , sample, observe, chooseSite, animalId, slot, parent, tending, stage, ageDays, activity
  , hunger, fatigue, headDown, bite, doze, alert, outing, body, glow
  ) where

import qualified Data.List as List
import Data.Maybe (mapMaybe)

-- | Daylight herders that ride a breeze, or twilight foragers that avoid it.
data Kind = Grazer | Burrower deriving (Eq, Show)

-- | All three inputs are fractions. A higher cover value means better shelter.
data Habitat = Habitat
  { shortGrass :: !Double
  , wind :: !Double
  , cover :: !Double
  } deriving (Eq, Show)

data Flock = Flock !Kind !Int !Double !Int deriving (Eq, Show)
data FlockError = InvalidCapacity | InvalidDayLength deriving (Eq, Show)

-- | Behaviour, maximum population, seconds per day, stable group key.
-- Use a distinct key for each flock. Zero seconds is dawn.
flock :: Kind -> Int -> Double -> Int -> Either FlockError Flock
flock kind capacity day key
  | capacity <= 0 = Left InvalidCapacity
  | not (day > 0) || isInfinite day = Left InvalidDayLength
  | otherwise = Right (Flock kind capacity day key)

-- | Group key, zero-based slot and generation. Missed births leave gaps.
data AnimalId = AnimalId !Int !Int !Integer deriving (Eq, Ord, Show)
data Stage = Arriving | Young | Adult | Departing deriving (Eq, Show)
data Activity = Graze | Seek | Rest | Sleep | Watch | Depart | Roam | Return | Shelter
  deriving (Eq, Show)

-- | A snapshot. The posture, need, opacity and light channels lie in [0,1].
-- 'parent' is the adult present at birth, even after it has gone.
data Animal = Animal
  { animalId :: !AnimalId
  , parent :: !(Maybe AnimalId)
  , tending :: !(Maybe AnimalId)
  , stage :: !Stage
  , ageDays :: !Double
  , activity :: !Activity
  , hunger :: !Double
  , fatigue :: !Double
  , headDown :: !Double
  , bite :: !Double
  , doze :: !Double
  , alert :: !Double
  , outing :: !Double
  , body :: !Double
  , glow :: !Double
  } deriving (Eq, Show)

-- | A stable placement index. Use 'animalId' for memories.
slot :: Animal -> Int
slot a = case animalId a of AnimalId _ i _ -> i

-- | Rank reachable patches for the current activity. Keep the first on ties.
-- The caller can order by distance and leave out inaccessible sites.
chooseSite :: Animal -> [(site, Habitat)] -> Maybe site
chooseSite _ [] = Nothing
chooseSite a (first : rest) = Just (fst (List.foldl' better first rest))
  where
    better x y = if score (snd y) > score (snd x) then y else x
    score field = case activity a of
      Graze -> food
      Seek -> food
      Watch | Nothing <- tending a -> breeze
      Depart -> breeze
      Roam -> breeze
      _ -> refuge
      where
        Habitat grass gust shelter = normalized field
        food = grass * (1 - 0.2 * gust * (1 - shelter))
        refuge = shelter + 0.5 * (1 - gust)
        breeze = gust * (1 - shelter)

-- | Sample elapsed seconds using a function from elapsed seconds to habitat.
-- Negative or non-finite times select dawn. The environment is never queried
-- before zero or after the sample. Results are ordered by slot.
sample :: Double -> (Double -> Habitat) -> Flock -> [Animal]
sample t env group@(Flock _ count _ _) =
  mapMaybe (resident (window t env group)) [0 .. count - 1]

-- | Seek a particular individual without enumerating the rest of the flock.
-- A successor in the same slot cannot satisfy this lookup.
observe :: AnimalId -> Double -> (Double -> Habitat) -> Flock -> Maybe Animal
observe who@(AnimalId key i _) t env group@(Flock _ count _ groupKey)
  | key /= groupKey || i < 0 || i >= count = Nothing
  | otherwise = resident (window t env group) i >>= \a ->
      if animalId a == who then Just a else Nothing

-- A day has 32 decisions. Continuous channels ease between adjacent
-- decisions. Each birth opportunity occurs at a fixed phase in a longer
-- cycle. No survivor can cross its next opportunity.
period :: Kind -> Integer
period Grazer = 96
period Burrower = 64

data Beat = Beat !Integer !Int !Habitat !(Maybe Int)
data Window = Window !Flock !Integer !Double [Beat]

window :: Double -> (Double -> Habitat) -> Flock -> Window
window groupTime env group@(Flock kind _ day _) = Window group now part (days first Nothing)
  where
    t = if groupTime > 0 && not (isInfinite groupTime) then groupTime else 0
    -- Quotient and remainder are bounded by the size of a Double's
    -- representation even when t/day would overflow.
    (now, remainder) = properFraction (toRational t * 32 / toRational day)
    part = fromRational remainder
    first = 32 * ((now - period kind * 3 `div` 2) `div` 32)
    habitat k
      | k < 0 = Habitat 1 0.25 1
      | otherwise =
          let width = day / 32
              s | isDenormalized width || width == 0 =
                    fromRational (fromInteger k * toRational day / 32)
                | otherwise = fromInteger k * width
           in normalized (env (min t s))
    -- One call per day. A short gust still reaches the back of the herd.
    days k previous
      | k > now = []
      | otherwise =
          let clock = fromInteger (k `mod` 32)
              field = habitat k
              call
                | clock == 0 = Nothing
                | Just _ <- previous = previous
                | clock >= 5 && clock <= 12 && wind field >= 0.45 = Just clock
                | otherwise = Nothing
           in Beat k clock field call : days (k + 1) call

-- Paired slots have births half a cycle apart. Each can therefore
-- raise the next occupant of the other slot.
cohort :: Flock -> Int -> Integer -> (AnimalId, Integer)
cohort (Flock kind count _ key) i at =
  (AnimalId key i generation, at - (at - offset) `mod` width)
  where
    width = period kind
    pairs = (toInteger count + 1) `div` 2
    rank = (toInteger (i `div` 2) + toInteger key) `mod` pairs
    offset = (4 + ((rank * width) `div` (2 * pairs)) +
              (if odd i then width `div` 2 else 0)) `mod` width
    generation = 1 + (at - offset) `div` width

-- Need levels at a decision and after one beat. A terminal decision
-- becomes irreversible for this individual, even if grass returns.
data Needs = Needs !Double !Double
data Moment = Moment !Activity !Activity !Needs !Needs !(Maybe Integer) !(Maybe AnimalId)

partner :: Flock -> Int -> Maybe Int
partner (Flock _ count _ _) i
  | even i = if i + 1 < count then Just (i + 1) else Nothing
  | otherwise = Just (i - 1)

resident :: Window -> Int -> Maybe Animal
resident (Window group@(Flock kind _ _ _) now part history) i = do
  let (who, born) = cohort group i now
      kin = do
        other <- partner group i
        let (older, start) = cohort group other born
        Moment _ _ _ _ Nothing _ <- live group older start born history
        pure older
  moment <- live group who born now history
  pure (view kind who kin (now - born) part moment)

live :: Flock -> AnimalId -> Integer -> Integer -> [Beat] -> Maybe Moment
live group@(Flock kind _ _ _) who@(AnimalId _ i _) born now history =
  case dropWhile (\(Beat k _ _ _) -> k < born) history of
    beats@(Beat start _ nursery _ : _)
      | start == born && admits kind who nursery -> walk Rest (Needs 0.58 0.15) Nothing beats
    _ -> Nothing
  where
    half = period kind `div` 2
    -- The younger slot's admission uses the same birth test as its own
    -- timeline. A six-beat nursing interval cannot outlast a newborn.
    childAt k field = do
      other <- partner group i
      let (child, _) = cohort group other k
      if admits kind child field then Just child else Nothing
    walk _ _ _ [] = Nothing
    walk previous needs@(Needs hungry tired) child (beat@(Beat k _ field _) : beats)
      | k - born >= period kind - 3 || hungry >= 1 =
          if now - k < 2
          then Just (Moment previous Rest needs needs (Just (now - k)) Nothing)
          else Nothing
      | otherwise =
          let age = k - born
              ward | age == half = childAt k field
                   | age >= half + 6 = Nothing
                   | otherwise = child
              act = decide kind i beat age previous ward hungry tired
              !after = consume kind beat needs act
           in if k == now then Just (Moment previous act needs after Nothing ward)
              else walk act after ward beats

-- A sparse field supports fewer nursery places. Test only at birth.
admits :: Kind -> AnimalId -> Habitat -> Bool
admits kind (AnimalId key i generation) (Habitat grass gust shelter) =
  supply >= demand
  where
    supply = case kind of
      Grazer -> 0.9 * grass + 0.1 * shelter
      Burrower -> 0.7 * grass + 0.3 * shelter - 0.18 * gust * (1 - shelter)
    rank = (toInteger key * 31 + toInteger i * 67 + generation * 43) `mod` 101
    demand = 0.14 + 0.64 * fromInteger rank / 100

decide :: Kind -> Int -> Beat -> Integer -> Activity -> Maybe AnimalId -> Double -> Double -> Activity
decide _ _ _ age _ _ _ _ | age < 2 = Rest
decide kind i (Beat _ clock field call) age previous ward hungry tired = case kind of
  Grazer
    | clock >= 25 -> Sleep
    | previous == Depart || previous == Roam ->
        if clock >= 20 + delay || ward /= Nothing then Return else Roam
    | Just _ <- ward, age == period kind `div` 2 -> Watch
    | previous == Watch && ward == Nothing -> Depart
    | Just signal <- call, clock == signal + delay
    , ward == Nothing, age >= 6, hungry < 0.45, tired < 0.8 -> Watch
    | otherwise -> feed
  Burrower
    | clock >= 8 && clock < 17 -> Sleep
    | wind field * (1 - 0.55 * cover field) > 0.58 -> Shelter
    | Just _ <- ward, age == period kind `div` 2 -> Watch
    | clock == 17 + delay || clock == delay -> Watch
    | clock >= 26 || clock < delay || (clock >= 17 && clock < 17 + delay) -> Rest
    | otherwise -> feed
  where
    delay | i == 0 = 0
          | otherwise = 1 + (i `div` 3) `mod` 2
    feed
      | tired >= 0.8 || hungry < 0.24 = Rest
      | shortGrass field < 0.12 = Seek
      | otherwise = Graze

consume :: Kind -> Beat -> Needs -> Activity -> Needs
consume kind (Beat _ _ field _) (Needs hungry tired) act =
  Needs (unit (hungry + cost - meal)) (unit (tired + effort))
  where
    meal = if act == Graze then shortGrass field * 0.24 else 0
    cost = (if kind == Grazer then 0.046 else 0.056) * case act of
      Sleep -> 0.35
      Rest -> 0.55
      Shelter -> 0.5
      Roam -> 0.72
      _ -> 1
    effort = case act of
      Sleep -> -0.2
      Rest -> -0.12
      Shelter -> -0.08 * cover field
      Roam -> 0.052
      Seek -> 0.11
      _ -> 0.04

view :: Kind -> AnimalId -> Maybe AnimalId -> Integer -> Double -> Moment -> Animal
view kind who@(AnimalId key i generation) kin ticks part
     (Moment previous act (Needs h0 f0) (Needs h1 f1) ending ward) =
  Animal who kin ward life (age / 32) act (mix h0 h1) (mix f0 f1)
    down (down * chew) (pose sleep) (pose watch) (pose away) solid light
  where
    age = fromInteger ticks + part
    life
      | Just _ <- ending = Departing
      | ticks < 2 = Arriving
      | ticks < 10 = Young
      | otherwise = Adult
    (solid, light) = case ending of
      Just elapsed -> fade False ((fromInteger elapsed + part) / 2)
      Nothing -> fade True (min 1 (age / 2))
    fade entering u =
      let x = smooth u
       in (if entering then x else 1 - x, 4 * x * (1 - x))
    mix from to = unit (from + smooth part * (to - from))
    pose target = case ending of
      Just elapsed | elapsed > 0 -> target Rest
      _ -> mix (target previous) (target act)
    down = pose (\x -> if x == Graze then 1 else 0)
    sleep Sleep = 1
    sleep Rest = 0.32
    sleep Shelter = 0.18
    sleep _ = 0
    watch x = if x `elem` [Watch, Depart, Seek, Shelter] then 1 else 0
    away x = case kind of
      Grazer -> if x == Depart || x == Roam then 1 else 0
      Burrower -> if x == Seek || x == Graze then 1 else 0
    shift = fromInteger ((toInteger key + toInteger i * 7 + generation) `mod` 17) / 17
    chew = 0.5 - 0.5 * cos (2 * pi * (3 * age + shift))

smooth :: Double -> Double
smooth u = u * u * (3 - 2 * u)

unit :: Double -> Double
unit x | x > 0 = min 1 x
       | otherwise = 0

normalized :: Habitat -> Habitat
normalized (Habitat grass gust shelter) = Habitat (unit grass) (unit gust) (unit shelter)
