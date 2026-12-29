module EcologySpec (tests) where

import Data.List (find, nub, sort)
import Data.Maybe (isNothing)
import qualified Itonami.Ecology as E

type Weather = Double -> E.Habitat

meadow, bare, gale, calm :: Weather
meadow _ = E.Habitat 0.85 0.65 0.7
bare _ = E.Habitat 0 0 0
gale _ = E.Habitat 1 0.95 0
calm _ = E.Habitat 1 0 1

withGroup :: E.Kind -> (E.Flock -> Bool) -> Bool
withGroup kind check = either (const False) check (E.flock kind 11 32 37)

at :: E.Flock -> Weather -> Double -> Int -> Maybe E.Animal
at f env t i = find ((== i) . E.slot) (E.sample t env f)

tests :: [(String, Bool)]
tests =
  [ ("positive capacity", E.flock E.Grazer 0 32 1 == Left E.InvalidCapacity)
  , ("finite positive day", all (\d -> E.flock E.Burrower 1 d 5 == Left E.InvalidDayLength)
      [0,-1,1/0,0/0])
  , ("dawn clamp", grazer $ \f -> all (\t -> E.sample t meadow f == E.sample 0 meadow f)
      [-1,0/0,1/0])
  , ("bounded input", grazer $ \f -> E.sample 9 (const (E.Habitat (0/0) 2 (-1))) f ==
      E.sample 9 (const (E.Habitat 0 1 0)) f)
  , ("dawn food lowers head and hunger", grazer $ \f ->
      case (at f meadow 0 0, at f meadow 0.75 0, at f bare 0.75 0) of
        (Just a, Just b, Just c) -> E.activity b == E.Graze && E.headDown b > 0.8
          && E.bite b > 0 && E.hunger b < E.hunger a
          && E.activity c == E.Seek && E.hunger c > E.hunger a && E.bite c == 0
        _ -> False)
  , ("the call propagates across pairs", grazer $ \f ->
      let actions i = map (fmap E.activity . flip (at f meadow) i)
       in [E.slot a | a <- E.sample 5 meadow f, E.activity a == E.Watch] == [0]
          && actions 0 [5,6,7] == map Just [E.Watch,E.Depart,E.Roam]
          && actions 4 [7,8,9] == map Just [E.Watch,E.Depart,E.Roam]
          && (E.outing <$> at f meadow 6.5 0) == Just 0.5)
  , ("a brief wind matters after it passes", grazer $ \f ->
      let pulse t = if t == 5 then meadow t else calm t
       in any ((== E.Roam) . E.activity) (E.sample 9 pulse f)
          && all ((== 0) . E.outing) (E.sample 9 calm f))
  , ("evening return and sleep reduce fatigue", grazer $ \f ->
      case (at f meadow 22 5, at f meadow 25 5, at f meadow 28 5) of
        (Just r,Just a,Just b) -> E.activity r == E.Return && E.activity a == E.Sleep
          && E.fatigue b <= E.fatigue a && E.doze b == 1 && E.outing b == 0
        _ -> False)
  , ("twilight foragers rest at noon and shelter in gusts", burrower $ \f ->
      let acts env t = map E.activity (E.sample t env f)
       in E.Sleep `elem` acts calm 12 && E.Graze `elem` acts calm 20
          && E.Shelter `elem` acts gale 5 && E.Shelter `notElem` acts calm 5
          && E.Shelter `notElem` acts (const (E.Habitat 1 0.95 1)) 5)
  , ("one vacant slot between two distinct lives", grazer $ \f ->
      let old = E.AnimalId 37 0 0
          new = E.AnimalId 37 0 1
          readAt who t = E.observe who t meadow f
       in case (readAt old 10, at f meadow 11 0, readAt new 13) of
         (Just a, Nothing, Just b) -> E.stage a == E.Departing && E.stage b == E.Arriving
           && E.body a == 0.5 && E.body b == 0.5 && E.glow a == 1 && E.glow b == 1
           && isNothing (readAt old 13) && isNothing (readAt new 10)
           && (E.body <$> readAt new 12) == Just 0
         _ -> False)
  , ("a parent turns back only for a real birth", grazer $ \f ->
      let poor t = if t == 12 then bare t else meadow t
       in case (at f meadow 12 0,at f meadow 12 1,at f poor 12 1) of
         (Just child,Just p,Just other) -> E.parent child == Just (E.animalId p)
           && E.tending p == Just (E.animalId child) && E.activity p == E.Return
           && isNothing (at f poor 12 0) && E.tending other == Nothing
           && E.activity other == E.Roam && E.animalId p == E.animalId other
         _ -> False)
  , ("missed takeoff stays grounded", grazer $ \f ->
      all (\t -> (E.outing <$> at f meadow t 0) == Just 0) [12,12.5 .. 20])
  , ("famine is irreversible for individual lives", grazer $ \f ->
      let rain t = if t < 32 then bare t else calm t
          start = map E.animalId (E.sample 0 rain f)
          returning = E.sample 96 rain f
          later = map E.animalId (E.sample 128 rain f)
       in null (E.sample 31 rain f) && length returning == 7 && length later == 11
          && all ((`notElem` start) . E.animalId) returning && all (`notElem` start) later)
  , ("starvation has a luminous interval", grazer $ \f ->
      any (\a -> E.hunger a == 1 && E.glow a == 1 && E.stage a == E.Departing)
        [a | t <- [1..31], a <- E.sample t bare f])
  , ("habitat changes never rewrite earlier hours", grazer $ \f ->
      let change t = if t > 12.5 then bare t else meadow t
       in E.sample 12.5 change f == E.sample 12.5 meadow f)
  , ("choice follows need, ties keep input order", grazer $ \f ->
      let sites = [('h', E.Habitat 0.1 0 1), ('p', E.Habitat 1 0.5 0), ('q', E.Habitat 1 0.5 0)]
       in case (at f meadow 0 0,at f meadow 27 0) of
         (Just a,Just b) -> E.chooseSite a sites == Just 'p' && E.chooseSite b sites == Just 'h'
           && isNothing (E.chooseSite b [])
         _ -> False)
  , ("missing identity never aliases an occupant", grazer $ \f ->
      all (\key -> isNothing (E.observe key 0 meadow f))
        [E.AnimalId 0 0 0,E.AnimalId 37 (-1) 0,E.AnimalId 37 11 0,E.AnimalId 37 0 42])
  , ("a lone animal has no invented relatives", case E.flock E.Grazer 1 32 0 of
        Right f -> all (\a -> E.parent a == Nothing && E.tending a == Nothing)
          [a | t <- [0..98], a <- E.sample t meadow f]
        Left _ -> False)
  , ("seek millions of days, with no calls outside the local past", grazer $ \f ->
      let t = 32 * 10000000 + 8.5
          guarded s | s < t - 192 || s > t = error "outside history window"
                    | otherwise = meadow s
          xs = E.sample t guarded f
       in not (null xs) && xs == E.sample t meadow f && all ((> 3000000) . generation) xs)
  , ("large clock does not overflow", case E.flock E.Burrower 3 1e-300 1 of
        Right f -> let xs = E.sample 1e300 calm f in not (null xs) && all valid xs
        Left _ -> False)
  , ("equivalent seconds and day units", grazer $ \f ->
      case E.flock E.Grazer 11 120 37 of
        Right g -> all (\t -> E.sample t meadow f == E.sample (t * 3.75) meadow g) [0,0.5..36]
        Left _ -> False)
  , ("day and generation boundaries stay continuous", both $ \f ->
      all (seam f) [1..200])
  , ("bounded, stable identities and parent links", both $ \f ->
      all (population f) [0,0.5..200])
  , ("single-animal and flock observations agree on return visits", both $ \f ->
      all (\t -> all (\a -> E.observe (E.animalId a) t meadow f == Just a) (E.sample t meadow f))
        [0,7.5,63,150,36,13,12.75,2,0])
  ]
  where
    grazer = withGroup E.Grazer
    burrower = withGroup E.Burrower
    both check = grazer check && burrower check
    generation a = case E.animalId a of E.AnimalId _ _ n -> n

channels :: E.Animal -> [Double]
channels a = map ($ a) [E.headDown,E.bite,E.doze,E.alert,E.outing,E.body,E.glow,E.hunger,E.fatigue]

valid :: E.Animal -> Bool
valid a = all (\x -> x >= 0 && x <= 1) (channels a)
  && E.bite a <= E.headDown a && E.ageDays a >= 0 && E.ageDays a < 3

population :: E.Flock -> Double -> Bool
population f t = length xs <= 11 && slots == nub (sort slots) && all valid xs && all related xs
  where
    xs = E.sample t meadow f
    slots = map E.slot xs
    related a = case E.tending a of
      Nothing -> True
      Just child -> any (\b -> E.animalId b == child && E.parent b == Just (E.animalId a)) xs

seam :: E.Flock -> Double -> Bool
seam f t = all before xs && all after ys
  where
    xs = E.sample (t - 1e-8) meadow f
    ys = E.sample t meadow f
    before a = case find ((== E.animalId a) . E.animalId) ys of
      Nothing -> E.body a < 1e-6 && E.glow a < 1e-6
      Just b -> and (zipWith (\x y -> abs (x - y) < 1e-6) (channels a) (channels b))
    after b = any ((== E.animalId b) . E.animalId) xs || (E.body b == 0 && E.glow b == 0)
