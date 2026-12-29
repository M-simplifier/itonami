-- runghc -XGHC2021 -isrc examples/Ecology.hs
-- Only the nursery grass changes. Watch which adult comes back.
module Main (main) where

import Data.List (find)
import qualified Itonami.Ecology as E
import Text.Printf (printf)

meadow, clipped :: Double -> E.Habitat
meadow _ = E.Habitat 0.85 0.65 0.7
clipped t
  | t >= 45 && t < 48 = E.Habitat 0 0.65 0.7
  | otherwise = meadow t

main :: IO ()
main = do
  herd <- either (fail . show) pure (E.flock E.Grazer 11 120 37)
  colony <- either (fail . show) pure (E.flock E.Burrower 8 120 41)
  putStrLn "An early return, then the same instant with the nursery clipped"
  showDay herd meadow 46.875
  showDay herd clipped 46.875
  putStrLn "Rewind to the first call. Follow slots 0 and 1."
  mapM_ (showDay herd meadow) [18.75,26.25,37.5,41.25,48.75,52.5,101.25]
  putStrLn "At midday the burrowers sleep. At dusk they feed."
  mapM_ (showDay colony meadow) [46.875,75]
  -- A game can retain this ID across trips. Slot 0 has a new occupant now.
  case find ((== 0) . E.slot) (E.sample 0 meadow herd) of
    Just a -> print (E.observe (E.animalId a) 52.5 meadow herd)
    Nothing -> putStrLn "Vacant at dawn"

showDay :: E.Flock -> (Double -> E.Habitat) -> Double -> IO ()
showDay flock field t = do
  let animals = E.sample t field flock
  printf "%7.3fs  %2d present\n" t (length animals)
  mapM_ describe (filter ((< 2) . E.slot) animals)
  where
    describe a = printf "  %-16s %-9s %-8s  body %.2f  light %.2f  %s\n"
      (show (E.animalId a)) (show (E.stage a)) (show (E.activity a))
      (E.body a) (E.glow a) (relation a) :: IO ()
    relation a = case (E.tending a,E.parent a) of
      (Just child,_) -> "tending " ++ show child
      (_,Just adult) | E.stage a /= E.Adult -> "parent " ++ show adult
      _ -> ""
