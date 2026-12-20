-- Build with -O2 -rtsopts. Run City once for cost, City verify for two
-- independent runs of the same day. No IO is needed while time advances.
module Main (main) where

import Control.Monad (unless)
import Data.Function ((&))
import qualified Data.Map.Strict as Map
import Itonami.Project
import System.Environment (getArgs)

city :: Either PopulationError Project
city = do
  cast <- populate 1701 ["r" ++ show i | i <- [1..10000 :: Int]] worker
  pure (village 86400 [landmark "home" (0,0), landmark "port" (20,0)] cast)
  where
    worker k draw = resident k "home" & living
      [ activity "out" (21600 + floor (draw "start" * 7200))
          & toward "port" & taking 900
      , activity "in" (61200 + floor (draw "end" * 7200))
          & toward "home" & taking 900 & leaving [World "returned" (Add 1)] ]

main :: IO ()
main = do
  args <- getArgs
  p <- either (fail . show) pure city
  t <- either fail pure (run p 86400)
  let totals = (length (people t), length (events t), Map.lookup "returned" (finalFacts t))
  unless (totals == (10000,20000,Just 10000) &&
          all (\person -> place person == "home" && free person < 86400) (people t))
    (fail "Lost a shift")
  print totals
  case args of
    [] -> pure ()
    ["verify"] -> do
      let split = begin (p {residents=reverse (residents p)}) >>= advanceTo 24372 >>= advanceTo 86400
      unless ((snapshot <$> split) == Right t) (fail "Replay disagrees")
      putStrLn "All events, facts, ties and people agree."
    _ -> fail "Usage: City [verify]"
