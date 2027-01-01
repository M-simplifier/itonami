-- A night mail boat every half hour. The post office opens a bag
-- at the same minute that a different one changes boats upriver.
-- runghc -XGHC2021 -isrc examples/Relay.hs
module Main (main) where

import qualified Itonami.Relay as R

main :: IO ()
main = do
  service <- either (fail . show) pure (R.relay (23 * 60 + 40) 30 (-10) 55)
  let midnight = 24 * 60
      now = midnight + 2
  putStrLn "00:02, oldest bag first"
  mapM_ describe (R.active now service)
  putStrLn "Bag zero before and after midnight"
  mapM_ (print . flip (R.track 0) service) [midnight - 5, now, midnight + 32]
  putStrLn "Transfers and openings since 23:59"
  print (R.crossings [22,52] (midnight - 1) now service)

describe :: R.Load -> IO ()
describe (R.Load number elapsed) =
  putStrLn ("Bag " ++ show number ++ "  " ++ action)
  where
    action
      | elapsed < 0 = "packing"
      | elapsed < 22 = "on the first boat"
      | elapsed < 24 = "held by both couriers"
      | elapsed < 52 = "on the second boat"
      | otherwise = "opening at the post office"
