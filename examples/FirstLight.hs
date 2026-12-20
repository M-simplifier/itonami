-- Move one doorstep until the last listener falls out of earshot.
module Main (main) where

import Control.Monad (unless)
import Data.Function ((&))
import Itonami.Project
import Itonami.Observe (acts, hears, preserve, within)

harbour :: Project
harbour = village 24 [landmark "quay" (0,0), landmark "inn" (3,4)]
  [ resident "rower" "quay" & living
      [activity "whistle" 6 & leaving [Say "home" 1 5]]
  , resident "keeper" "inn" & living
      [activity "light" 6 & during (6,10) & whenKnown (listensFor "home")
        & leaving [World "lamp" (Set 1)]] ]

main :: IO ()
main = do
  a <- either fail pure (run harbour 12)
  b <- either fail pure (relocate "inn" (3,4.01) harbour >>= flip run 12)
  let greeting = within 1 (hears "keeper" "whistle") (acts "keeper" "light")
  unless (map time (events a) == [6,7] && map time (events b) == [6] &&
          preserve greeting a /= Nothing && preserve greeting b == Nothing)
    (fail "Unexpected reply")
  mapM_ (print . map (\e -> (time e,performed e,heard e)) . events) [a,b]
