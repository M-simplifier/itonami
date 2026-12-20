module LifeSpec (tests) where

import Data.Either (isLeft)
import Data.List (permutations)
import Itonami.Life

tests :: [(String,Bool)]
tests =
  [ ("phase with negative clock",phase 96 (-1) == 95 && phase 0 10 == 0)
  , ("clock crossings vs walking",and
       [ occasions period marks a b == [(t,t `mod` period) | t <- [a+1..b], t `mod` period `elem` marks]
       | period <- [1..11], a <- [-24..22], b <- [a..40], marks <- [[],[3,0,-1,3,7,12]] ])
  , ("skip twelve days without double firing",length (occasions 96 [29,30,31] (-1) (96*12-1)) == 36)
  , ("clock ends at machine bounds", occasions 1 [0] (maxBound-2) maxBound == [(maxBound-1,0),(maxBound,0)])
  , ("overlapping appointments rejected",isLeft (routine 3 [(1,True),(1,False)]))
  , ("routine crosses midnight", (at 1 <$> routine 8 [(6,"night"),(2,"day")]) == Right (Span (-2) 2 "night"))
  , ("routine label wraps",fmap (current . at 10) (routine 8 [(6,"night"),(2,"day")]) == Right "day")
  , ("fractions include start",fraction 0 (Span (-2) 2 ()) == (0.5::Double))
  , ("step function",map (progress 0 0) [-1,0,4] == ([0,1,1]::[Double]))
  , ("save and restore",restore (known mind) == mind)
  , ("ignore older reports",recall "bell" mind == Just (4,"near"))
  , ("expiry inclusive",known (forgetBefore 4 mind) == [(4,"bell","near")])
  , ("grant does not split a family",all (\xs -> grant [("seat",1)] xs == result) (permutations claims))
  , ("duplicate claim rejected",isLeft (grant [] [single,single]))
  , ("lost and gained",change "abbc" "bccd" == ("d","a"))
  , ("choose before moving",step "bba" (\s _ -> s) (,) (\_ -> map snd)
       (\s (_,n) -> s+n) (2::Int) == (6,[('a',2),('b',2)])) ]
  where
    mind = restore [(4,"bell","near"),(3,"bell","far"),(2,"shop","open")]
    family = Claim "pair" "seat" 2 0 1
    single = Claim "solo" "seat" 1 1 1
    claims = [family,single]
    result = Right [Declined family 1,Granted single]
