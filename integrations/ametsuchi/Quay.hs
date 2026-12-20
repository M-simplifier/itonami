-- A shorter call in a headwind makes a longer path.
module Main (main) where

import qualified Ametsuchi.Placement as P
import qualified Ametsuchi.Surface as S
import qualified Ametsuchi.Trail as T
import Control.Monad (unless)
import Data.Maybe (isNothing)
import Itonami.Life (change)
import qualified Itonami.Mind as M

type Box = P.Box String Double ()
type Point = (Double,Double,Double)

bank :: S.Surface String Double ()
bank = S.flat "bank" (5,0,1) (8,4) S.Rectangle ()

point :: M.Position -> Point
point (M.Position x y z) = (x,y,z)

-- The crate stands away from the walking line (z = 0) in both poses.
-- The flag's sight line, along z = 2, passes through the old crate.
geometry :: Box -> Double -> M.Occlusion
geometry b wind = M.Occlusion clear (\a c -> if clear a c then wind else wind / 3)
  where clear a c = isNothing (P.boxHit (point a) (point c) b)

see :: Box -> [String]
see b = [fact | reading <- M.perceive M.defaultSenses (geometry b 1)
            (M.Position 0 1 2) [M.VisibleAt (M.Position 10 1 2) [M.Positive "flag"]],
          M.Positive fact <- [M.observationLiteral reading]]

-- Walk from the shed. Stop on the first audible step, including that step.
walk :: Box -> Double -> [Double]
walk b wind = go [0..10]
  where
    go [] = []
    go (x:xs) = x : if null (listen x) then go xs else []
    listen x = M.perceive (M.Senses 0 20 0.15) (geometry b wind) (M.Position x 1 0)
                [M.AudibleAt (M.Position 10 1 0) 1 [M.Positive "home"]]

need :: String -> Maybe a -> IO a
need label = maybe (fail label) pure

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

main :: IO ()
main = do
  before <- need "crate" (P.box 1.4 (S.flat "crate" (5,1.4,2) (0.7,0.7) S.Rectangle ()))
  after <- need "move" (P.moveBox (7,1.4,3.6) (pi/2) before)
  unless (all (P.supportedBy 0.001 bank) [before,after]) (fail "Missing ground")
  let quiet = walk before 1
      windy = walk before 0.55
      newSight = change (see before) (see after)
      contact x = need "ground contact" (T.contact 0.001 bank (x,0,0))
      visits start xs = sequence [T.Step "runner" (start + x) <$> contact x <*> pure 0.5 | x <- xs]
  first <- visits 0 quiet
  second <- visits 20 windy
  stand <- need "stand" (P.standAt 0.15 5.25 2 before)
  paw <- need "crate contact" (T.contact 0.001 (P.boxSurface before) stand)
  moved <- need "same crate" (T.reproject (P.boxSurface after) paw)
  fresh <- checked (T.newTrail 0.5 0.005)
  worn <- checked (T.recordMany (first ++ T.Step "walker" 15 paw 0.7 : second) fresh)
  patches <- checked (T.patches 30 worn)
  atDoor <- contact 0 >>= \c -> checked (T.wearAt 30 c worn)
  atEnd <- contact 8 >>= \c -> checked (T.wearAt 30 c worn)
  recovered <- checked (T.prune 250 worn)
  unless (quiet == [0..5] && windy == [0..8] && newSight == (["flag"],[]) &&
          moved == (7,1.4,3.35) && T.reproject bank paw == Nothing &&
          length patches == 10 && atDoor > atEnd && atEnd > 0 && T.cellCount recovered == 0)
    (fail "Unexpected path, sight line or footprint")
  print (quiet,windy)
  print (newSight,stand,moved)
  print (atDoor,atEnd,T.cellCount recovered)
