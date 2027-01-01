module RelaySpec (tests) where

import qualified Itonami.Relay as R

tests :: [(String, Bool)]
tests =
  [ ("invalid period", all (\p -> R.relay 1 p 0 4 == Left R.NonPositivePeriod) [0,-3])
  , ("empty window", all (\end -> R.relay 1 5 2 end == Left R.EmptyWindow) [2,-1])
  , ("before the epoch", night $ \s -> R.latest 1419 s == R.Load (-1) 29)
  , ("exact release", night $ \s -> R.latest 1420 s == R.Load 0 0)
  , ("three generations, one clock", night $ \s ->
      R.active 1442 s == [R.Load (-1) 52,R.Load 0 22,R.Load 1 (-8)])
  , ("one release across midnight", night $ \s ->
      map (\t -> R.track 0 t s) [1409,1410,1439,1440,1474,1475] ==
        [Nothing,Just (R.Load 0 (-10)),Just (R.Load 0 19),Just (R.Load 0 20),
         Just (R.Load 0 54),Nothing])
  , ("gaps and entirely delayed windows", check (R.relay (-5) 8 13 15) $ \s ->
      R.active 7 s == [] && R.active 8 s == [R.Load 0 13]
        && R.active 10 s == [] && R.latest 8 s == R.Load 1 5)
  , ("coincident marks preserve identity, oldest first", night $ \s ->
      R.crossings [22,52,22,-8,55,-11] 1441 1442 s ==
        [(1442,R.Load (-1) 52),(1442,R.Load 0 22),(1442,R.Load 1 (-8))])
  , ("one jump includes loads that are already gone", night $ \s ->
      R.crossings [22] 1412 1502 s ==
        [(1442,R.Load 0 22),(1472,R.Load 1 22),(1502,R.Load 2 22)])
  , ("rewind or pause fires nothing", night $ \s ->
      null (R.crossings [0] 1421 1420 s) && null (R.crossings [0] 1420 1420 s))
  , ("no walk from the epoch", night $ \s ->
      let n = 10 ^ (80 :: Int)
          t = 1420 + n * 30
       in R.latest t s == R.Load n 0 && R.releasedAt (-n) s == 1420 - n * 30
          && R.active t s == [R.Load (n-1) 30,R.Load n 0]
          && null (R.crossings [55] (-t) t s)
          && take 1 (R.crossings [0] t (t*t) s) == [(t+30,R.Load (n+1) 0)])
  , ("serial shift preserves age", night $ \s ->
      let shift (R.Load n a) = R.Load (n+1) a
       in all (\t -> map shift (R.active t s) == R.active (t+30) s) [-80..80])
  , ("active and crossed loads match an explicit calendar", and
      [ calendar origin period begin end
      | origin <- [-2,0,3], period <- [1..5], begin <- [-6,-1,0,3], end <- [begin+1,begin+7] ])
  ]
  where
    check built predicate = either (const False) predicate built
    night = check (R.relay 1420 30 (-10) 55)

-- Enumerate a finite calendar wide enough for all observations below.
-- Its reference model does not use division or modulo.
calendar :: Integer -> Integer -> Integer -> Integer -> Bool
calendar origin period begin end = case R.relay origin period begin end of
  Left _ -> False
  Right service ->
    let departures = [(number,origin + number * period) | number <- [-32..32]]
        expected t = [R.Load n (t-start) | (n,start) <- departures,
                      start + begin <= t, t < start + end]
        marks = [begin,0,2,end-1,end]
        events = [(t,load) | t <- [-8..9], load <- expected t, R.age load `elem` marks]
        between lo hi = R.crossings marks lo hi service
        agrees t = R.active t service == expected t &&
          all (\load -> R.track (R.serial load) t service == Just load) (expected t)
     in all agrees [-9..9] && between (-9) 9 == events
          && all (\b -> between (-9) b ++ between b 9 == events) [-9..9]
