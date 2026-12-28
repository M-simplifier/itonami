module HandworkSpec (tests) where

import qualified Itonami.Handwork as H
import qualified Itonami.Motion as M

tests :: [(String, Bool)]
tests =
  [ ("ownership at every seam", check $ \p ->
      map (H.holders . at p) [0,1,2,3,4,5,6,7,8,9,10] ==
        ["","L","L","L","L","L","LR","R","R","",""])
  , ("closing and opening weights are independent of ownership", check $ \p ->
      map (map grip . H.grips . at p) [0.5,5.5,6.5,7.5,9.5] ==
        [[('L',0.5,False)],[('L',1,True),('R',0.5,False)],
         [('L',1,True),('R',1,True)],[('L',0.5,False),('R',1,True)],[('R',0.5,False)]])
  , ("seek past wait to the same instant", check $ \p ->
      let ts = [0,0.125 .. 10]
       in map (at p) ts == reverse (map (at p) (reverse ts))
          && H.duration p == 10 && H.phase (at p 6.25) == H.Passing)
  , ("one clock for travel and work", check $ \p ->
      let f = at p 1.5 in H.progress f == 0.5 && H.objectPose f == pose 1 0 0)
  , ("absolute waits do not add stale time", check $ \p ->
      all (\t -> let f = at p t in H.progress f == 1 && H.objectPose f == pose 2 0 0)
        [2,2.125 .. 8] && H.phase (at p 4) == H.Waiting)
  , ("dense sweep of contact and progress", check $ \p ->
      let fs = [at p (fromIntegral i / 1000) | i <- [1000..8999 :: Int]]
       in all consistent fs && and (zipWith (<=) (map H.progress fs) (map H.progress (drop 1 fs))))
  , ("continuous across all joins, missing hands have zero weight", check $ \p ->
      all (\t -> close (at p (t-1e-7)) (at p (t+1e-7))) [1..10])
  , ("ends clamp, NaN selects start", check $ \p ->
      at p (-1) == at p 0 && at p nan == at p 0 && at p inf == at p 10
        && H.phase (at p 10) == H.Finished && null (H.grips (at p 10)))
  , ("can end held and use two hands on one actor",
      case H.plan origin [H.Pick 1 (1 :: Int,'L') left, H.Pass 3 (1,'R') right] of
        Right p -> H.holders (at p 4) == [(1,'R')] && H.holders (at p 2) == [(1,'L'),(1,'R')]
        Left _ -> False)
  , ("work on support and pick up again",
      case make [H.Work 2 0.75, takeL, H.Place 1, H.Pick 1 'R' right] of
        Right p -> H.progress (at p 1) == 0.375 && H.holders (at p 6) == "R"
        Left _ -> False)
  , ("rotation moves each socket around one pivot", rotated)
  , ("empty plan stays put", case make [] of
        Right p -> H.duration p == 0 && H.objectPose (at p 7) == origin
        Left _ -> False)
  , ("no owner", all (reject (H.NotHeld 0) . pure)
        [H.Move 1 origin, H.WorkTo 1 origin 0, H.Place 1, H.Pass 1 'L' left])
  , ("duplicate owner", reject (H.AlreadyHeld 1) [takeL,takeL]
        && reject (H.SameHand 1) [takeL,H.Pass 1 'L' right])
  , ("malformed offsets or poses", reject (H.InvalidTarget 0) [H.Pick 1 'L' (v nan)]
        && reject (H.InvalidTarget 1) [takeL,H.Move 1 (pose 0 inf 0)]
        && case H.plan (pose 0 0 nan) [takeL] of Left H.InvalidInitialPose -> True; _ -> False)
  , ("invalid / regressing progress", all (\x -> reject (H.InvalidProgress 1)
        [H.Work 1 0.5,H.Work 1 x]) [0.25,1.01,nan,inf])
  , ("invalid clocks", all (reject (H.InvalidTime 0) . pure)
        [H.Pick 0 'L' left,H.Hold nan,H.WaitUntil (-1),H.WaitUntil inf,H.Work (-1) 0.5])
  , ("unrepresentable intervals", reject (H.InvalidTime 1) [H.WaitUntil 1e20,H.Hold 1]
        && reject (H.InvalidTime 2) [takeL,H.WaitUntil (2**53),H.Pass 2 'R' right])
  , ("already reachable, unequal heights",
      H.meet (pose 0 1 0) (H.Reach (M.Vec3 0 1.5 0) 0.6 left)
        (H.Reach (M.Vec3 0 0.75 0) 0.4 right) == Right (pose 0 1 0))
  , ("common rim given by a 3-4-5 triangle",
      case H.meet (pose 0 7 0) (arm (-3) 5) (arm 3 5) of
        Right p -> near (M.translation p) (M.Vec3 0 4 0)
        Left _ -> False)
  , ("one active constraint", H.meet (pose 8 0 0) (arm 0 3) (arm 2 2) == Right (pose 3 0 0))
  , ("nested and concentric", H.meet (pose 8 0 0) (arm 0 2) (arm 0 3) == Right (pose 2 0 0))
  , ("tangent and zero reach", H.meet (pose 0 8 0) (arm 0 1) (arm 3 2) == Right (pose 1 0 0)
        && H.meet (pose 1 0 0) (arm 0 0) (arm 0 1) == Right origin)
  , ("gap includes both local offsets", H.meet origin (H.Reach (v (-2)) 1 left)
        (H.Reach (v 2) 1 right) == Left (H.ApartBy 1.5))
  , ("invalid geometry", all (\a -> H.meet origin a (arm 0 1) == Left H.InvalidReach)
        [arm 0 (-1),arm nan 1,arm 0 inf,H.Reach M.zeroV 1 (v nan)])
  , ("meeting is feasible and independent of hand order", and
      [feasible (pose x y 1) (arm 0 r) (arm d s)
        | x <- [-2,0,1,7], y <- [0,1,4], r <- [0.5,1,2], s <- [1,2,3], d <- [0,0.125..r+s]])
  ]
  where
    grip g = (H.gripHand g,H.gripWeight g,H.holding g)
    check f = either (const False) f (make
      [takeL,H.WorkTo 1 (pose 2 0 0) 1,H.Hold 1,H.WaitUntil 2,H.WaitUntil 5,
       H.Pass 3 'R' right,H.Move 1 origin,H.Place 1])
    reject e steps = case make steps of Left err -> err == e; Right _ -> False
    nan = 0/0
    inf = 1/0

make :: [H.Step Char] -> Either H.PlanError (H.Plan Char)
make = H.plan origin

takeL :: H.Step Char
takeL = H.Pick 1 'L' left

at :: H.Plan h -> Double -> H.Frame h
at = flip H.sample

origin :: M.Transform
origin = M.identityTransform

v :: Double -> M.Vec3
v x = M.Vec3 x 0 0

left, right :: M.Vec3
left = v (-0.25)
right = v 0.25

pose :: Double -> Double -> Double -> M.Transform
pose x y z = M.Transform (M.Vec3 x y z) M.identityQ

arm :: Double -> Double -> H.Reach
arm x r = H.Reach (v x) r M.zeroV

near :: M.Vec3 -> M.Vec3 -> Bool
near a b = M.lengthV (M.subV a b) < 1e-10

consistent :: H.Frame Char -> Bool
consistent f = H.holders f `elem` ["L","LR","R"] && all aligned (H.grips f)
  where
    aligned g = H.gripWeight g >= 0 && H.gripWeight g <= 1
      && (not (H.holding g) || H.gripWeight g == 1)
      && near (H.gripPoint g) (M.addV (M.translation (H.objectPose f))
           (if H.gripHand g == 'L' then left else right))

close :: H.Frame Char -> H.Frame Char -> Bool
close a b = near (M.translation (H.objectPose a)) (M.translation (H.objectPose b))
  && abs (H.progress a - H.progress b) < 1e-10
  && all (\h -> abs (weight a h - weight b h) < 1e-10) "LR"
  where weight f h = sum [H.gripWeight g | g <- H.grips f, H.gripHand g == h]

rotated :: Bool
rotated = case M.axisAngle (M.Vec3 0 0 1) pi of
  Nothing -> False
  Just q ->
    let goal = M.Transform (v 2) q
        a = H.Reach (v 2.25) 1e-8 left
        b = H.Reach (v 1.75) 1e-8 right
     in case make [takeL,H.Move 2 goal,H.Pass 3 'R' right] of
          Right p -> case (H.grips (at p 2), H.grips (at p 4)) of
            ([g],[l,r]) -> near (H.gripPoint g) (M.Vec3 1 (-0.25) 0)
              && near (H.gripPoint l) (v 2.25) && near (H.gripPoint r) (v 1.75)
              && H.meet goal a b == Right goal
            _ -> False
          Left _ -> False

feasible :: M.Transform -> H.Reach -> H.Reach -> Bool
feasible target a b = case (H.meet target a b,H.meet target b a) of
  (Right p, Right q) -> near (M.translation p) (M.translation q) && fits p a && fits p b
  _ -> False
  where
    fits p (H.Reach shoulder radius local) =
      M.lengthV (M.subV (M.transformPoint p local) shoulder) <= radius + 1e-10
