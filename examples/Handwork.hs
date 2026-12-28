-- A potter smooths a bowl. The apprentice needs time to clear a shelf.
-- runghc -XGHC2021 -isrc examples/Handwork.hs
module Main (main) where

import qualified Itonami.Handwork as H
import qualified Itonami.Motion as M
import Text.Printf (printf)

data Hand = PotterRight | ApprenticeLeft deriving (Eq, Show)

pose :: Double -> Double -> M.Transform
pose x y = M.Transform (M.Vec3 x y 0) M.identityQ

main :: IO ()
main = do
  let lipA = M.Vec3 (-0.08) 0 0
      lipB = M.Vec3 0.08 0 0
      giver = H.Reach (M.Vec3 (-0.4) 1.4 0) 0.68 lipA
      taker = H.Reach (M.Vec3 0.34 0.9 0) 0.38 lipB
      wheel = pose (-0.28) 0.9
      shelf = pose 0.38 0.76
  offer <- either (fail . show) pure (H.meet (pose 0 1.35) giver taker)
  clear <- either (fail . show) pure (H.plan shelf [H.Work 2 1] :: Either H.PlanError (H.Plan Hand))
  bowl <- either (fail . show) pure $ H.plan wheel
    [ H.Pick 0.25 PotterRight lipA
    , H.WorkTo 0.75 (pose (-0.28) 1) 1
    , H.Move 0.5 offer
    , H.WaitUntil (H.duration clear)
    , H.Pass 0.75 ApprenticeLeft lipB
    , H.Move 0.5 shelf
    , H.Place 0.25
    ]
  -- Start in the middle of the pass, then rewind.
  mapM_ (showMoment bowl) [2.375, 0.625, 1.75, 2.125, 2.625, 3.5]

showMoment :: H.Plan Hand -> Double -> IO ()
showMoment bowl t = do
  let f = H.sample t bowl
      M.Vec3 x y _ = M.translation (H.objectPose f)
  printf "%5.3fs  %-8s  %3.0f%%  (%5.2f, %4.2f)  %s\n"
    t (show (H.phase f)) (100 * H.progress f) x y (show (H.holders f))
  mapM_ showGrip (H.grips f)
  where
    showGrip g = do
      let M.Vec3 x y _ = H.gripPoint g
      printf "        %-14s  (%5.2f, %4.2f)  weight %.2f\n"
        (show (H.gripHand g)) x y (H.gripWeight g) :: IO ()
