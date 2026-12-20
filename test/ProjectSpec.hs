module ProjectSpec (tests,ioTests) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Function ((&))
import Data.Either (isLeft)
import qualified Data.Map.Strict as M
import Itonami.Json
import Itonami.Project
import Itonami.Observe

world :: Double -> Project
world radius = village 20 [landmark "east" (0,0),landmark "west" (8,0)]
  [resident "a" "east" & living
     [activity "cross" 0 & taking 8 & toward "west",
      activity "reply" 0 & during (0,10) & whenKnown (listensFor "bell")
        & leaving [Relate "trust" "b" (Add 1),Self "bell" (Set 0)]]
  ,resident "b" "east" & living
     [activity "ring" 4 & leaving [Say "bell" 1 radius]]]

passes :: Project -> Int -> (Trace -> Bool) -> Bool
passes p n check = either (const False) check (run p n)

tests :: [(String,Bool)]
tests =
  [ ("heard in motion, wait for landing", passes (world 4) 20
       ((== [(0,"cross"),(4,"ring"),(8,"reply")]) . map (\e -> (time e,action e)) . events))
  , ("short range misses", passes (world 3.999) 20 ((==2) . length . events))
  , ("tie changed by an action",passes (world 4) 20 ((==[Tie "a" "b" "trust" 1]) . finalTies))
  , ("evidence at the controls",passes (world 4) 20
      ((==["cross","ring","reply"]) . map action . explain (8,"a","reply")))
  , ("stable order", run p 90 == run (p {residents=reverse (residents p)}) 90)
  , ("split time at every possible boundary",and
      [ (snapshot <$> (begin p >>= advanceTo i >>= advanceTo 100)) == run p 100 | i <- [0..100] ])
  , ("do not forget late signals across checkpoints",and
      [ (snapshot <$> (begin p >>= advanceTo i >>= advanceTo i)) == run p i | i <- [0..50] ])
  , ("reject time travel",isLeft (begin p >>= advanceTo 12 >>= advanceTo 4))
  , ("hidden fact never changes initiative",sameActions (run p 40) (run (p {facts=M.singleton "secret" 7}) 40))
  , ("expired opportunity never fires", passes expired 48
        ((==[2,14,26,38]) . map time . events))
  , ("nontrivial dependency across a decision snapshot",passes simultaneous 5
        ((==[(2,"say"),(3,"answer")]) . map (\e -> (time e,action e)) . events))
  , ("unaffordable wish cannot spend",passes seat 3 (\t -> finalFacts t == M.singleton "tickets" 0 &&
       map outcome (events t) == [Done,Blocked] && map who (events t) == ["a","z"]))
  , ("blocked actor tries something else", passes seat 7
       ((==["board","board","walk"]) . map action . events))
  , ("stable population under insertion",case (make ["b","z"],make ["a","z","b"]) of
        (Right xs,Right (_:ys)) -> xs == ys
        _ -> False)
  , ("lost handcrafted edit rejected",retain ["a"] [resident "a" "east"] [] == Left (MissingResident "a"))
  , ("signal before answer",passes p 20
        ((==1) . length . discover (hears "a" "ring" `before` acts "a" "reply")))
  , ("temporal bound not met", passes p 20
        (null . discover (within 3 (hears "a" "ring") (acts "a" "reply"))))
  , ("portable project round trip",parseProject (projectJson p) == Right p)
  , ("public invalid record refused",isLeft (begin (p {period=0})))
  , ("runtime overflow diagnosed",isLeft (run overflow 2))
  , ("invalid edits cannot become residents",isLeft (relocate "gone" (0,0) p))
  , ("runtime end of day uses actual period",passes (village 7 [landmark "a" (0,0)]
        [resident "b" "a" & living [activity "mark" 6]]) 50
       ((==[6,13,20,27,34,41,48]) . map time . events)) ]
  where
    p = world 4
    sameActions (Right a) (Right b) = events a == events b
    sameActions _ _ = False
    make ids = populate 420 ids (\k roll -> (resident k "east")
           {memory=M.singleton "pace" (floor (roll "pace" * 200))})
    one = landmark "a" (0,0)
    expired = village 12 [one] [resident "r" "a" & living
      [activity "sleep" 2 & taking 5,activity "miss" 3 & during (3,5)]]
    simultaneous = village 10 [one]
      [resident "a" "a" & living [activity "say" 2 & leaving [Say "cue" 1 0]],
       resident "b" "a" & living [activity "answer" 2 & during (2,5) & whenKnown (listensFor "cue")]]
    passenger k extras = resident k "a" & living
      ((activity "board" 2 & whenPossible (listensFor "tickets")
            & leaving [World "tickets" (Add (-1))]):extras)
    seat = (village 12 [one] [passenger "z" [activity "walk" 3],passenger "a" []])
       {facts=M.singleton "tickets" 1}
    overflow = village 3 [one] [resident "r" "a" & living
      [activity "grow" 0 & leaving [Self "a" (Set 1000000000),Self "a" (Add 1)]]]

ioTests :: IO [(String,Bool)]
ioTests = do
  let load f = do
        b <- BS.readFile f
        either fail pure (decode (T.unpack (TE.decodeUtf8 b)) >>= parseProject)
  a <- load "examples/bellwater.json"
  b <- load "examples/delayed.json"
  x0 <- either fail pure (run a 120)
  y0 <- either fail pure (run b 120)
  let successful k t = [time e | e <- events t, action e == k, outcome e == Done]
  pure
    [ ("bell reaches the baker",successful "light-window" x0 == [38] && successful "light-late" y0 == [60])
    , ("one field changes five lives",length (changedLives x0 y0) == 5)
    , ("who occupies the last seat",map who (filter (\e -> action e == "cross-ferry" && outcome e == Blocked)
        (events x0 ++ events y0)) == ["niko","mara"])
    , ("follow the chain to the lamp",any ((=="ring-bell") . action) (explain (38,"ivo","light-window") x0))
    , ("one small edit, no rewrites",case firstDifference x0 y0 of
         Just (Difference (Just u) (Just v)) -> time u == 14 && end u == 26 && end v == 40
         _ -> False) ]
