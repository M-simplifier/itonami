module Main (main) where

import Commands (applyEdits, bundle, comparison, dispatch, summary)
import Control.Exception (IOException, displayException, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Itonami.Asset (inspectGLB)
import Itonami.Json (J(..),decode,encode)
import Itonami.Performance (inspectPerformance)
import Itonami.Project (Project, parseProject, projectJson, run, traceJson, residents, residentId)
import Itonami.Voice (wavSummary)
import qualified Mcp
import Output (readUtf8, review, saveNew)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hSetEncoding, stderr, stdout, utf8)
import Text.Read (readMaybe)

main :: IO ()
main = do
  mapM_ (flip hSetEncoding utf8) [stdout,stderr]
  result <- try @IOException (getArgs >>= cli)
  case result of
    Right () -> pure ()
    Left problem -> do
      BS.hPut stderr (TE.encodeUtf8 (T.pack (encode (Obj [("error",Str (displayException problem))]) ++ "\n")))
      exitFailure

help :: String
help = unlines
  [ "Itonami 0.1.0.0   |   NPC authoring and rehearsal"
  , "  itonami check PROJECT"
  , "  itonami run PROJECT TICKS"
  , "  itonami roster PROJECT [--offset N] [--limit N]"
  , "  itonami inspect PROJECT [RESIDENT]"
  , "  itonami discover PROJECT TICKS routes|pairs|blocks|reads [--min N | --who ID]"
  , "                       [--offset N] [--limit N]"
  , "  itonami find PROJECT TICKS [--who ID] [--place ID] [--listener ID]"
  , "                       [--verb ID] [--status ok|blocked] [--offset N] [--limit N]"
  , "  itonami explain PROJECT RESIDENT TICK"
  , "  itonami apply PROJECT EDITS OUT.json"
  , "  itonami compare PROJECT TICKS ALTERNATE"
  , "  itonami explore PROJECT TICKS RESIDENT VERB VARIANTS"
  , "  itonami review PROJECT TICKS OUT.html [ALTERNATE] [--who ID] [--time N]"
  , "  itonami model FILE.glb | voice FILE.wav"
  , "  itonami performance RECIPE MODEL.glb SECONDS [VOICE.wav]"
  , "  itonami mcp PROJECT"
  , "JSON input can be '-' for standard input (except mcp). Outputs must be new files." ]

checked :: Either String a -> IO a
checked = either fail pure

readJson :: FilePath -> IO J
readJson f = readUtf8 f >>= checked . decode

open :: FilePath -> IO Project
open f = readJson f >>= checked . parseProject

report :: J -> IO ()
report = BS.putStr . TE.encodeUtf8 . T.pack . (++ "\n") . encode

count :: String -> IO Int
count s = case readMaybe s of
  Just n | n >= 0 && n <= 1000000 -> pure n
  _ -> fail "Expected a tick count from 0 to 1000000."

numeric :: String -> IO J
numeric s = Num . fromIntegral <$> count s

filters :: [String] -> [String] -> IO [(String,J)]
filters _ [] = pure []
filters allowed (('-':'-':key):v:rest) = do
  unless (key `elem` allowed) (fail ("Unknown filter " ++ key))
  other <- filters allowed rest
  unless (lookup key other == Nothing) (fail ("Duplicate filter " ++ key))
  value <- if key `elem` ["offset","limit","min","time"] then numeric v else pure (Str v)
  pure ((key,value):other)
filters _ _ = fail "Filters take --name value pairs."

focus :: Project -> Int -> [(String,J)] -> J -> IO J
focus _ _ [] packet = pure packet
focus p n fs (Obj body) = do
  case lookup "who" fs of
    Just (Str k) -> unless (any ((==k) . residentId) (residents p)) (fail ("Unknown resident " ++ k))
    _ -> pure ()
  case lookup "time" fs of
    Just (Num t) -> unless (t < fromIntegral n) (fail "Time outside this rehearsal.")
    _ -> pure ()
  pure (Obj (("focus",Obj fs):body))
focus _ _ _ _ = fail "Missing review bundle."

cli :: [String] -> IO ()
cli args = case args of
  ["--version"] -> putStrLn "itonami 0.1.0.0"
  ["--help"] -> putStr help
  [] -> putStr help
  ["check",f] -> open f >>= report . summary
  ["run",f,t] -> do
    p <- open f
    n <- count t
    checked (run p n) >>= report . traceJson
  "roster":f:options -> do
    fs <- filters ["offset","limit"] options
    tool f "roster" fs
  ["inspect",f] -> tool f "inspect" []
  ["inspect",f,a] -> tool f "inspect" [("who",Str a)]
  "find":f:t:options -> do
    n <- numeric t
    fs <- filters ["who","listener","place","verb","status","offset","limit"] options
    tool f "find" (("ticks",n):fs)
  "discover":f:t:mode:options -> do
    n <- numeric t
    fs <- filters ["who","min","offset","limit"] options
    tool f "discover" (("ticks",n):("kind",Str mode):fs)
  ["explain",f,a,t] -> do
    n <- numeric t
    tool f "explain" [("who",Str a),("time",n)]
  ["apply",f,edits,out] -> do
    p <- open f
    j <- readJson edits
    changed <- checked (applyEdits p j)
    saveNew out (encode (projectJson changed) ++ "\n")
    report (summary changed)
  ["compare",f,t,g] -> do
    p <- open f
    q <- open g
    n <- count t
    checked (comparison p q n) >>= report
  ["explore",f,t,a,v,variants] -> do
    n <- numeric t
    alts <- readJson variants
    tool f "explore" [("who",Str a),("verb",Str v),("ticks",n),("variants",alts)]
  "review":f:t:out:options -> case options of
    ('-':'-':_):_ -> render f t out Nothing options
    g:rest -> render f t out (Just g) rest
    [] -> render f t out Nothing []
  ["model",f] -> BS.readFile f >>= checked . inspectGLB >>= report
  ["voice",f] -> BS.readFile f >>= checked . wavSummary >>= report
  ["performance",f,model,t] -> audition f model t Nothing
  ["performance",f,model,t,voice] -> audition f model t (Just voice)
  ["mcp","-"] -> fail "The stdio server needs a project file."
  ["mcp",f] -> open f >>= Mcp.serve . dispatch
  _ -> fail help
  where
    tool f op params = do
      p <- open f
      checked (dispatch p op (Obj params)) >>= report
    render f t out g options = do
      p <- open f
      q <- traverse open g
      n <- count t
      opts <- filters ["who","time"] options
      data0 <- checked (bundle p n q) >>= focus p n opts
      saveNew out (review data0)
      report (Obj [("review",Str out)])
    audition f model t voice = do
      recipe <- readJson f
      body <- BS.readFile model
      sample <- traverse BS.readFile voice
      seconds <- maybe (fail "Expected seconds.") pure (readMaybe t)
      checked (inspectPerformance recipe body sample seconds) >>= report
