module Main (main) where

import Control.Monad (forM, unless)
import System.Exit (exitFailure)
import qualified AssetSpec
import qualified CodecSpec
import qualified DiscoverySpec
import qualified EcologySpec
import qualified HandworkSpec
import qualified LifeSpec
import qualified MindSpec
import qualified JourneySpec
import qualified MotionSpec
import qualified PerformanceSpec
import qualified ProjectSpec
import qualified RelaySpec
import qualified SocietySpec
import qualified VoiceSpec

main :: IO ()
main = do
  assets <- AssetSpec.ioTests
  performance <- PerformanceSpec.ioTests
  project <- ProjectSpec.ioTests
  let groups =
        [ ("Life",LifeSpec.tests), ("Project",ProjectSpec.tests ++ project)
        , ("Codec",CodecSpec.tests), ("Mind",MindSpec.tests)
        , ("Discovery",DiscoverySpec.tests)
        , ("Journey",JourneySpec.tests), ("Society",SocietySpec.tests)
        , ("Motion",MotionSpec.tests), ("Voice",VoiceSpec.tests)
        , ("Handwork",HandworkSpec.tests)
        , ("Ecology",EcologySpec.tests)
        , ("Relay",RelaySpec.tests)
        , ("Asset",assets), ("Performance",performance) ]
  failures <- forM groups $ \(label,group) -> do
    let bad = [name | (name,ok) <- group, not ok]
    putStrLn (label ++ ": " ++ show (length group - length bad) ++ "/" ++ show (length group))
    mapM_ (putStrLn . ("FAIL " ++)) bad
    pure bad
  unless (all null failures) exitFailure
  putStrLn ("Passed " ++ show (sum (map (length . snd) groups)) ++ " checks.")
