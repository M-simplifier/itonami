module PerformanceSpec (ioTests) where

import Control.Exception (IOException, try)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.List (find)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as UTF8
import qualified Itonami.Asset as Asset
import Itonami.Json (J(..), decode, encode)
import qualified Itonami.Motion as Motion
import Itonami.Motion (Vec3(..))
import Itonami.Performance
import qualified Itonami.Project as Project
import qualified Itonami.Voice as Voice

ioTests :: IO [(String, Bool)]
ioTests = do
  fixtures <- try @IOException readFixtures
  pure (codecTests ++ case fixtures of
    Left _ -> [("character recipe, rig, voice and project fixtures are available", False)]
    Right (recipeBytes, model, voice, projectBytes) -> case (readJson recipeBytes, readJson projectBytes >>= Project.parseProject) of
      (Right recipe, Right project) -> fixtureTests recipe model voice project
      _ -> [("character recipe and scheduler fixtures parse", False)])
  where
    readFixtures = (,,,)
      <$> BS.readFile "examples/figure/lantern.json"
      <*> BS.readFile "examples/figure/lantern.glb"
      <*> BS.readFile "examples/voice/ferry-answer.wav"
      <*> BS.readFile "examples/bellwater.json"
    readJson bytes = first show (UTF8.decodeUtf8' bytes) >>= decode . Text.unpack

codecTests :: [(String, Bool)]
codecTests =
  [ ("character recipe preserves case, Unicode and edit values through JSON", case decodeRecipe source of
      Right recipe -> encodeRecipe recipe == source
        && (decode (encode (encodeRecipe recipe)) >>= first show . decodeRecipe) == Right recipe
      Left _ -> False)
  , ("character recipe reports duplicate property names",
      decodeRecipe (addField "resident" (Str "una") source) == Left (DuplicateField "resident"))
  , ("character recipe reports missing and unknown properties",
      decodeRecipe (deleteField "tint" source) == Left (MissingField "tint")
        && decodeRecipe (addField "offset" (Num 0) source) == Left (UnknownField "offset"))
  , ("character recipe rejects a future version and a display name used as a cue",
      decodeRecipe (setField "version" (Num 3) source) == Left (UnsupportedVersion 3)
        && isLeft (decodeRecipe (setField "cue" (Str "Answer the bell") source)))
  , ("character recipe rejects unsafe or reserved asset basenames", all badModel
      ["../figure.glb", "room/lantern.glb", "room\\lantern.glb", "c:figure.glb", "aux .copy.glb", "LPT².glb",
       "NUL.glb", "figure.glb ", ".GLB", "figure\x7f.glb", replicate 125 'x' ++ ".glb"])
  , ("character recipe rejects invalid indices, angles and duplicated node edits",
      all (isLeft . decodeRecipe)
        [ setField "animation" (Num 1.5) source
        , setField "animation" (Num 1000000001) source
        , setField "body" (Arr [Num 181, Num 0, Num 0]) source
        , setField "body" (Arr [Num 0, Num (0/0), Num 0]) source
        , setField "bones" (Arr [bone (-1)]) source
        ] && decodeRecipe (setField "bones" (Arr [bone 1, bone 1]) source) == Left (DuplicateBoneEdit 1))
  , ("character recipe checks nested voice fields and finite gain bounds",
      decodeRecipe (setField "voice" (Obj [("file", Str "voice.wav"), ("start", Num 0)]) source)
        == Left (MissingField "voice.gain")
        && all (isLeft . decodeRecipe)
          [setField "voice" (voice 0 (Num (1/0))) source, setField "voice" (voice 3601 (Num 1)) source])
  ]
  where
    source = Obj
      [ ("version", Num 1), ("resident", Str "ivo"), ("cue", Str "answer-bell")
      , ("model", Str "提灯🏮.GLB"), ("animation", Num 0), ("tint", Str "#fFc286")
      , ("body", zeroAngles), ("bones", Arr [bone 1]), ("voice", voice 0.25 (Num 0.82))
      ]
    bone n = Obj [("node", Num n), ("rotate", Arr [Num 15, Num 0, Num 10])]
    voice start gain = Obj [("file", Str "返事.WAV"), ("start", Num start), ("gain", gain)]
    badModel name = isLeft (decodeRecipe (setField "model" (Str name) source))

fixtureTests :: J -> BS.ByteString -> BS.ByteString -> Project.Project -> [(String, Bool)]
fixtureTests value model wav project =
  [ ("lantern fixture is a lossless Character Studio recipe", case decodeRecipe value of
      Right recipe -> encodeRecipe recipe == value
        && recipeResident recipe == "ivo"
        && recipeCue recipe == "answer-bell"
        && recipeModelFile recipe == "lantern.glb"
        && recipeVoiceFile recipe == Just "ferry-answer.wav"
      Left _ -> False)
  , ("character bind rejects unavailable model indices and invalid GLB", badAssetReferences)
  , ("character bind checks missing, unexpected and malformed WAV", badVoiceReferences)
  , ("character samples a fully weighted joint after local and body edits", geometryMatches)
  , ("body turns translated roots while local edits preserve translations", rootOffsetMatches)
  , ("character multiplies linear material color once and keeps vertex color and alpha", tintMatches)
  , ("character poses clamp at clip end and rest-pose recipes need no sound", clampMatches)
  , ("voice starts once at the recipe offset on the same clock as the pose", voiceClocksMatch)
  , ("voice renders the authored onset, gain and source duration", voiceRenderMatches)
  , ("a real Bellwater action calls the matching voiced performance at fractional ticks", actionMatches)
  , ("character CLI inspects deformed geometry, selected clip and voice", inspectionMatches)
  , ("invalid frame clocks are rejected before sampling",
      case prepared of
        Just p -> all (isLeft . (`samplePerformance` p)) [(-1), 0/0, 1/0]
        Nothing -> False)
  ]
  where
    bound recipeJson glb audio = do
      recipe <- first show (decodeRecipe recipeJson)
      first show (preparePerformance recipe glb audio)
    prepared = rightValue (bound value model (Just wav))
    restJson = setField "voice" Null . setField "animation" Null
      . setField "body" zeroAngles . setField "bones" (Arr []) . setField "tint" (Str "#FFFFFF") $ value
    rest = rightValue (bound restJson model Nothing)
    at seconds performance = rightValue (samplePerformance seconds performance)
    alteredNode = Obj [("node", Num 77), ("rotate", zeroAngles)]
    boundWithError recipeJson binary audio = rightValue (decodeRecipe recipeJson) >>= errorOf binary audio
    errorOf glb audio recipe = case preparePerformance recipe glb audio of
      Left failure -> Just failure
      Right _ -> Nothing
    badAssetReferences = boundWithError (setField "animation" (Num 2) value) model (Just wav) == Just (AnimationIndexOutOfRange 2)
      && boundWithError (setField "bones" (Arr [alteredNode]) value) model (Just wav) == Just (NodeIndexOutOfRange 77)
      && case boundWithError value BS.empty (Just wav) of
        Just (ModelLoadError _) -> True
        _ -> False
    badVoiceReferences = boundWithError value model Nothing == Just (MissingVoiceBytes "ferry-answer.wav")
      && boundWithError restJson model (Just wav) == Just UnexpectedVoiceBytes
      && case boundWithError value model (Just (BS.take 6 wav)) of
        Just (VoiceLoadError _) -> True
        _ -> False
    geometryMatches = maybe False id $ do
      resting <- rest >>= at 0
      bent <- prepared >>= at 0.5
      (before, after) <- find (atTip . Asset.vertexPosition . fst) (zip (vertices resting) (vertices bent))
      let positionMatches = nearVector (aroundPivot (Asset.vertexPosition before)) (Asset.vertexPosition after)
          normalMatches = case (Asset.vertexNormal before, Asset.vertexNormal after) of
            (Just source, Just actual) -> nearVector (rotateY 20 (bend source)) actual
            _ -> False
      pure (positionMatches && normalMatches)
    atTip (Vec3 _ y _) = y > 1.62
    aroundPivot (Vec3 x y z) =
      let Vec3 u v w = bend (Vec3 x (y - 0.8) z)
      in rotateY 20 (Vec3 u (v + 0.8) w)
    -- The fixture clip has a -35 degree hinge key at 0.5 seconds.
    bend = rotateZ (-25) . rotateX 15
    rootOffsetMatches = maybe False id $ do
      let rootEdit = Obj [("node", Num 0), ("rotate", Arr [Num 30, Num 0, Num 0])]
          rotated = setField "body" (Arr [Num 0, Num 0, Num 90]) (setField "bones" (Arr [rootEdit]) value)
      setup <- rightValue (bound rotated model (Just wav))
      frame <- at 0.75 setup
      root <- Motion.localTransform (framePose frame) (Motion.BoneId "node:0")
      let axis = Vec3 0 1 0
          expected = rotateZ 90 (rotateX 30 axis)
      pure (nearVector (Motion.translation root) (Vec3 (-0.08) 0 0)
        && nearVector (Motion.rotateV (Motion.rotation root) axis) expected)
    tintMatches = case (rest >>= at 0, prepared >>= at 0) of
      (Just before, Just after) -> case (frameGeometry before, frameGeometry after) of
        (old:_, new:_) ->
          let Asset.RGBA r g b a = Asset.materialBaseColor (Asset.drawMaterial old)
              Asset.RGBA x y z w = Asset.materialBaseColor (Asset.drawMaterial new)
          in near r x && near (g * 194 / 255) y && near (b * 134 / 255) z && a == w
            && map Asset.vertexColor (Asset.drawVertices old) == map Asset.vertexColor (Asset.drawVertices new)
        _ -> False
      _ -> False
    clampMatches = maybe False id $ do
      active <- prepared
      lastFrame <- at 2 active
      later <- at 3 active
      silent <- rest >>= at 0.6
      pure (frameMotionSeconds later == Just 2
        && framePose later == framePose lastFrame && frameGeometry later == frameGeometry lastFrame
        && frameMotionSeconds silent == Nothing && frameVoice silent == Nothing
        && Motion.poseRig (framePose later) == performanceRig active)
    voiceClocksMatch = maybe False id $ do
      active <- prepared
      placement <- performanceVoice active
      waiting <- at 0.125 active
      onset <- at 0.25 active
      talking <- at 0.5 active
      off <- at (Voice.placementEnd placement) active
      pure (frameVoice waiting == Just (VoiceWaiting 0.125)
        && frameVoice onset == Just (VoicePlaying 0 0)
        && frameVoice off == Just VoiceFinished
        && frameMotionSeconds talking == Just 0.5
        && case frameVoice talking of
          Just (VoicePlaying source openness) -> source == 0.25 && openness > 0 && openness <= 1
          _ -> False)
    voiceRenderMatches = maybe False id $ do
      placement <- prepared >>= performanceVoice
      audio <- rightValue (Voice.renderAudition 24000 Voice.Mono [placement])
      let source = Voice.takeAudio (Voice.placementTake placement)
      pure (Voice.placementStart placement == 0.25
        && Voice.playbackGain (Voice.placementPlayback placement) == 0.82
        && Voice.audioFrames audio == 6000 + Voice.audioFrames source
        && all (== 0) (take 6000 (Voice.audioSamples audio))
        && near (Voice.audioPeak audio) (Voice.audioPeak source * 0.82))
    actionMatches = maybe False id $ do
      performance <- prepared
      trace <- rightValue (Project.run project 120)
      event <- find (cueMatches (performanceRecipe performance)) (Project.events trace)
      let start = fromIntegral (Project.time event)
          end = fromIntegral (Project.end event)
          perform tick cue = sampleEvent 0.5 tick cue performance
      speaking <- rightValue (perform (start + 1) event) >>= id
      pure (frameSeconds speaking == 0.5 && frameMotionSeconds speaking == Just 0.5
        && isSpeaking (frameVoice speaking)
        && perform (start - 0.25) event == Right Nothing
        && perform end event == Right Nothing
        && perform start (event { Project.outcome = Project.Blocked }) == Right Nothing
        && perform start (event { Project.action = "unrelated" }) == Right Nothing
        && perform start (event { Project.who = "someone-else" }) == Right Nothing
        && perform (start + 1) (event { Project.performed = "A display label" }) == Right (Just speaking)
        && isLeft (sampleEvent 0 start event performance)
        && isLeft (perform (1/0) event))
    isSpeaking (Just (VoicePlaying 0.25 _)) = True
    isSpeaking _ = False
    inspectionMatches = maybe False id $ do
      firstFrame <- rightValue (inspectPerformance value model (Just wav) 0.125)
      activeFrame <- rightValue (inspectPerformance value model (Just wav) 0.5)
      animation <- field "animation" activeFrame
      voice <- field "voice" activeFrame
      activeGeometry <- field "geometry" activeFrame
      mutedGeometry <- field "geometry" firstFrame
      pure (field "name" animation == Just (Str "Signal")
        && field "seconds" animation == Just (Num 0.5)
        && field "status" voice == Just (Str "playing")
        && field "sourceSeconds" voice == Just (Num 0.25)
        && field "primitives" activeGeometry == Just (Num 4)
        && field "bounds" activeGeometry /= field "bounds" mutedGeometry)

vertices :: PerformanceFrame -> [Asset.DrawVertex]
vertices = concatMap Asset.drawVertices . frameGeometry

rightValue :: Either e a -> Maybe a
rightValue = either (const Nothing) Just

field :: String -> J -> Maybe J
field name (Obj entries) = lookup name entries
field _ _ = Nothing

zeroAngles :: J
zeroAngles = Arr [Num 0, Num 0, Num 0]

setField :: String -> J -> J -> J
setField name value (Obj entries) = Obj
  [(key, if key == name then value else item) | (key,item) <- entries]
setField _ _ other = other

addField :: String -> J -> J -> J
addField name value (Obj entries) = Obj ((name,value):entries)
addField _ _ other = other

deleteField :: String -> J -> J
deleteField name (Obj entries) = Obj (filter ((/= name) . fst) entries)
deleteField _ other = other

near :: Double -> Double -> Bool
near a b = abs (a - b) < 0.000002

nearVector :: Vec3 -> Vec3 -> Bool
nearVector (Vec3 a b c) (Vec3 x y z) = near a x && near b y && near c z

rotateX, rotateY, rotateZ :: Double -> Vec3 -> Vec3
rotateX degrees (Vec3 x y z) = Vec3 x (c*y - s*z) (s*y + c*z)
  where (s,c) = sinCos degrees
rotateY degrees (Vec3 x y z) = Vec3 (c*x + s*z) y (c*z - s*x)
  where (s,c) = sinCos degrees
rotateZ degrees (Vec3 x y z) = Vec3 (c*x - s*y) (s*x + c*y) z
  where (s,c) = sinCos degrees

sinCos :: Double -> (Double, Double)
sinCos degrees = (sin angle, cos angle)
  where angle = degrees * pi / 180
