-- | Play a Character Studio recipe on a glTF rig and attach a voice on the
-- same action clock. Model loading, frame evaluation and event matching are pure.
module Itonami.Performance
  ( Recipe
  , RecipeError(..)
  , decodeRecipe
  , encodeRecipe
  , recipeResident
  , recipeCue
  , recipeModelFile
  , recipeVoiceFile
  , PreparedPerformance
  , PerformanceError(..)
  , preparePerformance
  , performanceRecipe
  , performanceRig
  , performanceVoice
  , PerformanceFrame
  , frameSeconds
  , frameMotionSeconds
  , framePose
  , frameGeometry
  , frameVoice
  , VoiceFrame(..)
  , samplePerformance
  , cueMatches
  , sampleEvent
  , inspectPerformance
  ) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Itonami.Asset as Asset
import Itonami.Json (J(..))
import qualified Itonami.Motion as Motion
import Itonami.Performance.Recipe
import qualified Itonami.Project.Types as Project
import qualified Itonami.Voice as Voice

recipeResident, recipeCue, recipeModelFile :: Recipe -> String
recipeResident = residentKey
recipeCue = cueKey
recipeModelFile = modelFile

recipeVoiceFile :: Recipe -> Maybe String
recipeVoiceFile recipe = do
  VoiceLink name _ _ <- voiceLink recipe
  pure name

data PreparedPerformance = PreparedPerformance
  { preparedRecipe :: !Recipe
  , preparedAsset :: !Asset.Asset
  , preparedClip :: !(Maybe (String, Motion.Clip))
  , preparedEdits :: !(Map.Map Motion.BoneId (Motion.Transform -> Motion.Transform))
  , preparedVoice :: !(Maybe BoundVoice)
  }

data BoundVoice = BoundVoice !Voice.VoicePlacement !(Map.Map Double Double)

data PerformanceError
  = ModelLoadError !Asset.AssetError
  | AnimationIndexOutOfRange !Int
  | NodeIndexOutOfRange !Int
  | MissingVoiceBytes !String
  | UnexpectedVoiceBytes
  | VoiceLoadError !Voice.VoiceError
  | InvalidElapsedSeconds !Double
  | InvalidSecondsPerTick !Double
  | InvalidCurrentTick !Double
  | InvalidEventInterval !Int !Int
  | AnimationSampleError !Motion.ClipError
  | MissingPoseNode !Motion.BoneId
  | PoseEditError !Motion.PoseError
  | DeformationError !Asset.AssetError
  deriving (Eq, Show)

describePerformanceError :: PerformanceError -> String
describePerformanceError failure = case failure of
  ModelLoadError reason -> "Model: " ++ Asset.describeAssetError reason
  AnimationIndexOutOfRange n -> "Model has no animation at index " ++ show n ++ "."
  NodeIndexOutOfRange n -> "Model has no node at index " ++ show n ++ "."
  MissingVoiceBytes name -> "Recipe requires WAV bytes for " ++ show name ++ "."
  UnexpectedVoiceBytes -> "Recipe has no voice and received WAV bytes."
  VoiceLoadError reason -> "Voice: " ++ show reason ++ "."
  InvalidElapsedSeconds value -> "Expected nonnegative finite elapsed seconds, received " ++ show value ++ "."
  InvalidSecondsPerTick value -> "Expected positive finite seconds per tick, received " ++ show value ++ "."
  InvalidCurrentTick value -> "Expected a nonnegative finite current tick, received " ++ show value ++ "."
  InvalidEventInterval start end -> "Invalid event interval [" ++ show start ++ "," ++ show end ++ ")."
  AnimationSampleError reason -> "Animation sample: " ++ show reason ++ "."
  MissingPoseNode (Motion.BoneId name) -> "Sampled pose is missing " ++ show name ++ "."
  PoseEditError reason -> "Pose edits: " ++ show reason ++ "."
  DeformationError reason -> "Deformation: " ++ Asset.describeAssetError reason

-- | Resolve indices into the supplied model and schedule the linked WAV.
-- The host resolves 'recipeModelFile' and 'recipeVoiceFile' before calling.
-- Keep the prepared value to sample multiple frames without reloading assets.
preparePerformance :: Recipe -> ByteString -> Maybe ByteString -> Either PerformanceError PreparedPerformance
preparePerformance recipe glb wav = do
  asset <- first ModelLoadError (Asset.loadGLB glb)
  let clips = Asset.assetAnimations asset
      selectClip n = case drop n clips of
        entry:_ -> Right entry
        [] -> Left (AnimationIndexOutOfRange n)
  clip <- traverse selectClip (animationIndex recipe)
  edits <- compileEdits asset recipe
  voice <- bindVoice (voiceLink recipe) wav
  pure (PreparedPerformance recipe asset clip edits voice)

compileEdits :: Asset.Asset -> Recipe
  -> Either PerformanceError (Map.Map Motion.BoneId (Motion.Transform -> Motion.Transform))
compileEdits asset recipe = do
  locals <- Map.fromList <$> traverse localEdit (boneEdits recipe)
  pure (Map.unionWith (.) roots locals)
  where
    nodes = IntMap.fromDistinctAscList (zip [0..] (map fst (Asset.assetNodes asset)))
    localEdit (BoneEdit node (Rotation _ delta)) = do
      key <- maybe (Left (NodeIndexOutOfRange node)) Right (IntMap.lookup node nodes)
      let deltaTransform = Motion.Transform Motion.zeroV delta
      pure (key, (`Motion.composeTransform` deltaTransform))
    Rotation bodyDegrees bodyRotation = body recipe
    rotateRoot = Motion.composeTransform (Motion.Transform Motion.zeroV bodyRotation)
    roots = Map.fromList
      [ (key, rotateRoot)
      | bodyDegrees /= Motion.zeroV
      , Motion.BoneSpec key Nothing _ <- Motion.rigBones (Asset.assetRig asset)
      ]

bindVoice :: Maybe VoiceLink -> Maybe ByteString -> Either PerformanceError (Maybe BoundVoice)
bindVoice Nothing Nothing = Right Nothing
bindVoice Nothing (Just _) = Left UnexpectedVoiceBytes
bindVoice (Just (VoiceLink name _ _)) Nothing = Left (MissingVoiceBytes name)
bindVoice (Just (VoiceLink name start gain)) (Just bytes) = fmap Just . first VoiceLoadError $ do
  clip <- first Voice.VoiceAudioError (Voice.decodeWav bytes)
  markers <- Voice.envelopeMarkers 0.04 clip
  take' <- Voice.mkVoiceTake name clip markers
  let playback = Voice.defaultPlayback { Voice.playbackGain = gain }
  placement <- Voice.placeVoice start playback take'
  let mouth = Map.fromList [(seconds, openness) | Voice.Mouth seconds openness <- Voice.placementMarkers placement]
  pure (BoundVoice placement mouth)

performanceRecipe :: PreparedPerformance -> Recipe
performanceRecipe = preparedRecipe

performanceRig :: PreparedPerformance -> Motion.Rig
performanceRig = Asset.assetRig . preparedAsset

-- | The take and playback parameters for the host's audio device or mixer.
-- Placement times are relative to the start of the action.
performanceVoice :: PreparedPerformance -> Maybe Voice.VoicePlacement
performanceVoice performance = do
  BoundVoice placement _ <- preparedVoice performance
  pure placement

-- | Time until playback starts, source seconds and mouth openness during
-- playback, or a completed take. A recipe with a null voice has no voice frame.
data VoiceFrame = VoiceWaiting !Double | VoicePlaying !Double !Double | VoiceFinished
  deriving (Eq, Show)

data PerformanceFrame = PerformanceFrame
  !Double !(Maybe Double) !Motion.Pose ![Asset.DrawPrimitive] !(Maybe VoiceFrame)
  deriving (Eq, Show)

frameSeconds :: PerformanceFrame -> Double
frameSeconds (PerformanceFrame value _ _ _ _) = value

-- | The clamped animation clock, or 'Nothing' for a rest-pose recipe.
frameMotionSeconds :: PerformanceFrame -> Maybe Double
frameMotionSeconds (PerformanceFrame _ value _ _ _) = value

framePose :: PerformanceFrame -> Motion.Pose
framePose (PerformanceFrame _ _ value _ _) = value

-- | Deformed triangles in scene space. Tint already multiplies the linear
-- base color on each material; apply the usual vertex color in the renderer.
frameGeometry :: PerformanceFrame -> [Asset.DrawPrimitive]
frameGeometry (PerformanceFrame _ _ _ value _) = value

frameVoice :: PerformanceFrame -> Maybe VoiceFrame
frameVoice (PerformanceFrame _ _ _ _ value) = value

-- | Evaluate animation, edits, skinning and voice at one elapsed time.
-- Motion holds its final pose; voice plays once over a half-open interval.
samplePerformance :: Double -> PreparedPerformance -> Either PerformanceError PerformanceFrame
samplePerformance seconds performance = do
  unless (nonnegativeFinite seconds) (Left (InvalidElapsedSeconds seconds))
  (sampled, motionTime) <- case preparedClip performance of
    Nothing -> Right (Asset.assetRestPose asset, Nothing)
    Just (_, clip) -> do
      pose <- first AnimationSampleError (Motion.sampleClip Motion.Clamp seconds clip)
      pure (pose, Just (min seconds (Motion.clipDuration clip)))
  edits <- traverse (readEdit sampled) (Map.toList (preparedEdits performance))
  pose <- first PoseEditError (Motion.setLocalTransforms edits sampled)
  geometry <- first DeformationError (Asset.deformAsset asset pose)
  let Tint _ color = tint (preparedRecipe performance)
  pure (PerformanceFrame seconds motionTime pose (map (tintPrimitive color) geometry)
    (sampleVoiceAt seconds <$> preparedVoice performance))
  where
    asset = preparedAsset performance
    readEdit pose (key, update) = do
      original <- maybe (Left (MissingPoseNode key)) Right (Motion.localTransform pose key)
      pure (key, update original)

tintPrimitive :: Asset.RGBA -> Asset.DrawPrimitive -> Asset.DrawPrimitive
tintPrimitive color primitive =
  let material = Asset.drawMaterial primitive
      base = multiplyColor color (Asset.materialBaseColor material)
  in primitive { Asset.drawMaterial = material { Asset.materialBaseColor = base } }

multiplyColor :: Asset.RGBA -> Asset.RGBA -> Asset.RGBA
multiplyColor (Asset.RGBA r g b a) (Asset.RGBA x y z w) = Asset.RGBA (r*x) (g*y) (b*z) (a*w)

sampleVoiceAt :: Double -> BoundVoice -> VoiceFrame
sampleVoiceAt seconds (BoundVoice placement mouth)
  | seconds < start = VoiceWaiting (start - seconds)
  | seconds >= Voice.placementEnd placement = VoiceFinished
  | otherwise = VoicePlaying (seconds - start) (opennessAt seconds mouth)
  where
    start = Voice.placementStart placement

opennessAt :: Double -> Map.Map Double Double -> Double
opennessAt seconds mouth = case (Map.lookupLE seconds mouth, Map.lookupGT seconds mouth) of
  (Just (a, before), Just (b, after)) ->
    let progress = (seconds - a) / (b - a)
    in before * (1 - progress) + after * progress
  (Just (_, before), Nothing) -> before
  _ -> 0

nonnegativeFinite :: Double -> Bool
nonnegativeFinite value = 0 <= value && not (isInfinite value)

-- | Use the resident and stable rule ID of a successful simulation event.
cueMatches :: Recipe -> Project.Event -> Bool
cueMatches recipe event = Project.outcome event == Project.Done
  && Project.who event == recipeResident recipe
  && Project.action event == recipeCue recipe

-- | Sample a successful activity at a fractional simulation tick. The first
-- argument converts ticks to seconds. The activity owns [event time, end).
sampleEvent :: Double -> Double -> Project.Event -> PreparedPerformance
  -> Either PerformanceError (Maybe PerformanceFrame)
sampleEvent secondsPerTick currentTick event performance = do
  unless (0 < secondsPerTick && not (isInfinite secondsPerTick)) (Left (InvalidSecondsPerTick secondsPerTick))
  unless (nonnegativeFinite currentTick) (Left (InvalidCurrentTick currentTick))
  if cueMatches (performanceRecipe performance) event
    then do
      let start = Project.time event
          end = Project.end event
      unless (start >= 0 && end > start) (Left (InvalidEventInterval start end))
      if currentTick >= fromIntegral start && currentTick < fromIntegral end
        then Just <$> samplePerformance ((currentTick - fromIntegral start) * secondsPerTick) performance
        else Right Nothing
    else Right Nothing

-- | Validate and evaluate an authored character for command-line inspection.
inspectPerformance :: J -> ByteString -> Maybe ByteString -> Double -> Either String J
inspectPerformance value glb wav seconds = do
  recipe <- first describeRecipeError (decodeRecipe value)
  performance <- first describePerformanceError (preparePerformance recipe glb wav)
  frame <- first describePerformanceError (samplePerformance seconds performance)
  pure (frameSummary performance frame)

frameSummary :: PreparedPerformance -> PerformanceFrame -> J
frameSummary performance frame = Obj
  [ ("resident", Str (recipeResident recipe))
  , ("cue", Str (recipeCue recipe))
  , ("model", Str (recipeModelFile recipe))
  , ("seconds", Num (frameSeconds frame))
  , ("animation", maybe Null animationSummary selected)
  , ("geometry", geometrySummary (frameGeometry frame))
  , ("voice", maybe Null (uncurry voiceSummary) ((,) <$> performanceVoice performance <*> frameVoice frame))
  ]
  where
    recipe = performanceRecipe performance
    selected = (,,) <$> animationIndex recipe <*> preparedClip performance <*> frameMotionSeconds frame
    animationSummary (n, (name, clip), elapsed) = Obj
      [ ("index", Num (fromIntegral n))
      , ("name", Str name)
      , ("seconds", Num elapsed)
      , ("durationSeconds", Num (Motion.clipDuration clip))
      ]

geometrySummary :: [Asset.DrawPrimitive] -> J
geometrySummary primitives = Obj
  [ ("primitives", Num (fromIntegral (length primitives)))
  , ("vertices", Num (fromIntegral (sum (map (length . Asset.drawVertices) primitives))))
  , ("triangles", Num (fromIntegral (sum (map ((`div` 3) . length . Asset.drawIndices) primitives))))
  , ("bounds", maybe Null boundsJson volume)
  , ("firstVertex", case verticesWithMaterial of
        (material, vertex):_ -> Obj
          [ ("position", vectorJson (Asset.vertexPosition vertex))
          , ("color", colorJson (multiplyColor (Asset.materialBaseColor material) (Asset.vertexColor vertex)))
          ]
        [] -> Null)
  ]
  where
    verticesWithMaterial =
      [(Asset.drawMaterial primitive, vertex) | primitive <- primitives, vertex <- Asset.drawVertices primitive]
    volume = List.foldl' includePrimitive Nothing primitives
    includePrimitive bounds = List.foldl' includeVertex bounds . Asset.drawVertices
    includeVertex bounds = include bounds . Asset.vertexPosition
    include Nothing point = Just (point, point)
    include (Just (low, high)) point =
      let !lower = combine min low point
          !upper = combine max high point
      in Just (lower, upper)
    combine f (Motion.Vec3 x y z) (Motion.Vec3 a b c) = Motion.Vec3 (f x a) (f y b) (f z c)
    boundsJson (low, high) = Obj [("min", vectorJson low), ("max", vectorJson high)]
    vectorJson (Motion.Vec3 x y z) = Arr (map Num [x,y,z])
    colorJson (Asset.RGBA r g b a) = Arr (map Num [r,g,b,a])

voiceSummary :: Voice.VoicePlacement -> VoiceFrame -> J
voiceSummary placement state = Obj
  [ ("file", Str (Voice.takeName (Voice.placementTake placement)))
  , ("startSeconds", Num (Voice.placementStart placement))
  , ("endSeconds", Num (Voice.placementEnd placement))
  , ("gain", Num (Voice.playbackGain (Voice.placementPlayback placement)))
  , ("sampleRate", Num (fromIntegral (Voice.audioSampleRate audio)))
  , ("status", Str status)
  , ("sourceSeconds", sourceTime)
  , ("mouthOpenness", Num openness)
  ]
  where
    audio = Voice.takeAudio (Voice.placementTake placement)
    (status, sourceTime, openness) = case state of
      VoiceWaiting _ -> ("waiting", Null, 0)
      VoicePlaying elapsed mouth -> ("playing", Num elapsed, mouth)
      VoiceFinished -> ("finished", Null, 0)
