-- | Right-handed rigid transforms. The character convention is +Y up and +Z forward.
module Itonami.Motion.Math
  ( Vec3 (..)
  , zeroV
  , addV
  , subV
  , scaleV
  , dotV
  , crossV
  , lengthV
  , normalizeV
  , lerpV
  , Quaternion
  , quaternion
  , quaternionComponents
  , identityQ
  , axisAngle
  , inverseQ
  , multiplyQ
  , rotateV
  , slerp
  , rotationBetween
  , rotationAxisAngle
  , Transform (..)
  , identityTransform
  , transformPoint
  , composeTransform
  , inverseTransform
  , interpolateTransform
  , finite
  , finiteV
  , perpendicular
  ) where

-- | A strict vector. Positions and offsets are in metres.
data Vec3 = Vec3 !Double !Double !Double
  deriving (Eq, Show)

zeroV :: Vec3
zeroV = Vec3 0 0 0

addV :: Vec3 -> Vec3 -> Vec3
addV (Vec3 x y z) (Vec3 u v w) = Vec3 (x + u) (y + v) (z + w)

subV :: Vec3 -> Vec3 -> Vec3
subV (Vec3 x y z) (Vec3 u v w) = Vec3 (x - u) (y - v) (z - w)

scaleV :: Double -> Vec3 -> Vec3
scaleV k (Vec3 x y z) = Vec3 (k * x) (k * y) (k * z)

dotV :: Vec3 -> Vec3 -> Double
dotV (Vec3 x y z) (Vec3 u v w) = x * u + y * v + z * w

crossV :: Vec3 -> Vec3 -> Vec3
crossV (Vec3 x y z) (Vec3 u v w) = Vec3 (y * w - z * v) (z * u - x * w) (x * v - y * u)

lengthV :: Vec3 -> Double
lengthV vector
  | magnitude == 0 || not (finiteV vector) = sqrt (dotV vector vector)
  | otherwise = magnitude * sqrt (dotV scaled scaled)
  where
    magnitude = maxAbs vector
    scaled = divideV vector magnitude

-- | Normalize a finite nonzero vector, including subnormal components.
normalizeV :: Vec3 -> Maybe Vec3
normalizeV vector
  | not (finiteV vector) || magnitude == 0 = Nothing
  | otherwise = Just (divideV scaled (sqrt (dotV scaled scaled)))
  where
    magnitude = maxAbs vector
    scaled = divideV vector magnitude

-- | Linear interpolation with weight clamped to @[0,1]@. NaN selects the first value.
lerpV :: Double -> Vec3 -> Vec3 -> Vec3
lerpV weight first second
  | not (weight > 0) = first
  | weight >= 1 = second
  | otherwise = addV (scaleV (1 - weight) first) (scaleV weight second)

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

finiteV :: Vec3 -> Bool
finiteV (Vec3 x y z) = finite x && finite y && finite z

maxAbs :: Vec3 -> Double
maxAbs (Vec3 x y z) = max (abs x) (max (abs y) (abs z))

divideV :: Vec3 -> Double -> Vec3
divideV (Vec3 x y z) d = Vec3 (x / d) (y / d) (z / d)

-- | A unit quaternion in XYZW order, with W the scalar component.
data Quaternion = Quaternion !Double !Double !Double !Double
  deriving (Eq, Show)

-- | Normalize finite, nonzero XYZW components.
quaternion :: Double -> Double -> Double -> Double -> Maybe Quaternion
quaternion x y z w
  | all finite [x, y, z, w] && magnitude > 0 = Just (unitQ (x / magnitude) (y / magnitude) (z / magnitude) (w / magnitude))
  | otherwise = Nothing
  where
    magnitude = max (abs x) (max (abs y) (max (abs z) (abs w)))

quaternionComponents :: Quaternion -> (Double, Double, Double, Double)
quaternionComponents (Quaternion x y z w) = (x, y, z, w)

identityQ :: Quaternion
identityQ = Quaternion 0 0 0 1

-- | Rotation about a finite nonzero axis by an angle in radians.
axisAngle :: Vec3 -> Double -> Maybe Quaternion
axisAngle axis radians
  | not (finite radians) = Nothing
  | otherwise = do
      Vec3 x y z <- normalizeV axis
      let sine = sin (radians / 2)
      pure (unitQ (sine * x) (sine * y) (sine * z) (cos (radians / 2)))

inverseQ :: Quaternion -> Quaternion
inverseQ (Quaternion x y z w) = Quaternion (-x) (-y) (-z) w

-- | Compose rotations so the vector first moves by the second rotation.
multiplyQ :: Quaternion -> Quaternion -> Quaternion
multiplyQ (Quaternion x y z w) (Quaternion u v s t) =
  unitQ
    (w * u + x * t + y * s - z * v)
    (w * v - x * s + y * t + z * u)
    (w * s + x * v - y * u + z * t)
    (w * t - x * u - y * v - z * s)

-- Inputs to this helper are already bounded and have a nonzero norm.
unitQ :: Double -> Double -> Double -> Double -> Quaternion
unitQ x y z w =
  let magnitude = sqrt (x * x + y * y + z * z + w * w)
   in Quaternion (x / magnitude) (y / magnitude) (z / magnitude) (w / magnitude)

rotateV :: Quaternion -> Vec3 -> Vec3
rotateV (Quaternion x y z w) vector
  | rescale = scaleV magnitude (rotate (divideV vector magnitude))
  | otherwise = rotate vector
  where
    magnitude = maxAbs vector
    rescale = (magnitude > 1e150 && finite magnitude) || (magnitude > 0 && magnitude < 1e-150)
    imaginary = Vec3 x y z
    rotate v =
      let crossed = scaleV 2 (crossV imaginary v)
       in addV v (addV (scaleV w crossed) (crossV imaginary crossed))

-- | Shortest-arc spherical interpolation. Weight follows 'lerpV'.
slerp :: Double -> Quaternion -> Quaternion -> Quaternion
slerp weight from@(Quaternion x y z w) to@(Quaternion u v s t)
  | not (weight > 0) = from
  | weight >= 1 = to
  | cosine > 0.9995 = mix (1 - weight) weight
  | otherwise = mix (sin ((1 - weight) * angle) / sine) (sin (weight * angle) / sine)
  where
    rawDot = x * u + y * v + z * s + w * t
    cosine = min 1 (abs rawDot)
    direction = if rawDot < 0 then -1 else 1
    angle = acos cosine
    sine = sin angle
    mix a b =
      let adjusted = direction * b
       in unitQ (a * x + adjusted * u) (a * y + adjusted * v) (a * z + adjusted * s) (a * w + adjusted * t)

-- | Shortest rotation between two finite nonzero vectors. Opposite vectors
-- use a deterministic perpendicular axis.
rotationBetween :: Vec3 -> Vec3 -> Maybe Quaternion
rotationBetween from to = do
  (axis, angle) <- rotationAxisAngle from to
  axisAngle axis angle

rotationAxisAngle :: Vec3 -> Vec3 -> Maybe (Vec3, Double)
rotationAxisAngle from to = do
  a <- normalizeV from
  b <- normalizeV to
  let cosine = dotV a b
      -- Subtract the nearly equal terms before the cross product. This keeps
      -- the axis well conditioned as the two directions become antipodal.
      axis = crossV a (if cosine < 0 then addV b a else subV b a)
      sine = lengthV axis
  case normalizeV axis of
    Just unitAxis | cosine >= 0 || sine > 1e-12 -> pure (unitAxis, atan2 sine cosine)
    _
      | cosine >= 0 -> pure (perpendicular a, 0)
      | otherwise -> pure (perpendicular a, pi)

-- For a unit vector choose the coordinate axis least aligned with it.
perpendicular :: Vec3 -> Vec3
perpendicular vector@(Vec3 x y z) =
  case normalizeV (crossV vector axis) of
    Just direction -> direction
    Nothing -> axis
  where
    axis
      | abs x <= abs y && abs x <= abs z = Vec3 1 0 0
      | abs y <= abs z = Vec3 0 1 0
      | otherwise = Vec3 0 0 1

-- | Rotate, then translate. In a local pose, this maps bone space to parent space.
data Transform = Transform
  { translation :: !Vec3
  , rotation :: !Quaternion
  }
  deriving (Eq, Show)

identityTransform :: Transform
identityTransform = Transform zeroV identityQ

transformPoint :: Transform -> Vec3 -> Vec3
transformPoint (Transform position orientation) point = addV position (rotateV orientation point)

-- | Map a local transform through its parent transform.
composeTransform :: Transform -> Transform -> Transform
composeTransform parent (Transform position orientation) =
  Transform (transformPoint parent position) (multiplyQ (rotation parent) orientation)

inverseTransform :: Transform -> Transform
inverseTransform (Transform position orientation) =
  let inverse = inverseQ orientation
   in Transform (rotateV inverse (scaleV (-1) position)) inverse

interpolateTransform :: Double -> Transform -> Transform -> Transform
interpolateTransform weight (Transform start startRotation) (Transform end endRotation) =
  Transform (lerpV weight start end) (slerp weight startRotation endRotation)
