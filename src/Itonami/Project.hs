-- | Direct the same people with Haskell, portable JSON, or the studio.
-- The constructors are editable source. 'begin' and 'run' validate the
-- whole project before simulation. Use 'Itonami.Life' for open-ended games.
module Itonami.Project
  ( module Itonami.Project.Types, module Itonami.Project.Engine
  , module Itonami.Project.Codec
  , village, landmark, resident, activity, during, taking, toward
  , whenKnown, whenPossible, leaving, living, listensFor
  , PopulationError(..), populate, variation, retain, relocate
  ) where

import Data.Bits (shiftR, xor)
import Data.Char (ord)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word (Word64)
import Itonami.Project.Codec
import Itonami.Project.Engine
import Itonami.Project.Types

village :: Int -> [Place] -> [Resident] -> Project
village len geography cast = Project "" len M.empty geography [] cast

landmark :: Key -> (Double,Double) -> Place
landmark k (a,b) = Place k k a b "house"

resident :: Key -> Key -> Resident
resident k start = Resident k k start "#C86143" "cat" M.empty []

-- | A one-tick opportunity at the given phase. Extend it with 'during'.
activity :: Key -> Int -> Rule
activity k t = Rule k k 0 t (t+1) Nothing Nothing 1 [] [] []

during :: (Int,Int) -> Rule -> Rule
during (a,b) r = r {starts=a,untilTick=b}

taking :: Int -> Rule -> Rule
taking d r = r {duration=d}

toward :: Key -> Rule -> Rule
toward k r = r {destination=Just k}

whenKnown :: Condition -> Rule -> Rule
whenKnown c r = r {wants=wants r ++ [c]}

whenPossible :: Condition -> Rule -> Rule
whenPossible c r = r {requires=requires r ++ [c]}

leaving :: [Effect] -> Rule -> Rule
leaving es r = r {effects=effects r ++ es}

living :: [Rule] -> Resident -> Resident
living rs a = a {rules=rules a ++ rs}

listensFor :: Key -> Condition
listensFor signal = Condition signal Greater 0 Nothing

-- | Stable variation in [0,1), independent of enumeration and unrelated
-- draws. Include an attribute in the key to vary it separately.
variation :: Int -> Key -> Double
variation seed label = fromIntegral (mix h `shiftR` 11) / 9007199254740992
  where
    h = L.foldl' (\n c -> (n `xor` fromIntegral (ord c)) * 1099511628211)
          (14695981039346656037 `xor` fromIntegral seed) label
    mix :: Word64 -> Word64
    mix a = let b = (a `xor` (a `shiftR` 30)) * 0xbf58476d1ce4e5b9
                c = (b `xor` (b `shiftR` 27)) * 0x94d049bb133111eb
            in c `xor` (c `shiftR` 31)

data PopulationError = DuplicateResident Key | MissingResident Key
  deriving (Eq,Show)

indexed :: [Resident] -> Either PopulationError (M.Map Key Resident)
indexed = L.foldl' add (Right M.empty)
  where
    add outcome0 a = do
      table <- outcome0
      if M.member (residentId a) table then Left (DuplicateResident (residentId a))
      else Right (M.insert (residentId a) a table)

-- | Supply stable names and a generator. Give the generator a separate
-- stream for each field, so adding an outfit cannot change a profession.
populate :: Int -> [Key] -> (Key -> (Key -> Double) -> Resident)
         -> Either PopulationError [Resident]
populate seed ids build = M.elems <$> indexed (map create ids)
  where
    create k = (build k (\field -> variation seed (k ++ "\0" ++ field))) {residentId=k}

-- | Carry selected hand-authored people into a regenerated cast. A lost
-- identity is an author decision, never an excuse to discard their work.
retain :: [Key] -> [Resident] -> [Resident] -> Either PopulationError [Resident]
retain keys old fresh = do
  prior <- indexed old
  next <- indexed fresh
  let keep = S.fromList keys
  case S.lookupMin (S.difference keep (S.intersection (M.keysSet prior) (M.keysSet next))) of
    Just k -> Left (MissingResident k)
    Nothing -> Right (M.elems (M.union (M.restrictKeys prior keep) next))

-- | An author edit, not an in-story move. Start a new rehearsal.
relocate :: Key -> (Double, Double) -> Project -> Either String Project
relocate k (a,b) p
  | not (any ((==k) . placeId) (places p)) = Left ("Unknown place " ++ k)
  | otherwise = validate next >> pure next
  where
    next = p {places=map move (places p)}
    move q | placeId q == k = q {x=a,y=b}
           | otherwise = q
