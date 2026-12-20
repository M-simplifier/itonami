module SocietySpec (tests) where

import Control.Monad (foldM)
import Data.List (permutations, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Itonami.Society

tests :: [(String, Bool)]
tests =
  [ ("society keeps ties directed across time", directedHistory)
  , ("society records membership changes and ordered evidence", membershipHistory)
  , ("society replays evidence and rejects backdated changes", replayHistory)
  , ("society barters among three parties without creating goods", barterConserves)
  , ("society commits the same barter after reordering transfer legs", barterPermutations)
  , ("society rejects overspending across multiple outgoing legs", rejectsOverspending)
  , ("society checks gross funding even when a party receives goods", rejectsCirculatingCredit)
  , ("society checks unique ownership and rejects duplicate item use", rejectsOwnershipErrors)
  , ("society rejects malformed transfers and keeps inventories sparse", validatesExchange)
  , ("society can deliver a previously unfunded promise on its deadline", fulfillsOnDeadline)
  , ("society rejects late delivery and expires a promise exactly once", expiresPromise)
  , ("society adjusts the expiry index when a promise is renounced", expiresInDeadlineOrder)
  , ("society rejects stale time, malformed terms, and reused promise IDs", validatesPromises)
  , ("society rotates service for persistent claims to a single seat", rotatesSeat)
  , ("society grants all resources in a bundle or none", bundleAtomicity)
  , ("society resets the wait of absent claimants", resetsAbsent)
  , ("society rejects malformed claims", validatesClaims)
  , ("society allocation preserves capacity and caller order independence", allocationLaws)
  ]

type Graph = Relations Int String String Int String String

givenGraph :: Either (RelationError Int) Graph
givenGraph = do
  beginning <- recordChanges 2
    (SetTie "ada" "ren" 4 "gift" :|
      [SetTie "ren" "ada" 1 "introduced", SetMembership "crew" "ada" "guest" "invited"])
    emptyRelations
  sameTime <- recordChanges 2
    (SetMembership "crew" "ada" "pilot" "nominated" :| [SetTie "ada" "ren" 3 "debate"])
    beginning
  later <- recordChanges 5
    (ObserveTie "ada" "ren" "ferried" :| [SetMembership "crew" "ren" "guide" "accepted"])
    sameTime
  recordChanges 7 (ClearMembership "crew" "ada" "moved" :| [ClearTie "ada" "ren" "estranged"]) later

directedHistory :: Bool
directedHistory = checked $ do
  graph <- givenGraph
  pure (directedTie "ada" "ren" (relationsAt 1 graph) == Nothing
    && directedTie "ada" "ren" (relationsAt 2 graph) == Just 3
    && directedTie "ada" "ren" (relationsAt 6 graph) == Just 3
    && Map.null (outgoingTies "ada" (currentRelations graph))
    && directedTie "ren" "ada" (currentRelations graph) == Just 1)

membershipHistory :: Bool
membershipHistory = checked $ do
  graph <- givenGraph
  pure (roleOf "crew" "ada" (relationsAt 2 graph) == Just "pilot"
    && membersOf "crew" (relationsAt 5 graph) == Map.fromList [("ada", "pilot"), ("ren", "guide")]
    && membersOf "crew" (currentRelations graph) == Map.singleton "ren" "guide"
    && map fst (relationHistory graph) == [2, 2, 2, 2, 2, 5, 5, 7, 7]
    && take 5 (map snd (relationHistory graph)) ==
      [ SetTie "ada" "ren" 4 "gift"
      , SetTie "ren" "ada" 1 "introduced"
      , SetMembership "crew" "ada" "guest" "invited"
      , SetMembership "crew" "ada" "pilot" "nominated"
      , SetTie "ada" "ren" 3 "debate"
      ]
    && (5, ObserveTie "ada" "ren" "ferried") `elem` relationHistory graph)

replayHistory :: Bool
replayHistory = checked $ do
  graph <- givenGraph
  replayed <- foldM (\world (time, change) -> recordChanges time (change :| []) world)
    emptyRelations (relationHistory graph)
  pure (replayed == graph
    && recordChanges 6 (ClearTie "ren" "ada" "mistake" :| []) graph == Left (BackdatedChange 6 7))

type TestLedger = Ledger String String String
type TradeFailure = ExchangeError String String String
type Trade = NonEmpty (Transfer String String String)

givenLedger :: Either TradeFailure TestLedger
givenLedger = registerItem "key" "ben"
  (creditGoods "ada" "coin" 4 (creditGoods "ben" "grain" 3 emptyLedger))

barter :: Trade
barter = Transfer "ada" "ben" (Goods "coin" 2) :|
  [Transfer "ben" "cara" (Goods "grain" 1), Transfer "ben" "ada" (Item "key")]

barterConserves :: Bool
barterConserves = checked $ do
  opening <- givenLedger
  closing <- exchange barter opening
  let count good ledger = sum [quantityOf who good ledger | who <- ["ada", "ben", "cara"]]
  pure (all (\good -> count good opening == count good closing) ["coin", "grain"]
    && quantityOf "ada" "coin" closing == 2
    && quantityOf "ben" "coin" closing == 2
    && quantityOf "cara" "grain" closing == 1
    && ownerOf "key" closing == Just "ada"
    && ownerOf "key" opening == Just "ben")

barterPermutations :: Bool
barterPermutations = checked $ do
  opening <- givenLedger
  closing <- exchange barter opening
  let validOrder order = case NonEmpty.nonEmpty order of
        Nothing -> False
        Just reordered -> exchange reordered opening == Right closing
  pure (all validOrder (permutations (NonEmpty.toList barter)))

rejectsOverspending :: Bool
rejectsOverspending = checked $ do
  opening <- givenLedger
  let overdrawn = Transfer "ada" "ben" (Goods "coin" 2) :| [Transfer "ada" "cara" (Goods "coin" 3)]
  pure (exchange overdrawn opening == Left (InsufficientGoods "ada" "coin" 3 2)
    && quantityOf "ada" "coin" opening == 4
    && quantityOf "ben" "coin" opening == 0)

rejectsCirculatingCredit :: Bool
rejectsCirculatingCredit = checked $ do
  opening <- givenLedger
  let spend = Transfer "ada" "ben" (Goods "coin" 2) :| [Transfer "ben" "cara" (Goods "coin" 1)]
  pure (exchange spend opening == Left (InsufficientGoods "ben" "coin" 1 0))

rejectsOwnershipErrors :: Bool
rejectsOwnershipErrors = checked $ do
  opening <- givenLedger
  let repeated = Transfer "ben" "ada" (Item "key") :| [Transfer "ada" "cara" (Item "key")]
      wrong = Transfer "ada" "cara" (Item "key") :| []
      absent = Transfer "ada" "cara" (Item "hat") :| []
  pure (exchange repeated opening == Left (RepeatedItem "key")
    && exchange wrong opening == Left (WrongItemOwner "key" "ada" "ben")
    && exchange absent opening == Left (UnknownItem "hat")
    && registerItem "key" "ada" opening == Left (ItemAlreadyRegistered "key" "ben"))

validatesExchange :: Bool
validatesExchange = checked $ do
  opening <- givenLedger
  spent <- consumeGoods "ada" "coin" 4 opening
  pure (Map.null (stockOf "ada" spent)
    && creditGoods "cara" "grain" 0 spent == spent
    && consumeGoods "cara" "grain" 0 spent == Right spent
    && exchange (Transfer "ada" "ben" (Goods "coin" 0) :| []) opening == Left (ZeroGoodsQuantity "ada" "coin")
    && exchange (Transfer "ada" "ada" (Goods "coin" 1) :| []) opening == Left (SameOwner "ada"))

type Book = Promises Int String String String String
type PromiseFailure = PromiseError Int String String String String

givenBook :: Either PromiseFailure Book
givenBook = makePromise 2 "cargo" (Promise "ben" "ada" 4 (Goods "flour" 2 :| [])) emptyPromises

fulfillsOnDeadline :: Bool
fulfillsOnDeadline = checked $ do
  book <- givenBook
  (expired, advanced) <- expirePromises 4 book
  let unfunded = emptyLedger :: TestLedger
      funded = creditGoods "ben" "flour" 2 unfunded
  (delivered, finished) <- fulfillPromise 4 "cargo" funded advanced
  pure (null expired
    && fulfillPromise 3 "cargo" unfunded book == Left (DeliveryRejected (InsufficientGoods "ben" "flour" 2 0))
    && promiseStatusOf "cargo" book == Just Pending
    && promiseStatusOf "cargo" finished == Just (Fulfilled 4)
    && fulfillPromise 4 "cargo" delivered finished == Left (PromiseClosed "cargo" (Fulfilled 4))
    && quantityOf "ada" "flour" delivered == 2
    && Map.null (stockOf "ben" delivered))

expiresPromise :: Bool
expiresPromise = checked $ do
  book <- givenBook
  (broken, advanced) <- expirePromises 5 book
  (again, _) <- expirePromises 5 advanced
  let funded = creditGoods "ben" "flour" 2 (emptyLedger :: TestLedger)
  pure (fulfillPromise 5 "cargo" funded book == Left (PromiseOverdue "cargo" 4)
    && broken == ["cargo"] && null again
    && promiseStatusOf "cargo" advanced == Just (Broken 5 DeadlineMissed)
    && fulfillPromise 5 "cargo" funded advanced == Left (PromiseClosed "cargo" (Broken 5 DeadlineMissed)))

expiresInDeadlineOrder :: Bool
expiresInDeadlineOrder = checked $ do
  start <- givenBook
  early <- makePromise 2 "sails" (Promise "ada" "ben" 3 (Item "sail" :| [])) start
  both <- makePromise 2 "boards" (Promise "ada" "ben" 4 (Goods "wood" 1 :| [])) early
  extra <- makePromise 2 "anchors" (Promise "ada" "ben" 4 (Item "anchor" :| [])) both
  renounced <- breakPromise 4 "boards" extra
  (expired, closed) <- expirePromises 5 renounced
  pure (expired == ["sails", "anchors", "cargo"]
    && promiseStatusOf "boards" closed == Just (Broken 4 Renounced)
    && promiseStatusOf "sails" closed == Just (Broken 5 DeadlineMissed))

validatesPromises :: Bool
validatesPromises = checked $ do
  book <- givenBook
  (_, advanced) <- expirePromises 6 book
  let terms due amount = Promise "ada" "ben" due (Goods "wood" amount :| [])
  pure (makePromise 2 "cargo" (terms 4 1) book == Left (PromiseAlreadyExists "cargo")
    && makePromise 6 "cargo" (terms 6 1) advanced == Left (PromiseAlreadyExists "cargo")
    && makePromise 3 "late" (terms 2 1) book == Left (DeadlineBeforeIssue 3 2)
    && makePromise 3 "zero" (terms 4 0) book == Left (InvalidPromiseTerms (ZeroGoodsQuantity "ada" "wood"))
    && breakPromise 5 "cargo" advanced == Left (PastPromiseAction 5 6)
    && breakPromise 6 "absent" advanced == Left (UnknownPromise "absent"))

promiseStatusOf :: String -> Book -> Maybe (PromiseStatus Int)
promiseStatusOf key = fmap promiseStatus . lookupPromise key

rotatesSeat :: Bool
rotatesSeat = checked $ do
  let seats = Map.singleton "seat" 1
      claims = [Claim who seats | who <- ["ren", "ada", "sora"]]
  (firstRound, afterFirst) <- allocate seats claims emptyQueue
  (secondRound, afterSecond) <- allocate seats claims afterFirst
  (thirdRound, afterThird) <- allocate seats claims afterSecond
  (fourthRound, _) <- allocate seats claims afterThird
  pure (map grantedIDs [firstRound, secondRound, thirdRound, fourthRound] == [["ada"], ["ren"], ["sora"], ["ada"]]
    && waitedRounds "ada" afterFirst == 0
    && waitedRounds "sora" afterSecond == 2)

bundleAtomicity :: Bool
bundleAtomicity = checked $ do
  let capacity = Map.fromList [("seat", 1), ("clasp", 1)]
      large = Claim "family" (Map.fromList [("seat", 2), ("clasp", 1)])
      small = Claim "guide" capacity
  (firstRound, waiting) <- allocate capacity [large, small] emptyQueue
  (nextRound, _) <- allocate (Map.insert "seat" 2 capacity) [small, large] waiting
  pure (grantedIDs firstRound == ["guide"]
    && grantedIDs nextRound == ["family"]
    && remainingCapacity firstRound == Map.fromList [("seat", 0), ("clasp", 0)])

resetsAbsent :: Bool
resetsAbsent = checked $ do
  let seats = Map.singleton "seat" 1
      ada = Claim "ada" seats
      ren = Claim "ren" seats
  (_, waiting) <- allocate seats [ada, ren] emptyQueue
  (_, next) <- allocate seats [ada] waiting
  (result, _) <- allocate seats [ada, ren] next
  pure (waitedRounds "ren" waiting == 1 && waitedRounds "ren" next == 0 && grantedIDs result == ["ada"])

validatesClaims :: Bool
validatesClaims =
  let capacity = Map.singleton "seat" 1
      request = Claim "ren" capacity
   in allocate capacity [request, request] emptyQueue == Left (DuplicateClaim "ren")
        && allocate capacity [Claim "ren" Map.empty] emptyQueue == Left (EmptyClaim "ren")
        && allocate capacity [Claim "ren" (Map.singleton "seat" 0)] emptyQueue == Left (ZeroClaimQuantity "ren" "seat")

allocationLaws :: Bool
allocationLaws = and
  [ checked $ do
      (result, next) <- allocate capacity claims emptyQueue
      let takeUp = Map.unionsWith (+) (map claimNeeds (allocationGranted result))
          restored = Map.unionWith (+) takeUp (remainingCapacity result)
          participants = grantedIDs result <> map claimant (allocationWaiting result)
      pure (restored == capacity && sort participants == ["a", "b", "c"]
        && allocate capacity (reverse claims) emptyQueue == Right (result, next))
  | seats <- [0 .. 2]
  , clasps <- [0 .. 2]
  , asked <- [1 .. 3]
  , let capacity = Map.fromList [("seat", seats), ("clasp", clasps)]
        claims = [ Claim "a" (Map.fromList [("seat", asked), ("clasp", 1)])
                 , Claim "b" (Map.singleton "seat" 1)
                 , Claim "c" (Map.singleton "clasp" 1)
                 ]
  ]

grantedIDs :: Allocation claimant resource -> [claimant]
grantedIDs = map claimant . allocationGranted

checked :: Either failure Bool -> Bool
checked = either (const False) id
