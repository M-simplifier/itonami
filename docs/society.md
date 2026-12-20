# A market with relationships, ownership, and promises

At the wharf in [`examples/Market.hs`](../examples/Market.hs), Mira pays for a lantern and two tins of tea. Ren owes her delivery by dusk. His morning barter leaves him with only one tin. Meanwhile, both friends want the last sheltered seat on the ferry. On the next departure, the passenger who waited gets first consideration.

Run the example from the project root.

```sh
runghc -XGHC2021 -isrc examples/Market.hs
```

`Itonami.Society` provides a single import for the example. The four modules each have their own import. Use any ordered key types for residents, groups, items, promises, and resources. A resident can be a character ID, an institution, or a key already in your simulation state.

## Remember who trusts whom

`Itonami.Society.Relations` records directed ties, group memberships, and the evidence for each change. Mira's regard for Ren and Ren's regard for Mira are two edges. You supply their value types and the evidence the world records. A tie can carry several aspects of the relationship in one record.

```haskell
import Data.List.NonEmpty (NonEmpty (..))
import Itonami.Society.Relations

type Wharf = Relations Int String String String String String

wharf :: Either (RelationError Int) Wharf
wharf = do
  dawn <- recordChanges 1
    (SetTie "Mira" "Ren" "trusting" "helped at dawn" :|
      [ SetTie "Ren" "Mira" "cautious" "new customer"
      , SetMembership "wharf guild" "Ren" "tea seller" "opened stall"
      ]) emptyRelations
  recordChanges 4
    (SetTie "Mira" "Ren" "disappointed" "missed delivery" :| []) dawn
```

For a successful `wharf`, `directedTie "Mira" "Ren" (relationsAt 2 graph)` gives `Just "trusting"`. The same query on `currentRelations graph` gives `Just "disappointed"`. `membersOf "wharf guild"` reads the guild's roster from either snapshot. Use `ObserveTie` to attach evidence to an encounter. `ClearTie` and `ClearMembership` end a tie or membership and record why.

Write changes at nondecreasing times. Same-tick changes follow submission order, and a snapshot at that tick includes the entire sequence so far. `relationHistory` yields `(time, change)` pairs with the original evidence in replay order. Each recorded tick retains a snapshot that shares structure with its neighbors.

## Trade only what residents have

`Itonami.Society.Exchange` tracks fungible `Goods` and unique `Item`s. `creditGoods` and `consumeGoods` account for production and consumption. `registerItem` introduces an identified object with its first owner, and `ownerOf` reads its current owner.

Each exchange takes a non-empty list of transfers. For example, `exchange (Transfer "Mira" "Ren" (Goods "coin" 2) :| [Transfer "Ren" "Mira" (Item "lantern")]) ledger` buys a specific lantern for two coins. Further transfer legs can involve other parties and goods. Successful trades conserve each good's total and transfer each unique item to a single owner. Goods quantities use `Natural`, with positive quantities required for transfers.

The supplied transfers are validated as a batch. Each sender's combined debits must fit their opening stocks, and every unique item must belong to its sender at the start. The receiver can spend the proceeds in a subsequent trade. `Right` carries the committed ledger and `Left` carries a typed reason such as `InsufficientGoods` or `WrongItemOwner`.

## Follow through on a delivery

`Itonami.Society.Promises` records who owes a bundle of parcels to whom, and by which tick. At issue time the parties, parcels, and deadline are checked. With a future delivery, Ren can acquire the promised tea between making the promise and delivering it.

```haskell
import Data.List.NonEmpty (NonEmpty (..))
import Itonami.Society

type WharfPromises = Promises Int String String String String

order :: Either (PromiseError Int String String String String) WharfPromises
order = makePromise 1 "Mira's order"
  (Promise "Ren" "Mira" 3 (Item "lantern" :| [Goods "tea" 2])) emptyPromises
```

Call `fulfillPromise 3 "Mira's order" ledger book` to deliver on the deadline. Success returns the updated ledger and book, where the record's status is `Fulfilled 3`. A `DeliveryRejected` permits retrying while the promise is due. Call `expirePromises` when your world clock advances to record newly missed deadlines. At tick 4 it returns the IDs of pending promises due through tick 3 and the updated book. Each expiry is reported once, ordered by deadline then ID. `breakPromise` records an explicit renunciation while the obligation is due.

The game's policy can respond to a breach by updating the directed graph, refunding an advance, or triggering dialogue. The market example records the breach as evidence on Mira's tie to Ren. Ren's view of Mira and the bookkeeping of the advance are available to other scenes through the graph and ledger.

## Assign the last seat

`Itonami.Society.Allocation` distributes a finite map of resources among eligible claimants. A claimant is a resident or a whole party with a bundle of requirements. A ferry party could claim two seats and a bike slot with one `Claim`. It gets the full bundle if the resources fit when considered.

```haskell
import qualified Data.Map.Strict as Map
import Itonami.Society.Allocation

lastSeats :: Either (AllocationError String String) ([String], [String])
lastSeats = do
  let capacity = Map.singleton "sheltered seat" 1
      claims = [Claim "Ren" capacity, Claim "Mira" capacity]
  (first, waiting) <- allocate capacity claims emptyQueue
  (second, _) <- allocate capacity claims waiting
  pure (map claimant (allocationGranted first), map claimant (allocationGranted second))
```

`lastSeats` returns `Right (["Mira"], ["Ren"])`. Keep the returned `FairQueue` for the next round of the same contest. A claimant's consecutive unsuccessful submissions determine priority, with ascending key order for equal waits. Service or absence resets that claimant's wait. A failed bundle takes zero resources, so a later feasible bundle can still be served. The result includes granted claims, waiting claims, and the capacity available for the rest of that round. The world records the grants and supplies the opening capacity for each new round.
