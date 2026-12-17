# Embedding the indexer

You run the indexer inside your own process and want one store that holds
the UTxO set, the address tree and the asset tree **and** columns of your
own, followed by one chain follower, with every block written in one
transaction and every rollback undoing all of it. This page is the contract
of that surface: which modules, which functions, what is atomic, what is
read from one snapshot, and what is not covered.

The package `examples/embed-smoke` is the executable form of this page. It
lives in this repository, depends only on the public libraries of
`cardano-utxo-csmt`, adds one column (transactions by identifier) and runs
in the hosted CI.

## The story

An indexer embedder keeps something next to the UTxO set: the transactions
of each block, say. The embedder wants three things.

1. One transaction per block. A block that reached the trees but not the
   embedder's column (or the reverse) must never be visible.
2. One rollback. Rolling back to a block restores the embedder's column, the
   UTxO set, the address root and the asset root to that block together.
3. One snapshot. An address query with its inclusion proof, an asset query
   and a lookup in the embedder's column are answered from the same state,
   and each answer says which chain point that state is.

## The pieces

| Module | Library | What it gives you |
|--------|---------|-------------------|
| `Cardano.UTxOCSMT.Application.Database.Embed` | `library` | the column type of an embedded store, the backend that writes the trees and your column in one transaction, the store lifecycle, the tip read |
| `Cardano.UTxOCSMT.Application.Database.Embed.Pair` | `library` | `pairInit`: run two chain-follower backends over one block stream. Generic; see [Upstream candidates](#upstream-candidates) |
| `Cardano.UTxOCSMT.Application.Database.Backend` | `library` | `createBackend`, the service's own backend, which the embedded one is built from |
| `Cardano.UTxOCSMT.Application.Database.AssetQuery` | `library` | `queryAssetHolders`, `verifyAssetAnswer` (see [Asset index](asset-index.md)) |
| `Cardano.UTxOCSMT.Application.Database.Implementation.Transaction` | `library` | `queryByAddress`, `queryMerkleRoot` |
| `Cardano.UTxOCSMT.Application.Run.Config` | `application` | `withRocksDBFamilies`, and the production values `prisms`, `context`, `assetTreeOps`, `slotHash` |

Your own code needs `ChainFollower.Runner` from `chain-follower` to feed
blocks, and `Database.KV.Transaction` from `rocksdb-kv-transactions` for
`mapColumns`.

## Columns and the transaction

An embedded store has four groups of columns, in this order:

1. the seven column families of the service (`kv`, `csmt`, `config`,
   `journal`, `metrics`, `rollbacks`, `assets`), wrapped as `InUtxo`;
2. your columns, wrapped as `InCaller`;
3. one rollback column, `EmbeddedRollbacks`, whose record holds the inverses
   of both;
4. one head column, `EmbeddedHead`, holding the point of the newest record.

The inverse of one followed block is an `EmbeddedInverse`: the hash of the
block's parent (`inverseParent`), the operations that undo the UTxO set and
both trees (`inverseUtxo`) and your inverse (`inverseCaller`).

```haskell
data EmbeddedColumns ext inv slot hash key value x
    = InUtxo   (Columns slot hash key value x)
    | InCaller (ext x)
    | EmbeddedRollbacks   -- inverses of the trees and of your columns
    | EmbeddedHead        -- the point of the newest record
```

`ext` is your own column type, with `GEq` and `GCompare` instances, exactly
as for any `rocksdb-kv-transactions` column type. `inv` is the type of the
inverse of one of your blocks. Nothing in your column type or your backend
knows about the trees: you write a `Backend.Init` over `Transaction m cf ext
op`, and the surface lifts it with `mapColumns InCaller`.

The service's own `rollbacks` column family stays in the layout (it is the
first group, unchanged) and is not written by an embedded store; its
records live in the embedded rollback column.

### Opening the database

Column families are paired with columns by position, so the database must be
opened with the families in column order. `embeddedFamilies` returns the
names that follow the service's seven (yours, then `embedded-rollbacks` and
`embedded-head`) and
`withRocksDBFamilies` opens the database with them:

```haskell
withRocksDBFamilies path (embeddedFamilies ["transactions"]) $ \db ->
    openEmbeddedStore trace config db
```

## One block, one transaction

`embeddedBackend` takes the service backend's parts (the KVOnly operations
that `openEmbeddedStore` hands you, the asset tree operations, the slot to
hash function) and your backend, and returns one `Backend.Init` over
`EmbeddedColumns`. Block application is the chain follower's `processBlock`
with `EmbeddedRollbacks` as the rollback column: the Runner runs the backend
and stores the rollback record in the transaction it was given, so
everything a block writes commits in one RocksDB write batch.

```mermaid
sequenceDiagram
    participant R as Runner (processBlock)
    participant B as embeddedBackend
    participant U as UTxO part (createBackend)
    participant C as Your backend
    participant S as Store (one write batch)
    R->>B: follow block
    B->>U: UTxO operations of the block
    U->>S: UTxO column, address tree, asset tree (buffered)
    B->>C: your payload of the block
    C->>S: your columns (buffered)
    B-->>R: inverses of both, merkle root
    R->>S: rollback record (buffered)
    B->>S: head: the block's point (buffered)
    R->>S: commit: one batch
```

The block you pass is an `EmbeddedBlock`:

- `embeddedSlot`: the block's point, the same one you give `processBlock`;
- `embeddedParent`: the hash of the block before it, **as the block's header
  names it**. Take it from the block, never from the store. For a block with
  none before it, use the no-hash value of your `EmbeddedConfig`;
- `embeddedOperations`: the UTxO operations (`Insert` and `Delete` of output
  references);
- `embeddedPayload`: what your backend receives.

An exception anywhere in the transaction (in the UTxO part, in your backend,
in the rollback record) leaves the store as it was before the block.

The UTxO part runs first and yours second; the inverses are undone in the
opposite order.

Before a followed block is applied, the store checks that the newest rollback
record is the one the head names, and refuses the block with `HeadMismatch`
when it is not. So a block is never recorded on top of a lost record.
`processBlock` gives every block its own transaction; a second block in the
same transaction is refused the same way.

### Restoring and following

The Runner starts in restoration, where blocks are written fast with no
inverses and no rollback support, and switches to following when told the
tip is within the stability window. The embedded backend pairs both phases:
`toFollowing` runs the transition of the UTxO part (the journal replay) and
then yours. Your backend decides what it writes while restoring.

Blocks restored before the transition store no inverse and no root
metadata: their rollback record is a bare checkpoint, and they cannot be
rolled back. The address tree is not maintained while restoring; it is
built by the journal replay at the transition, so address roots and address
proofs exist only from the transition to following on. The boundary is the commit
of the transition: the Runner runs `toFollowing`, which replays the journal
and builds the address tree, before the transaction of the first followed
block, so if that first block fails the tree that the transition built can
already be committed and its root and proofs readable, with the previous
restoration checkpoint as the tip. (The asset tree is
written during restoration, but a store in restoration has no rollback and
no root metadata to check it against.)

## One rollback

`storeRollbackTo store following count target` is the chain follower's
`rollbackTo EmbeddedRollbacks`, run in the writer's transaction and preceded
by checks of what it will use. It then applies the inverses of your columns
and of the UTxO part in one transaction, deletes the records after the target
and moves the head to the target. After it, your column, the UTxO set, the
address root and the asset root are those of the target block. Use it instead
of calling the Runner's `rollbackTo` on an embedded store; the last point
below says why.

The checks, all made before anything is undone:

1. the newest record is the one the head names;
2. from the tip down to the target, each record decodes, and each record next
   below another is of the block that one names as its parent.

Postcondition of `storeRollbackTo`:

- `RollbackSucceeded n`: the state is that of the target block, as in the
  paragraph above.
- `RollbackImpossible` (the target has no stored record: it is older than
  the retained window, was restored rather than followed, or its own record
  is gone while every record after it is in place): the state is unchanged
  and the caller has to rebuild the store.
- The newest record is not the one the head names: the rollback fails with
  `HeadMismatch` and nothing of it is written. This is how a lost newest
  record shows: the records below it are a consistent chain, so without the
  head a rollback would keep the effects of the lost block.
- A record is missing between the target and the tip, or a record after the
  target holds nothing to undo its block with: the rollback fails with
  `MissingRollbackRecord` and nothing of it is written. The chain follower's
  rollback alone walks whatever records are there, so it would undo the
  blocks on both sides of the gap, report success and leave a state that
  matches no chain point. The same refusal answers a follower that skipped a
  block: the next block names a parent that has no record.
- A record that cannot be decoded, between the target and the tip or the
  target's own: the rollback fails with `UnreadableRollbackRecord` and
  nothing of it is written. The column library reports an entry it cannot
  decode as the end of the column, and the chain follower's rollback stops at
  the end of the column and reports success, so without a check the
  rollback would report success with part of the blocks undone. The check of
  `storeRollbackTo` reads the raw records before any is read through a
  cursor, and raises the failure still inside the transaction. It has its
  own iterator, which is released whatever happens, so refusing a rollback
  any number of times leaves no native iterator behind. A record before the
  target is not decoded and cannot fail the rollback.
- The Runner's own `rollbackTo` makes none of these checks except that it
  cannot report success through an unreadable record: the codecs of the
  embedded rollback column never report absence for a present entry, so it
  fails with the same exception, and leaks one native iterator each time,
  because it fails while the column library's cursor is running. It also
  leaves the head where it was, so after it every block and rollback is
  refused with `HeadMismatch`.

A store that refuses with `HeadMismatch`, `MissingRollbackRecord` or
`UnreadableRollbackRecord` has lost part of its history and has to be rebuilt.

Stores written by earlier revisions of this surface, before it was released,
have no head column and do not open: RocksDB refuses them with
`Column family not found: embedded-head`. They are not migrated and have to
be recreated.

```mermaid
sequenceDiagram
    participant R as storeRollbackTo
    participant S as Store (one write batch)
    R->>S: check: the newest record is the head's
    R->>S: check: each record decodes and its parent is next below
    R->>S: records after the target, newest first
    loop each rolled back block
        R->>S: undo your columns
        R->>S: undo UTxO set and both trees
        R->>S: delete the record
    end
    R->>S: head: the target (buffered)
    R->>S: commit: one batch
```

## One snapshot

`storeRead` runs a transaction against one RocksDB snapshot taken when it
starts, never waits for the writer, and discards any write. A block
committed while the transaction runs is invisible to it. The three reads of
the story go in one `storeRead`:

```haskell
storeRead store $ do
    tip     <- embeddedTip
    address <- mapColumns InUtxo (queryByAddress ...)
    asset   <- mapColumns InUtxo (queryAssetHolders ctx tip assetId)
    mine    <- mapColumns InCaller (query MyColumn key)
    pure (tip, address, asset, mine)
```

`embeddedTip` is the point of the last block the snapshot holds. In a new
store that has not made the transition to following, the address tree has no
root, so an address query has no proof to check. Roots and proofs exist from
the commit of the transition's journal replay on, which can be before any
followed block has committed; see
[Restoring and following](#restoring-and-following). Pass the tip to
the asset query: the query copies the point it is given into its answer and
never checks it (see [Asset index](asset-index.md)). Reads through separate
transactions are **not** one snapshot: the example test keeps a control that
shows them seeing a block committed in between.

### Checking a proof

A proof that only verifies against the root says that some leaf is in the
tree, not that it is the one you asked about. For an address answer check
three things for each output: the key the proof proves is the address key
followed by the output reference, the value it proves is the leaf value of
the output bytes you were given, and the root it computes is the root read
in the same snapshot. `verifyAddressEntry` in the example package does this
and the example test refuses proofs of another address, another output,
other bytes and another root. Asset answers are checked by
`verifyAssetAnswer`, which rebuilds every leaf from the holders.

`atStoreTip` of the asset query module reads the service's rollback column,
which an embedded store does not write; use `embeddedTip`.

## Without columns of your own

The surface works with no caller columns: use `NoColumns` as `ext`, `()` as
`inv`, `idleBackend` as your backend and `embeddedFamilies []` for the
database. The follower then keeps the address tree and the asset tree, with
the same one-transaction blocks, rollbacks and snapshot reads. The example
package builds both stores (`Embed.Smoke` and `Embed.Smoke.Plain`).

## Lifecycle

| Step | Function | Notes |
|------|----------|-------|
| open | `withRocksDBFamilies`, `openEmbeddedStore` | recovers an interrupted journal replay, takes the KVOnly operations, writes the sentinel rollback point of a new store |
| follow | `processBlock` with `embeddedBackend` | one transaction per block; refused when the newest record is not the head's |
| roll back | `storeRollbackTo` | one transaction; refuses a moved head and unreadable or missing records |
| read | `storeRead` | one snapshot per transaction |
| close | leave `withRocksDBFamilies` | the database handle is closed |
| reopen | `withRocksDBFamilies`, `openEmbeddedStore` | the state and the checkpoint are preserved; the sentinel is not rewritten |

`openEmbeddedStore` reports `EmbedEvent` values (recovery started and done,
journal replay chunks) to the tracer you give it.

### Reopening

A reopened store holds the state and the checkpoint it was closed with. The
embedder restarts its own follower from the stored tip (`embeddedTip`) as the
intersection with the chain, and must not apply again the last block that
is already committed: that block is in the store, in every column. If the node no longer accepts the stored tip as an intersection (the
chain forked while the embedder was offline), the embedder has to handle
that: the store does not, and a rollback to a point the store never followed
returns `RollbackImpossible`.

### Root metadata

The rollback record of each followed block carries the block hash and the
address root after the block, as in the service; restored blocks carry
none. `Store.queryHistory
EmbeddedRollbacks` returns them. The asset root is read from the asset tree
(`assetRootHash`) in the snapshot you query.

## What is not covered

Named limits of this slice, not guarantees:

- **Restoration does not check the head.** A block restored into a store that
  lost its newest record is accepted; the transition to following then
  discards the whole history, so no rollback can cross the loss.
- **`embeddedTip` reads the newest record, not the head.** After a lost newest
  record it reports an earlier point than the state holds; following and
  rolling back are refused.
- **Record contents are not authenticated.** The checks follow points and
  parent hashes: a readable record of the right block with other inverses in
  it is applied as it is.
- **An unreadable latest record leaks a native iterator.** Opening a store,
  reading its tip with `embeddedTip` and following a block all read the
  latest rollback record. When it cannot be decoded they fail, and each
  attempt leaves one RocksDB iterator and its read options unreleased:
  [issue #269](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/269).

- **Crash recovery of an embedded store** is not exercised beyond a fresh
  open and a reopen of a cleanly closed store. The recovery of an interrupted
  journal replay is wired through the same code as the service's, but no test
  interrupts one on an embedded store.
- **Families opened by hand** in another order than `embeddedFamilies` are
  not detected. The column families are paired with columns by position; an
  embedder who opens the database without `withRocksDBFamilies` and orders the
  families differently gets columns that read each other's bytes.
- `mapColumns` supports transactions built from the standard combinators and
  `liftIO`; a backend that lifts other effects of the transaction monad
  cannot be embedded.
- Block decoders, HTTP endpoints and a second follower are not part of the
  surface.

## Upstream candidates

`Embed.Pair` mentions no UTxO, tree or Cardano type: it pairs two
`Backend.Init` values over a shared transaction monad. It belongs next to
`liftInit` in `chain-follower`, and stays here until it is promoted. The
column embedding (`InUtxo`/`InCaller` with a composed rollback column) is
the same pattern that `cardano-mpfs-offchain` writes by hand and could become
a generic helper in `rocksdb-kv-transactions`.
