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

An embedded store has three groups of columns, in this order:

1. the seven column families of the service (`kv`, `csmt`, `config`,
   `journal`, `metrics`, `rollbacks`, `assets`), wrapped as `InUtxo`;
2. your columns, wrapped as `InCaller`;
3. one rollback column, `EmbeddedRollbacks`, whose record holds the inverses
   of both.

```haskell
data EmbeddedColumns ext inv slot hash key value x
    = InUtxo   (Columns slot hash key value x)
    | InCaller (ext x)
    | EmbeddedRollbacks   -- inverses of the trees and of your columns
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
names that follow the service's seven (yours, then `embedded-rollbacks`) and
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
    R->>S: commit: one batch
```

The block you pass is an `EmbeddedBlock`: the slot, the UTxO operations
(`Insert` and `Delete` of output references), and your payload. An exception
anywhere in the transaction (in the UTxO part, in your backend, in the
rollback record) leaves the store as it was before the block.

The UTxO part runs first and yours second; the inverses are undone in the
opposite order.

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
`rollbackTo EmbeddedRollbacks`, run in the writer's transaction. It reads the
stored records after the target, applies the inverses of your columns and of
the UTxO part in one transaction, and deletes the records. After it, your
column, the UTxO set, the address root and the asset root are those of the
target block. Use it instead of calling the Runner's `rollbackTo` on an
embedded store; the reason is the last point below.

Postcondition of `storeRollbackTo`:

- `RollbackSucceeded n`: the state is that of the target block, as in the
  paragraph above.
- `RollbackImpossible` (the target has no stored record: it is older than
  the retained window, or was restored rather than followed): the state is
  unchanged and the caller has to rebuild the store.
- A record that cannot be decoded, between the target and the tip or the
  target's own: the rollback fails with `UnreadableRollbackRecord` and
  nothing of it is written. The column library reports an entry it cannot
  decode as the end of the column, and the chain follower's rollback stops at
  the end of the column and reports success, so without a check the
  rollback would report success with part of the blocks undone.
  `storeRollbackTo` therefore walks the raw records the rollback will read
  before it reads any through a cursor, and raises the failure when one
  cannot be decoded, still inside the transaction. The check has its own
  iterator, which is released whatever happens, so refusing a rollback any
  number of times leaves no native iterator behind. A record before the
  target is not read and cannot fail the rollback.
- The codecs of the embedded rollback column also never report absence for
  a present entry, so the Runner's own `rollbackTo` cannot report success
  through an unreadable record either: it fails with the same exception.
  It does so while the column library's cursor is running, and that cursor
  releases its iterator only when its program returns, so each such failure
  leaks one native iterator. That is why `storeRollbackTo` is the call to
  use.

A store written by an earlier revision of this surface, before the rollback
record was made complete or rejected, holds records in the earlier encoding.
Those records are not read as records: the store is refused when a rollback
needs them, and has to be recreated.

```mermaid
sequenceDiagram
    participant R as storeRollbackTo
    participant S as Store (one write batch)
    R->>S: records after the target, newest first
    loop each rolled back block
        R->>S: undo your columns
        R->>S: undo UTxO set and both trees
        R->>S: delete the record
    end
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

`embeddedTip` is the point of the last block the snapshot holds. In a store that has not yet
left restoration the address tree has no root, so an address query has no
proof to check until the first block is followed; see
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
| follow | `processBlock` with `embeddedBackend` | one transaction per block |
| roll back | `storeRollbackTo` | one transaction; refuses unreadable records |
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
