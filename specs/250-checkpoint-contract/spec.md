# Checkpoint contract

As a reader, I select an advertised checkpoint and receive the exact output bytes and an inclusion proof checked against that checkpoint's root. If the point is unavailable, retired or on an abandoned branch, I receive a refusal for that point. A query never switches to the tip to manufacture success.

This draft fixes the already authorized constraints and exposes remaining choices. It changes no existing endpoint or storage schema. The machine-readable [acceptance cases](acceptance.json) describe future evidence, not completed tests.

## Follower and reader authority

```mermaid
flowchart TD
    F[Chain follower] -->|publishes| C[Catalogue and retained state]
    Q[Reader request] -->|selects point| C
    C -->|captures one view| V[Data and proof capability]
    V -->|answers| A[Exact-point result]
```

The follower alone creates, advances, replaces and retires logical checkpoints. The catalogue identifies retained state in the stable base and window changes; the reader selects an existing view and receives data and proof through one capability. Retention bookkeeping can keep backing bytes for a bounded read; it cannot extend logical availability, move the base, resurrect a point, create a missing view or roll the follower backward. Published views must be coherent while the follower advances. The immutable stable base plus changes in the window is the architectural starting point; indexed patches, persistent nodes and storage snapshots remain candidates for measurement.

## One identity and one state

Every successful answer binds network, slot, block hash, commitment scheme and root. Output reference, exact output bytes and proof must belong to that same state. A same-slot replacement block has a different identity. Network is part of the point; it is not inferred from a response's slot or hash. A scheme identifier includes its version and commitment/key/value encoding, rather than naming only the hash algorithm.

The existing address-prefixed commitment remains the compatibility baseline. Its versioned identifier has not been approved. [The current source](https://github.com/lambdasistemi/cardano-utxo-csmt/blob/75f99e02c7ef53de6d0ceab3545e7432742c0de9/application/Cardano/UTxOCSMT/Application/Run/Config.hs) supplies hashing and codecs but no complete checkpoint identity envelope. This draft must not imply such an envelope exists.

Anchor roots and ledger data/proof views make different claims. Retaining a root does not retain the values or tree nodes needed to serve it. Verification uses a separately accepted catalogue/reference root, never whichever root the response supplies. This milestone does not add signing or make the ledger its own trust authority.

## Available points and boundary examples

Advertise only actual canonical points with complete, recoverable values and commitment material. Slot gaps are not checkpoints. Restoration progress and retained metadata do not establish a full readable window.

The window counts blocks. The oldest view is the stable point `k` blocks behind the tip, always served; the points between it and the tip are the cursor bands of [the decisions](#decisions-recorded-9-december-2026). Consensus `k` counts blocks, genesis `ceiling(3k/f)` counts slots, the current following transition compares slot distance with the parameter it receives, and read lifetime counts elapsed service time. None can substitute for another.

With synthetic `k = 2`, canonical blocks at slots 10, 30 and 100: the stable point is the block at slot 10 and the tip is at slot 100. Slots 11–29 and 31–99 are never advertised. A following block at slot 101 moves the stable point to slot 30. These are availability examples, not current engine behavior.

The pinned Runner's source behavior is more precise: restoration rows have no root metadata or inverses; transition clears those rows and commits the first following block as one rollback record. Subsequent following blocks accumulate to at most `k + 1` records. For the example above, transition at slot 100 initially has one following record, then 101 has two, then 130 has three; it cannot claim views at 10 or 30 merely because their slots are within a nominal interval. This is a source trace, not an executed restoration test.

## Publication, rollback and restart

Publishing a view must expose follower position, catalogue identity, values and commitment material from one recoverable state. A read concurrent with publication may see the old coherent state or the new coherent state; it must not combine generations. Crash recovery must reach a complete previous/new publication or refuse service until repaired. A storage batch boundary alone does not prove power-loss durability; WAL/sync configuration and transition replay must be bound by later receipts.

Rollback removes the suffix and its advertised identities. A replacement suffix cannot reuse an old hash identity for new state, even at equal slots. Existing proof bytes can remain historical evidence; they do not establish continued canonicality. A read whose point is no longer held when it completes is refused by name.

After a restart each cursor resumes on its own persisted point; a cursor whose point is on a branch the node no longer has is rolled back or its point is refused. No read is ever rebound to another point or to the tip.

## Selected experiment candidate: follower-held RocksDB snapshots

The candidate selected on 13 October 2026 for the first experiment keeps the existing mutable path-indexed tree and lets the follower hold RocksDB snapshots of the whole database at block boundaries. This is an experiment choice, not a production decision. Immutable or content-addressed node storage, application-level node reference counting and a new node collector are out of scope; a failed experiment yields findings or NO-GO, not a switch of design.

```mermaid
flowchart TD
    F[Follower commits block N] -->|after commit| S[Capture snapshot for N]
    S -->|catalogue entry| C[Point, hash, root of N]
    F -->|block N + window| R[Release snapshot for N]
    Q[Reader] -->|selects point| C
    C -->|reads through| S
```

The follower captures a snapshot only after a block's transaction has committed, so the snapshot holds the values, the tree and the rollback records of that block and nothing else. The follower alone captures and releases; a query never captures a missing snapshot, never extends one and never moves the follower.

**Snapshot count is not rollback depth.** Rollback depth is the block-count `k` that bounds following rollback records. The points held are decided separately: exponential depth bands with one cursor each, plus the stable point (see [the decisions](#decisions-recorded-9-december-2026)). The evenly spaced 1, 2 and 10 profiles of the October experiment are superseded.

**Snapshots do not survive a restart.** A RocksDB snapshot lives in process memory. After a crash or restart the durable state is the current database: tip values, tip tree, the following rollback records and the restoration markers. No earlier view exists until it is rebuilt.

**Cursors are persisted.** The decisions above require each cursor to resume on its own point after a restart, so a held point must be recoverable from disk, not only from process memory. The forward operations of the last `k` blocks that cursors replay when they jump are kept by the provider as well; how cursors and that history are stored is an implementation choice measured on a separate machine.

**Recovery by rollback and replay (October direction, kept as one option).** The direction was: recover durable state; refuse every point that has not been rebuilt; persist a fixed recovery intent (origin tip, target boundary, phase, progress) before moving anything; roll back through the retained window with the regular follower rollback; replay forward from the node, capturing snapshots at the same spacing; publish views only from that fixed boundary. A second crash during recovery must resume from the persisted intent: it must neither rewind another full window nor claim snapshots that the first crash destroyed. Every required view is rebuilt from the same fixed boundary, or recovery refuses explicitly.

**What normal rollback restores, by source.** In following mode each block stores its inverse operations; applying them goes through the full tree insert and delete operations, which update the values, the address tree and the asset tree together ([Backend.hs](https://github.com/lambdasistemi/cardano-utxo-csmt/blob/75f99e02c7ef53de6d0ceab3545e7432742c0de9/lib/Cardano/UTxOCSMT/Application/Database/Backend.hs), `applyInverse`). Restoration-phase blocks store no inverses, and the transition keeps one following record. So a full-window rollback is only possible once `k` following blocks have been committed since the transition; before that, views older than the first following block cannot be rebuilt. This is a source observation, not an executed rollback; the experiment must confirm that rollback restores the tree as well as the values and that the retained history covers recovery until it finishes.

**What the experiment reports as properties.** The cost of keeping each cursor band (on-disk bytes of tree, payloads, rollback records, logs and temporary files, separated), the cost of keeping the forward history of the last `k` blocks and of a cursor jump replaying it, and restart time to the first served point and to all bands. Measured on a separate machine. Passing recovery by reopening the latest database alone is not recovery.

## Successful absence and refusals

| Observation | Required meaning | Open detail |
| --- | --- | --- |
| Available view, output present | Exact bytes and same-view inclusion proof, with full identity | Encoding of the named, versioned address-prefixed scheme |
| Available view, output absent | Named missing-output result at the requested identity | Not proof of absence without a separately checked exclusion witness |
| Missing/pruned point | Named unavailable-checkpoint refusal at the requested point | Wire encoding belongs later |
| Restoring/incomplete view | Named refusal; progress is not a complete view | Boundary of first readable publication |
| Abandoned branch | Named refusal of a point not held; no replacement | A read finishing after the point left is refused |
| Point no longer held | Named refusal; the client retries at a point listed by the points-held query | None: there are no handles or sessions |
| Resource exhaustion | Named refusal without changing checkpoint availability or follower position | Approved resource caps |
| Corrupt catalogue/value/tree | Refuse evidence, never report valid absence or mixed success | Recovery/control instrumentation |
| Empty tree | Proof-bearing requests refused by name until a real root exists | None: no empty commitment is defined |

The pinned CSMT root returns `Nothing` when the root node is absent. No all-zero root or empty commitment is defined: proof-bearing requests are refused by name until a real root exists. These engine categories are descriptive outcomes, not new Lockness `Refusal` constructors.

## Decisions (recorded 9 December 2026)

The choices this contract left open were decided on 9 December 2026. They replace the earlier recommendations, the evenly spaced snapshot profile and the session-based reading of this contract.

| Choice | Decision |
| --- | --- |
| Oldest view | The stable point: the block `k` blocks behind the tip, which can no longer be rolled back. Its view always exists and is always served; it advances every block. |
| Which points are held | Independent persisted cursors in exponential depth bands (1–2, 2–4, 4–8, … up to `k`; about 12 on mainnet), one cursor per band, the tip included. A cursor stays on its point until the point ages out of its band, then jumps forward by the band width, so a point lives about as many blocks as its depth. A cursor jumps by replaying forward: the provider keeps the forward operations of the last `k` blocks; their storage form is an implementation choice. The number of cursors is the provider's choice. |
| Point lifetime reporting | A points-held query lists every point held with the time since its cursor last moved or jumped and its expected jump: exact in blocks (the depth at which it leaves its band), estimated in time. |
| Read at a point no longer held | Refused by name; the client retries at another point. A read that finishes after its point retired is refused the same way. |
| Sessions, handles, restart, retirement | There are no sessions. Every query names its chain point; only a provider that cannot name points answers at the tip instead. Every answer states the point it was bound to. The provider capability profile is its own query. The handle, restart and retirement items reduce to one rule: refuse a point not held. After a restart each cursor resumes on its own persisted point; a cursor on a branch the node no longer has is rolled back or its point is refused. |
| Empty tree | No empty-tree commitment is defined. Proof-bearing requests are refused by name until a real root exists. |
| Scheme identity | The existing address-prefixed commitment is named explicitly and versioned. No new scheme. |
| Experiment budget | The proposal in [experiment.json](experiment.json) is not approved for this host and was written for the superseded evenly spaced, session-based design. Large-state measurements wait for a separate machine; correctness work on small generated chains or a devnet proceeds. |

The current slot-distance transition is an investigation boundary, not an authorized change to consensus or follower behavior. There is no physical storage selection in this ticket. Removing sessions changes the Lockness seam (its format, its Lean model and its Haskell types); that change is made in Lockness, and dependent behavior here follows it.
