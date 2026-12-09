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

The numerical window unit is unresolved for the public catalogue. The recommended rule is the current tip plus up to `k` predecessor block points, including the oldest fence post when readable: at most `k + 1` views. Excluding the fence post is an alternative that needs a ruling. Consensus `k` counts blocks, genesis `ceiling(3k/f)` counts slots, the current following transition compares slot distance with the parameter it receives, and read lifetime counts elapsed service time. None can substitute for another.

With synthetic `k = 2`, canonical blocks at slots 10, 30 and 100 would give three possible views under the recommended inclusive rule. Slots 11–29 and 31–99 are never advertised. A following block at slot 101 retires the slot-10 view, retaining 30, 100 and 101. The alternative excludes the oldest view. These are **proposed availability examples**, not current engine behavior or an approved boundary.

The pinned Runner's source behavior is more precise: restoration rows have no root metadata or inverses; transition clears those rows and commits the first following block as one rollback record. Subsequent following blocks accumulate to at most `k + 1` records. For the example above, transition at slot 100 initially has one following record, then 101 has two, then 130 has three; it cannot claim views at 10 or 30 merely because their slots are within a nominal interval. This is a source trace, not an executed restoration test.

## Publication, rollback and restart

Publishing a view must expose follower position, catalogue identity, values and commitment material from one recoverable state. A read concurrent with publication may see the old coherent state or the new coherent state; it must not combine generations. Crash recovery must reach a complete previous/new publication or refuse service until repaired. A storage batch boundary alone does not prove power-loss durability; WAL/sync configuration and transition replay must be bound by later receipts.

Rollback removes the suffix and its advertised identities. A replacement suffix cannot reuse an old hash identity for new state, even at equal slots. Existing proof bytes can remain historical evidence; they do not establish continued canonicality. The exact point where an active read becomes expired or abandoned, and whether captured bytes may finish after retirement, require a ruling consistent with Lockness session semantics.

The recommended restart rule invalidates all process-local read handles. After recovery, a caller acquires a fresh view only when catalogue, tree, values and follower position agree. Persistent handles are an alternative needing an explicit generation/revalidation model. Neither behavior is approved in this draft, and no old handle may silently rebind to a replacement or the tip.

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

**Snapshot count is not rollback depth.** Rollback depth is the block-count `k` that bounds following rollback records. The number of held snapshots (1, 2 or 10 in the first comparison) is a separate profile: snapshots are spread over the same block-count window, and ten is an initial experiment profile, not a publication policy. Which points the public catalogue advertises, and whether the oldest fence post is one of them, stays the open window decision below.

**Snapshots do not survive a restart.** A RocksDB snapshot lives in process memory. After a crash or restart the durable state is the current database: tip values, tip tree, the following rollback records and the restoration markers. No earlier view exists until it is rebuilt.

**Recovery rebuilds views by normal rollback and replay.** The direction is: recover durable state; invalidate every process-local read handle; hide every view that has not been rebuilt; persist a fixed recovery intent (origin tip, target boundary, phase, progress) before moving anything; roll back through the retained window with the regular follower rollback; replay forward from the node, capturing snapshots at the same spacing; publish views only from that fixed boundary. A second crash during recovery must resume from the persisted intent: it must neither rewind another full window nor claim snapshots that the first crash destroyed. Every required view is rebuilt from the same fixed boundary, or recovery refuses explicitly.

**What normal rollback restores, by source.** In following mode each block stores its inverse operations; applying them goes through the full tree insert and delete operations, which update the values, the address tree and the asset tree together ([Backend.hs](https://github.com/lambdasistemi/cardano-utxo-csmt/blob/75f99e02c7ef53de6d0ceab3545e7432742c0de9/lib/Cardano/UTxOCSMT/Application/Database/Backend.hs), `applyInverse`). Restoration-phase blocks store no inverses, and the transition keeps one following record. So a full-window rollback is only possible once `k` following blocks have been committed since the transition; before that, views older than the first following block cannot be rebuilt. This is a source observation, not an executed rollback; the experiment must confirm that rollback restores the tree as well as the values and that the retained history covers recovery until it finishes.

**What the experiment reports as properties.** Snapshot non-persistence, the cost of a full-window rollback and replay, tip recovery time separately from complete catalogue availability, and the on-disk cost of held snapshots (the retained-points curve: 0, 1, 2 and 10 snapshots over the same window, with tree, payload, rollback-record, log and temporary bytes separated). Passing recovery by reopening the latest database alone is not recovery.

## Successful absence and refusals

| Observation | Required meaning | Open detail |
| --- | --- | --- |
| Available view, output present | Exact bytes and same-view inclusion proof, with full identity | Versioned scheme envelope |
| Available view, output absent | Named missing-output result at the requested identity | Not proof of absence without a separately checked exclusion witness |
| Missing/pruned point | Named unavailable-checkpoint refusal at the requested point | Wire encoding belongs later |
| Restoring/incomplete view | Named refusal; progress is not a complete view | Boundary of first readable publication |
| Abandoned branch | Unavailable point for a Lockness session; no replacement | In-flight success timing |
| Expired/closed handle | Unavailable point; no automatic reacquisition | Lease and cancellation bounds |
| Resource exhaustion | Named refusal without changing checkpoint availability or follower position | Approved resource caps |
| Corrupt catalogue/value/tree | Refuse evidence, never report valid absence or mixed success | Recovery/control instrumentation |
| Empty tree | Explicit handling of absent root and absent output | Compatible empty commitment versus proof-bearing acquisition refusal |

The pinned CSMT root returns `Nothing` when the root node is absent. No all-zero root or new empty commitment is invented here. The recommended first-scheme behavior refuses proof-bearing acquisition without a compatible root, while preserving an explicit reason. Lockness's `Root` is not optional, so adopting another empty representation requires an owning model/commitment decision first. These engine categories are descriptive outcomes, not new Lockness `Refusal` constructors.

## Decisions awaiting a ruling

| Choice | Recommendation | Alternative and consequence |
| --- | --- | --- |
| Oldest advertised block | Include readable tip plus `k` predecessors | Exclude fence post; fewer advertised views |
| Read finishes during retirement | Check logical availability at the successful completion point; refuse expired/abandoned | Return already captured bytes after retirement; must identify whether this is a storage read or a session read and align model |
| Restart handle | Invalidate process-local handles (the 13 October direction asks for this) | Persist with explicit generation and revalidation |
| Visibility during recovery | Hide every view until replay from the fixed boundary reaches the pre-crash tip, then publish the rebuilt catalogue at once | Publish each view as replay rebuilds it, oldest first; the tip appears last |
| Views older than the retained following history | Unavailable after a restart, refused by name; never claimed | Delay service until enough following history exists |
| Snapshot spacing for publication | Not decided by the experiment; 1, 2 and 10 are comparison profiles only | Fix a count or spacing now; it would be chosen before measurement |
| Empty commitment | Refuse proof-bearing acquisition when no compatible root exists | Define a versioned empty commitment with upstream compatibility evidence |
| Scheme identity | Name the existing versioned address commitment explicitly | A new scheme is a separate compatibility decision |
| Experiment budget | Approve or amend [the concrete proposal](experiment.json) before measurements | Choose a different target or workload before judging a candidate |

The current slot-distance transition is an investigation boundary, not an authorized change to consensus or follower behavior. There is no physical storage selection in this ticket. [Lockness session behavior](https://github.com/lambdasistemi/lockness/blob/e2a98fde5e843aaba66e205f04b2da1992a0a7b9/lean/Lockness/Session.lean) governs abandonment; conflicting choices require a Lockness-owned ruling/amendment before dependent behavior is accepted.
