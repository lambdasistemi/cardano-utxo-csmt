# Package ownership and adoption

As a maintainer, I want generic checkpoint work to land where another backend can reuse it, while CSMT keeps its concrete UTxO commitment and query behavior. As a consumer, I want one caller-owned follower and one composition boundary.

The selected existing homes are [chain-follower](https://github.com/lambdasistemi/chain-follower) for catalogue lifecycle tied to following, [kv-transactions](https://github.com/lambdasistemi/rocksdb-kv-transactions) for generic read capabilities and transaction composition, and [haskell-mts](https://github.com/lambdasistemi/haskell-mts) for authenticated tree and journal mechanics. No new generic engine package is justified by this inventory. Exact physical edits depend on feasibility; “selected home” does not mean its implementation is approved or complete.

```mermaid
flowchart TD
    C[CSMT consumer] -->|follower lifecycle| F[chain-follower]
    C -->|commitment backend| M[haskell-mts]
    F -->|transactions| T[kv-transactions]
    M -->|transactions| T
```

The generic components depend on the transaction interface. The persistent adapter follows that same direction:

```mermaid
flowchart TD
    C[CSMT consumer] -->|uses adapter| R[rocksdb-kv-transactions]
    R -->|implements database| T[kv-transactions]
    R -->|storage binding| H[rocksdb-haskell]
```

Arrows show selected production dependency directions; the RocksDB adapter implements the generic database interface. These diagrams are not a complete Cabal dependency graph. Generic upstream packages must not acquire production dependencies on CSMT, MPFS or Singular. The consumer's network, codecs and UTxO interpretation stay downstream. The concrete backend follows the established continuation/transaction composition seam; a query does not start another follower or open a privately committed store.

| Responsibility | Existing home and seam | Adoption record and entry condition |
| --- | --- | --- |
| Follower-owned catalogue, branch replacement and logical retirement | chain-follower `Runner`, `Backend`, `Rollbacks.Store` | [Follower mechanics adoption](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/254), after [GO](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/253) and rulings |
| Read capabilities, generic view/lifetime fence and shared transaction composition | kv-transactions `Database`, `Transaction`, `mapColumns`, `runSpeculation`; persistent adapter in rocksdb-kv-transactions | [Backend contract and reuse](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/254), [bounded reader/reclamation adoption](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/255), then [recovery adoption](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/256) |
| Authenticated node/value version lookup, patches and journal recovery | haskell-mts `CSMT.Interface`, `CSMT.MTS`, insertion/deletion/proof modules | Same generic adoption records; concrete version representation selected by measured experiment, not this map |
| FFI snapshot/batch option support, only if required | rocksdb-haskell existing storage binding | No assumed gap; adapter implementation first demonstrates a missing primitive before follow-up |
| UTxO decoding, address commitment, network/scheme envelope, checkpoint data/proof API | cardano-utxo-csmt `Database.Backend`, `Run.Config`, `Run.Query` | [UTxO integration](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/257), [read-and-verify consumer](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/258), [final lifecycle/resource evidence](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/259) |
| Session/ledger/context semantics and model changes | Lockness `Session`, `Ledger`, `Context` | [Rollback model](https://github.com/lambdasistemi/lockness/issues/10); [anchor/history windows](https://github.com/lambdasistemi/lockness/issues/41). Any distinct required amendment is filed in Lockness before dependent acceptance |

## Existing records and upstream follow-ups

[The follower guarantee audit](https://github.com/lambdasistemi/chain-follower/issues/29) completed on 31 July 2026 with [a published result](https://github.com/lambdasistemi/chain-follower/issues/29#issuecomment-5141031663) at the same follower pin `d592a50`: block application and its inverses commit in one transaction, rollback is exact-point, following retention is `k + 1` records, and a store younger than the fork depth fails closed on resume. Reuse that result as the follower guarantee record. It concerns rollback and resume of the current state; it does not establish checkpoint views, held snapshots or their recovery. Restoration follow-ups [checkpoint support](https://github.com/lambdasistemi/chain-follower/issues/20) and [transition testing](https://github.com/lambdasistemi/chain-follower/issues/22) are closed; reuse their source/tests when collecting executable evidence rather than filing duplicates.

The transaction package already has [snapshot-backed transactions and speculation](https://github.com/lambdasistemi/rocksdb-kv-transactions/issues/7) and [composable execution/batch primitives](https://github.com/lambdasistemi/rocksdb-kv-transactions/issues/17). Their corresponding functions are present at the pinned revision in the source inventory. Reuse those seams; their issue descriptions and source presence do not establish checkpoint-serving or recovery evidence.

Searches of the four generic/model repositories for checkpoint records were captured during preparation. No new implementation issue is needed to perform this source inventory. A narrowly scoped upstream implementation issue must be filed/reused for each actual change selected by the GO decision, linked into the adoption records above, with tested revisions rebound before integration. The missing upstream implementation links remain **pending feasibility/ruling**, not silently satisfied by consumer tickets or the guarantee audit. This keeps unmeasured representation work out of the contract ticket.

## Preserve the asset and HTTP promises

| Existing work | Preserved promise | Checkpoint boundary |
| --- | --- | --- |
| [Embeddable asset epic](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/240) | Asset discovery/proofs, coverage, shared follower and real MPFS composition | Generic checkpoint foundations precede this work; no asset index or consumer-composition acceptance is claimed here |
| [Composed current snapshot](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/244) | Addresses, assets, outputs and MPFS tracker reads from one caller-owned snapshot, separate root namespaces | Current shared snapshot and historical retained views are different scopes. Reuse capability/composition seams, preserve coverage and tracker obligations |
| [HTTP asset epic](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/246) | Additive transport, binary-safe queries, bounded batches, errors, compatibility and packaged clients | Still follows accepted internal asset library; checkpoint work does not add endpoints or resume this lane |

No issue body or milestone is rewritten by this reconciliation. Future history remains a current-branch append/truncate log read through the checkpoint slot, with full block hash selecting the branch. It does not become a multi-branch authenticated archive. Root signing, asset enumeration completeness and the full Lockness/Singular journey keep their existing owners.
