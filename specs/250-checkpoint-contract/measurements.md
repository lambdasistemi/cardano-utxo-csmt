# Measurement proposal

As a reviewer, I need costs fixed before seeing candidate performance. As an operator sharing this host with other work, I need to approve a target reservation instead of treating installed hardware as available budget.

[The experiment manifest](experiment.json) separates observed host facts, proposed bounds and the null approved envelope. Every number under `proposal` awaits approval. No measurements of an engine were run during this contract preparation. The proposal is an experiment budget, not a production service guarantee.

## Target and workload

The observed host has an AMD EPYC 7502P with 64 logical CPUs and about 252 GiB RAM. The `/code` filesystem sits on NVMe RAID1/LVM; roughly 300 GiB was free during census. Other workloads share the machine. CPU placement, isolation, available memory and disk must be refreshed and reserved before execution. No host cache is dropped to simulate a cold run.

The proposed budget uses eight logical CPUs, a 16 GiB process limit, a 1 GiB RocksDB block cache, and at most 100 GiB peak experiment disk. A deterministic generated chain uses seed 250 and synthetic network parameters `k = 2160` blocks, active-slot coefficient `1/20`, with network identity `generated-checkpoint-seed-250`. These are reproducible workload choices, not assertions about a live network's current genesis.

Use 10,000, 100,000 and 1,000,000 initial outputs, with 64/256/1024-byte encoded output classes. Record measured initial full-CSMT bytes. Require a real starting working set above cache: if none exceeds it, the mandatory cache-pressure experiment stays incomplete and needs an approved larger state. Cardinality alone does not prove cache pressure. Values and keys must use actual CSMT/UTxO decoding and commitments; a scalar map is only a small control.

Compare quarter, full and double security-window block counts; record sparse slot gaps separately. Run no-reader, single-reader and 16-reader profiles at tip, middle and oldest points, including absent outputs. A load with no readers never closes interference requirements. Updates cover steady churn, hot-key replacement, broad inserts, deletes/reinserts and bursts. The required matrix is in the manifest; use progressive screening and the listed full-window confirmation rows instead of accidentally promising every Cartesian combination.

## Measurement and repeatability

Freeze candidate and dependency revisions, compiler/build mode, storage options, approved manifest digest and reservation before a run. Run the existing full-CSMT path as baseline at the same state/workload/cache; KVOnly measurements do not stand in for tree maintenance. A bounded naive control may compare costs without becoming the production default.

Use one warm-up and three measured independent repetitions per required profile. Each measured run includes at least three full window turnovers after fill and at least 10,000 data/proof samples when readers are present. Retain individual repetitions, sample counts, raw values and variability; do not accept a pooled average that hides a failed repetition. Empty/missing cases and lifecycle controls are correctness checks independently of throughput.

Record per-block and data/proof latency distributions, mutation and block throughput, lag in blocks and slots, peak RSS, live/peak disk, bytes read/written, write amplification, proof sizes, reclamation lag, reader stalls and cold recovery time. Include compaction/maintenance and base advancement. Attribute costs to update, proof, base advancement, rollback and restart. Cold runs use an isolated process/database/cache arrangement and report remaining OS-cache effects; OS-wide cache eviction is not part of the proposal.

Proposed confirmation limits are at least 500 mutations/s and 50 blocks/s at 10 mutations/block, p99 block latency at most 200 ms, p99 data-plus-proof latency at most 100 ms, peak process RSS at most 16 GiB, peak disk at most 100 GiB and four times comparable baseline live bytes, and cold recovery at most 120 s. After the approved reader grace, retired bytes must be at most 10% of live bytes. Proposed reader lease and retention grace are five seconds, with 16 concurrent readers; expiry and completion semantics still need the lifecycle ruling. The matrix includes 100-mutation blocks as stress observations; their 50-block/s target is not silently imposed without an explicit profile limit.

## Decision

Only [the feasibility ticket](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/253) can decide GO or NO-GO from passing correctness receipts and repeated measurements against an approved, hash-bound envelope. Missing bounds, runnable cases, candidate identity, above-cache state or repetition evidence leave a verdict unavailable. A NO-GO records the limiting mechanism and bounded next alternative; it does not release hardening or asset/history work.

## Retained-snapshot curve

The selected candidate is measured first by its storage cost. Under one manifest and one seed, the existing full-tree follower runs with 0, 1, 2 and 10 follower-held snapshots spread over the same block-count window, for at least three window turnovers. Each sample attributes every byte of the database directory to one category: SST bytes per column family (tree, UTxO payloads, rollback records, others) taken from RocksDB's own records, write-ahead log, info logs, metadata, and unattributed or temporary files, adding up to the directory total. Live, peak and churn are reported per category. The zero-snapshot run is the baseline the other three are compared against. These runs measure storage cost only; they do not serve reads from snapshots and do not test restart. The packaged command and its receipts belong to [the baseline ticket](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/251).

**Status (9 December 2026).** This proposal is not approved for this host and was written for the superseded evenly spaced, session-based design. Large-state measurements wait for a separate machine; no numbers are proposed here for the cursor-band design.
