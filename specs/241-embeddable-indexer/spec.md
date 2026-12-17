# Embeddable indexer contract (#241)

## User story

As an indexer embedder, I build my own package against the public libraries of cardano-utxo-csmt,
add a column family of my own (for example transactions by ID), and run one follower that writes
my column, the UTxO set, the address tree and the asset tree in one transaction per block, rolls
all of them back together, and serves address, asset and my own reads from one snapshot.

## Acceptance (first slice)

- An example package in this repository, depending only on public libraries, composes the address
  and asset trees with one column of its own and runs in hosted CI.
- Per block, all embedded columns commit in one transaction; a rollback restores the caller's
  column, the UTxO set and both roots to the target block.
- One snapshot serves an address query with proof, an asset query and a lookup in the caller's
  column, each bound to the snapshot's point.
- Address and asset roots through the composed path equal those of the service's own path;
  existing address keys, roots and proofs are unchanged.
- docs/embedding.md documents the surface: transactions and column embedding, block application
  and inverses, restore-to-follow transition, read snapshots, root metadata and lifecycle.
- The executable, HTTP API and storage schema are unchanged.

## Later slice

Upgrade cardano-node-clients to a revision with the asset, persistence, coverage and snapshot APIs;
reuse inventory of asset functions from utxo-indexer-lib; compatibility matrix for the MPFS imports;
existing-service smoke after the upgrade.

## Limits

No HTTP additions, no second follower, no production dependency on MPFS, Singular or
lockness-ledgers, no protocol decoders.
