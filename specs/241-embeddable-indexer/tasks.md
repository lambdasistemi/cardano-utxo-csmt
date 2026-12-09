# Tasks — #241 embeddable indexer

## Slice 1 — composition surface and external package
- [ ] embed-public-surface: exported composable pieces in a public library; service path unchanged
- [ ] embed-one-batch: caller column, UTxO, address and asset trees and rollback record in one transaction per block
- [ ] embed-rollback-all: rollback restores the caller column and both roots to the target block
- [ ] embed-one-snapshot: address with proof, asset and caller-column reads from one snapshot, bound to its point
- [ ] embed-example-ci: example package depending only on public libraries, built and run in hosted CI
- [ ] embed-docs: docs/embedding.md and navigation

## Slice 2 — node clients upgrade
- [ ] node-clients-upgrade: exact pin and hashes, all components build and tests pass
- [ ] reuse-inventory-and-matrix: asset function reuse inventory, MPFS import compatibility matrix, downstream adapter dependencies
- [ ] service-smoke-after-upgrade: address lookups and proof verification preserved
