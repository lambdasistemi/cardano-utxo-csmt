# Tasks — #242 asset tree

## Slice 1 — asset identity and controls
- [ ] asset-identity-layout: asset identity, v1 key layout, extraction of assets from stored output bytes, with fixtures; key bytes computed from the triple alone pinned by a known-bytes fixture
- [ ] address-golden-control: fixed UTxO set pins address root and inclusion proof bytes captured at the base

## Slice 2 — asset tree maintenance
- [ ] asset-tree-column: asset tree column and family, cleared by database reset
- [ ] asset-tree-follow-rollback: follow, inverse and rollback keep the asset tree equal to the live UTxO set in the same transaction
- [ ] asset-tree-restore-replay: restoration and the transition to following build the same asset tree; crash in the transition converges
- [ ] legacy-store-refused: a store written before the asset tree is refused with a re-sync error

## Slice 3 — asset query contract
- [ ] asset-query-and-verify: query by asset and by policy with completeness proofs, pure verifier, negative controls, empty answers
- [ ] asset-index-example-docs: runnable example in hosted CI, schema document and response contract page
