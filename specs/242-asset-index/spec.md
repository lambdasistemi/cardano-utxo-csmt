# Asset tree beside the address tree (#242)

## User story

As a library client composing the index in my own process, I name a policy id and a raw asset name
and get, inside the block transaction I own, every live output holding that asset (output reference,
stored output bytes, quantity), the asset root at the store's tip, and a proof that verifies the whole
holder set against that root. The same works for every asset of one policy.

## Acceptance criteria

- The asset tree holds one leaf per live output and distinct native asset it carries; outputs carrying
  only ADA are not in it.
- Leaf key: policy id (28 bytes), asset name length (1 byte), raw asset name, then the output's stored
  key. The key is prefix-free for a policy and for an asset. Leaf value: the Blake2b-256 hash of the
  stored output bytes, the same value the address tree's leaf for that output carries. Output bytes are
  stored once.
- The asset tree changes in the same transaction as the stored outputs, on block application, rollback,
  restoration and the transition from restoration to following.
- Fixtures cover empty and non-text names, identical names under different policies, multiple assets in
  one output, multiple holders and no duplicate entries; key bytes are computed from the
  (policy id, asset name, quantity) triples alone.
- Transactional tests cover create, move, spend, burn, create-and-spend in one block and rollback across
  the sequence; quantities match the decoded outputs.
- Restoration and journal replay yield the same asset root and holder set as following.
- Address keys, roots and inclusion proofs are unchanged for the same UTxO set (golden control).
- Query by asset and by policy returns the store's tip point, the asset root, the holders and a prefix
  completeness proof. Verification passes for the original answer and fails for changed output bytes,
  asset identity, output reference, a dropped or added holder, or another root. An empty answer carries
  a proof of emptiness.
- A store written before the asset tree is refused at open with a re-sync error; it never answers.
- A runnable library example queries and verifies an asset holder in CI.

## What the proof establishes, and what it does not

- Established against the asset root: membership of each holder, the complete holder set of an asset
  (so uniqueness when there is one holder and absence when there is none), every asset of a policy.
- Not established: that the root belongs to the chain; quantities are read from the proven output
  bytes, not committed separately; the stored bytes are the Conway-era encoding the address tree already
  commits to.
- The asset root and the address root are different trees; a proof for one never verifies against the
  other.

## Design references

- cardano-utxo-csmt #242 and its parent #240.
- lockness #43, section "Version one", "State and evidence".
- Asset key prefix matches cardano-node-clients `AssetKey` (commit ce16b6d); the tail is this store's
  output key. Asset decoding is one function, the point where the upstream decoder can replace the
  ledger decoder used here.

## Out of scope

HTTP routes, root signatures, coverage metadata for partially indexed stores, composed snapshot reads,
the node-client upgrade.
