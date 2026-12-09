# Asset index

You run the indexer inside your own process and need to know, at one point
of the chain, **who holds a native asset**, and to be able to show someone
else that the list is complete. This page is what a client of the library
gets back, what the proof establishes, and what it leaves out.

## The story

A service names a policy and an asset name. It asks inside a transaction it
already owns, so the answer is consistent with whatever else that
transaction read. It gets the live outputs holding the asset, the asset root,
and a proof. A verifier that holds only a trusted asset root checks the whole
list: every holder listed is in the tree, no other holder of the asset
exists, and an empty list is proved empty.

The same works for every asset of one policy.

```mermaid
sequenceDiagram
    participant C as Your service
    participant S as Store (your transaction)
    participant V as Verifier (trusted asset root only)
    C->>S: queryAssetHolders (chain point, policy, name)
    S-->>C: chain point, asset root, holders, completeness proof
    C->>V: answer
    V->>V: rebuild one leaf per holder, fold with the proof
    V-->>C: accepted only if the computed root is the trusted root
```

## What an answer contains

| Part | Meaning |
|------|---------|
| chain point | the point you passed to the query, copied into the answer unchanged |
| asset root | root hash of the asset tree; absent when the tree is empty |
| holders | for each live output holding the asset: its output reference, the exact stored output bytes, and the quantity decoded from those bytes; in ascending leaf-key order |
| proof | a completeness proof for the queried prefix: a witness when the prefix has leaves, an exclusion proof when it has none in a populated tree, absent when the whole tree is empty |

A policy answer lists one holder per asset and output; each holder names its
asset.

### The chain point is your statement

The query copies the chain point you pass into the answer unchanged. It does
not check it, and the proof does not bind it: you are responsible for passing
the point of the state the root reflects. In a read-only transaction use
`atStoreTip`, which reads the store's tip in the same transaction as the query
and passes it. Inside a transaction that has itself applied a block and stored
its rollback point, pass the point of the block you applied: the store's
cursor reads see the snapshot the transaction started from, not its own
writes, so the helper would report the previous block while the holders and the
root already reflect the new one. A point that does not match the root is
carried verbatim, and the proof still verifies.

The root and the proof are what verification checks.

### Consistency

The root, the holders and the proof are read through the transaction you
pass, so their consistency is that of the store's transaction. Nothing here
isolates a reader from a writer that commits while the transaction is open
beyond what the store itself provides.

## What is proven, and what is not

| Proven against the trusted asset root | Not proven |
|---------------------------------------|------------|
| each listed holder is a leaf of the tree: its output reference and stored bytes are committed | that the root belongs to the chain: anchoring or signing a root is out of scope |
| the list of holders of an asset is complete; with one holder it is unique, with none the asset is absent | that the chain point goes with the root: it is your statement and not part of the proof |
| the list of holders of every asset of a policy is complete | quantities are not committed separately; they are a function of the proven output bytes, and the verifier decodes them from those bytes |
| an empty list is an empty prefix, proved by an exclusion proof (populated tree) or by an absent root (empty tree) | the stored output bytes are the Conway-era re-encoding the address tree already commits to, not the original on-chain bytes |

The asset root and the address root are different trees. A proof for one is
never accepted against the other's root, and neither is a registry-trie root.

### How the verifier decides

A verifier **compares the root it computes with its trusted root itself**.
The proof library's fold returns the computed root and does not compare; a
verifier that skipped the comparison would accept anything. The verifier in
this library also checks what the fold leaves open. The gaps are reported
upstream as lambdasistemi/haskell-mts#178 (a witness for a longer prefix is
accepted as complete for a shorter one), lambdasistemi/haskell-mts#179 (leaves
that the merge operations never name are ignored, and out-of-range merge
indices raise instead of failing the proof) and lambdasistemi/haskell-mts#172
(the declared key of an exclusion witness is not checked against the root
jump):

- every leaf it is given is merged into the subtree, not ignored
  (lambdasistemi/haskell-mts#179);
- each merge puts the leaf that continues with the left bit on the left and
  the other on the right: the fold takes the sides from operand order alone, so
  holders whose references differ from the real ones in the split bit would
  otherwise rebuild the same root;
- every step of a witness takes at least one bit and together they take no more
  than the path, so a malformed proof is rejected and never raises;
- the subtree hangs from a branch above the end of the queried prefix, so a
  narrower subtree cannot pass as the complete answer for a policy
  (lambdasistemi/haskell-mts#178);
- an empty list needs an exclusion proof of the queried prefix that
  authenticates against the trusted root, or an absent root; an empty list
  with neither is rejected, and an exclusion proof from an older root does not
  authenticate against a newer one.
  The declared key of the exclusion witness must begin with its root jump and
  be consumed exactly by its steps (lambdasistemi/haskell-mts#172), so every
  bit used to establish divergence is a bit the trusted root authenticates.

### Stores that cannot vouch

A store that holds UTxOs but was written before the asset tree existed has no
asset marker. A query on it raises `LegacyStoreRefused` and never returns an
answer, empty or otherwise; such a store has to be re-synced. A store with no
UTxO at all answers with an empty tree.

## Key layout v1

An asset leaf key is the bits, most significant first, of

```text
policy id (28 bytes) || name length (1 byte) || raw name (0..32 bytes) || the output's stored key
```

The first three parts are the *asset prefix*; the policy id alone is the
*policy prefix*. The policy has a fixed length and the name length is stated,
so no asset prefix is a prefix of another asset's key. The leaf value is the
Blake2b-256 hash of the stored output bytes, the same value the address leaf of
that output carries; the output bytes are stored once, in the `kv` column.

The prefix (policy, name length, name) matches the `AssetKey` of
cardano-node-clients (commit `ce16b6d`); the tail is this store's own output
key. See [Database Schema](database-schema.md) for the `assets` column family.

## Runnable example

The example below is a test in the `database-tests` suite
(`--match "AssetIndexExample"`), so the hosted job that runs the database
tests runs it. It follows two blocks into a real store, asks who holds one
asset, and verifies the answer against the asset root.

```haskell
--8<-- "database-test/Cardano/UTxOCSMT/Application/Database/AssetIndexExampleSpec.hs:example"
```

A deployment obtains the trusted root from somewhere the verifier already
trusts; the example reads it back from the store only to stay self-contained.
The context that maps this store's keys and values to the asset tree is built
from the application's address context, as the example shows.

## Limits

- Stores written before the asset tree existed are refused, never answered
  from; they must be re-synced.
- Quantities are decoded from the stored output bytes with the ledger decoder
  the address prefix already uses; replacing it with the upstream decoder does
  not change any key or root.
- No HTTP route exposes these queries yet.
