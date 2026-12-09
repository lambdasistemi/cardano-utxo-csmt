# Database Schema

The application opens seven RocksDB column families. The five below carry
the persistent state; the structured values are CBOR-encoded and
specified in [CDDL](https://www.rfc-editor.org/rfc/rfc8610) (RFC 8610).

## Column Families

| Column Family | Key | Value |
|---------------|-----|-------|
| `kv` | raw bytes (UTxO reference) | raw bytes (CBOR-encoded TxOut) |
| `csmt` | [Key](#key) | [Indirect](#indirect) |
| `assets` | [Key](#key), laid out as [asset key layout v1](#asset-key-layout-v1) | [Indirect](#indirect) |
| `rollbacks` | [WithSentinel](#withsentinel) | [RollbackPoint](#rollbackpoint) |
| `config` | UTF-8 literal `"app_config"` | Serialise-encoded tuple |
| `config` | UTF-8 literal `"asset_index"` | the two raw bytes `0x76 0x31` (ASCII `v1`), not CBOR: the store's UTxO set is indexed by asset |

Two further column families support crash recovery during bulk replay
(KVOnly mode) and are not part of the persisted query state:

| Column Family | Key | Value |
|---------------|-----|-------|
| `journal` | raw bytes (UTxO reference) | raw bytes (pending entry) |
| `metrics` | counter name | decimal-string journal size counter |

## CDDL

```cddl
; ============================================================
; Column family: csmt
; ============================================================

; Navigation path in the Compact Sparse Merkle Tree.
; Each element is a direction: 0 = Left, 1 = Right.
Key = [* Direction]
Direction = 0 / 1

; Tree node referencing a subtree by path and hash.
Indirect = [
    jump: Key,          ; path to the referenced node
    value: bstr          ; hash digest (raw bytes)
]

; ============================================================
; Column family: assets
; ============================================================

; Same node encoding as csmt: Key and Indirect above. One leaf per live
; output and distinct native asset it carries with positive quantity.
; The Key of a leaf is the bit expansion (most significant bit first)
; of the concatenation
;
;     policy-id || name-length || asset-name || output-key
;
; (see "Asset key layout v1" below). The leaf value is the Blake2b-256
; of the stored output bytes, the value the address leaf of the same
; output carries.
policy-id   = bstr .size 28
name-length = uint .le 32       ; one byte
asset-name  = bstr .size (0..32) ; exactly name-length bytes
output-key  = bstr               ; the key of the kv column

; ============================================================
; Column family: rollbacks
; ============================================================

; Rollback point key — Sentinel or a concrete slot.
WithSentinel = Sentinel / ValueSlot
Sentinel   = 0              ; bare uint, not wrapped in array
ValueSlot  = [1, bstr]      ; tag 1 + slot encoded via slot prism

; Rollback point value — captures inverse operations for undo.
RollbackPoint = [
    hash: bstr,          ; block hash at this point
    operations: [* Operation],
    merkle-root: MaybeHash
]

Operation = DeleteOp / InsertOp
DeleteOp  = [0, bstr]       ; tag 0 + key bytes
InsertOp  = [1, bstr, bstr] ; tag 1 + key bytes + value bytes

MaybeHash = [] / [bstr]     ; empty = Nothing, one element = Just

; ============================================================
; Column family: config
; ============================================================

; Chain synchronization point.
Point = PointOrigin / PointBlock
PointOrigin = [0]                ; origin sentinel
PointBlock  = [1, uint, bstr]    ; tag 1 + slot number + block hash

; The value stored under the key "asset_index" is the two raw bytes 0x76 0x31
; ("v1" in ASCII), written without CBOR (the config column's value codec for
; this key is the identity). It marks a store whose UTxO set is indexed by
; asset; it is not a CBOR item and has no CDDL rule.
```

## Notes

- **kv** column: keys and values pass through as raw lazy bytestrings
  (identity prism). The values are CBOR-encoded Cardano TxOuts but
  their internal structure is opaque to this application.
- **assets** column: leaf keys follow asset key layout v1 (below). It
  is maintained in the same transaction as the `kv` column and cleared
  with it by a database reset. Queries against it, and what a proof
  establishes, are described in [Asset index](asset-index.md).
- **Hash**: 32-byte Blake2b-256 digest, stored as raw `bstr`.
- **Slot prism**: the `bstr` in `WithSentinel.ValueSlot` is the slot
  encoded through the same prism used by the application — in
  practice a CBOR-encoded `Point` (see `Point` definition above).
- **BREAKING**: this schema replaces the previous cereal-based
  encoding. Existing databases are incompatible and must be re-synced.
- **BREAKING (asset index)**: the `assets` column family and the
  `asset_index` marker did not exist before. A store written by an earlier
  version has no `assets` family or no marker; it is refused at startup and
  queries on it are refused. Such stores must be re-synced from scratch.

## Asset key layout v1

The key of an `assets` leaf is the bits, most significant first, of

```text
policy id (28 bytes) || name length (1 byte) || raw name (0..32 bytes) || the output's stored key
```

- the first three parts are the *asset prefix*; the policy id alone is the
  *policy prefix*;
- the policy has a fixed length and the name length is stated, so no asset
  prefix is a prefix of another asset's key and the policy prefix covers
  exactly the assets of that policy;
- the final part is the same tree key the output has in the `csmt` column,
  so one output holding several assets has one leaf per asset;
- the layout is versioned: the `asset_index` marker holds `v1`.

The prefix (policy, name length, name) matches the `AssetKey` of
cardano-node-clients (commit `ce16b6d`); the tail is this store's own output
key.
