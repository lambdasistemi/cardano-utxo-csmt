{- |
Module      : Cardano.UTxOCSMT.Application.Database.AssetQuery
Description : Holders of an asset or of a policy, with a completeness proof

The response contract of the asset index. Inside a transaction of its
own, a client asks who holds one asset (@policy, name@) or any asset of
one policy, and receives an 'AssetAnswer':

* the chain point the caller passed, copied into the answer unchanged;
* the asset root, absent when the asset tree is empty;
* the holders: output reference, the exact stored output bytes, and the
  quantity decoded from those bytes, in ascending leaf-key order;
* a completeness proof for the queried prefix, absent only when the
  asset tree is empty.

'verifyAssetAnswer' checks an answer against a trusted asset root
without access to the store. It rebuilds every leaf from the holders
(key from asset and output reference, value from the stored bytes), so
changing a byte, the policy, the name or the reference changes the root
it computes, and it compares that root with the trusted one itself.

== What the proof establishes

Against the trusted asset root: each listed holder is a leaf of the
tree, and no other leaf has the queried prefix. An empty holder list is
proved empty by an exclusion proof (populated tree) or by an absent root
(empty tree); an empty list with neither is rejected.

== What it does not establish

That the root belongs to the chain, that the chain point matches the
state the root reflects, and quantities beyond the proven output bytes.

== The chain point

The point is the caller's statement: the query copies it into the answer
and never checks it, and the proof does not bind it. The caller is
responsible for passing the point of the state the root reflects.
'atStoreTip' does that for a read-only transaction by reading the store's
tip in the same transaction as the query. A transaction that has itself
applied a block and stored its rollback point must pass that block's
point instead: the tip read sees the snapshot the transaction started
from, not its own writes. See
@docs/asset-index.md@.
-}
module Cardano.UTxOCSMT.Application.Database.AssetQuery
    ( AssetQuery (..)
    , AssetContext (..)
    , Holder (..)
    , AssetAnswer (..)
    , AssetQueryFailure (..)
    , atStoreTip
    , queryAssetHolders
    , queryPolicyHolders
    , verifyAssetAnswer
    )
where

import CSMT (FromKV (..), Hashing (..))
import CSMT.Hashes (keyToByteString)
import CSMT.Interface
    ( Direction (..)
    , Indirect (..)
    , Key
    , compareKeys
    , root
    )
import CSMT.Proof.Completeness
    ( CompletenessProof (..)
    , collectValues
    , foldCompletenessProof
    , generateProof
    )
import CSMT.Proof.Exclusion (ExclusionProof (..))
import CSMT.Proof.Insertion (InclusionProof (..), ProofStep (..))
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
    ( AssetId
    , AssetIdFailure
    , assetLeafKey
    , assetPolicy
    , assetPrefix
    , mkAssetId
    , outputAssets
    , policyPrefix
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( LegacyStoreRefused (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Query
    ( hasAssetIndexMarker
    , utxoSetIsEmpty
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( WithSentinel
    )
import ChainFollower.Rollbacks.Store qualified as Store
import Control.Exception
    ( Exception
    , throwIO
    )
import Control.Lens (review, view)
import Control.Monad (guard, unless, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (isPrefixOf, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Database.KV.Transaction
    ( Transaction
    , query
    )
import Numeric.Natural (Natural)

-- | What is asked: the holders of one asset, or of every asset of a policy.
data AssetQuery
    = -- | Holders of exactly this asset.
      ByAsset AssetId
    | -- | Holders of every asset under this 28-byte policy.
      ByPolicy ByteString
    deriving stock (Eq, Show)

{- | How a store's keys and values map to the asset tree: the key iso and
the leaf value of the address tree, the hashing, and the conversion
between stored values and their bytes. The production value is built
from the application's address context.
-}
data AssetContext key value hash = AssetContext
    { assetFromKV :: FromKV key value hash
    , assetHashing :: Hashing hash
    , assetStoredBytes :: value -> ByteString
    , assetFromBytes :: ByteString -> value
    }

-- | One live output holding an asset.
data Holder key = Holder
    { holderAsset :: AssetId
    , holderOutput :: key
    -- ^ The output reference: the key the UTxO column is keyed by.
    , holderBytes :: ByteString
    -- ^ The exact stored output bytes.
    , holderQuantity :: Natural
    -- ^ The quantity of 'holderAsset' decoded from 'holderBytes'.
    }
    deriving stock (Eq, Show)

{- | The answer to an 'AssetQuery'. Holders are in ascending leaf-key
order, which is the order the proof refers to.
-}
data AssetAnswer slot key hash = AssetAnswer
    { answerTip :: Maybe (WithSentinel slot)
    -- ^ The chain point the caller passed, copied unchanged.
    , answerRoot :: Maybe hash
    -- ^ The asset root; absent when the asset tree is empty.
    , answerHolders :: [Holder key]
    , answerProof :: Maybe (CompletenessProof hash)
    -- ^ Absent only when the asset tree is empty.
    }
    deriving stock (Eq, Show)

{- | The store contradicts itself: a leaf that cannot be read back, an
output that does not carry the asset its leaf names, or an empty answer
the tree cannot prove.
-}
newtype AssetQueryFailure
    = AssetTreeInconsistent String
    deriving stock (Eq, Show)

instance Exception AssetQueryFailure

-- | The prefix a query covers; a policy of the wrong length has none.
queryPrefixOf :: AssetQuery -> Maybe Key
queryPrefixOf (ByAsset a) = Just (assetPrefix a)
queryPrefixOf (ByPolicy p) = either (const Nothing) Just (policyPrefix p)

{- | Run a query with the chain point of the store's tip, read in the same
transaction. For a read-only transaction this is the point of the state
the holders, root and proof reflect; a transaction that has itself
written a block and its rollback point reads the tip of its snapshot, and
must pass the point of the block it applied instead.
-}
atStoreTip
    :: (Monad m)
    => ( Maybe (WithSentinel slot)
         -> Transaction m cf (Columns slot hash key value) op a
       )
    -> Transaction m cf (Columns slot hash key value) op a
atStoreTip query' = Store.queryTip Rollbacks >>= query'

{- | Holders of one asset, inside the caller's transaction.

Refuses a store that holds a UTxO set but was never marked as indexed by
asset: its asset tree says nothing about that set.
-}
queryAssetHolders
    :: (MonadIO m, Ord key)
    => AssetContext key value hash
    -> Maybe (WithSentinel slot)
    -- ^ The chain point the answer is given at: the caller's statement.
    -> AssetId
    -> Transaction
        m
        cf
        (Columns slot hash key value)
        op
        (AssetAnswer slot key hash)
queryAssetHolders ctx tip asset =
    answerFor ctx tip (assetPrefix asset) $ \leafKey -> do
        outputKey <- stripPrefix (assetPrefix asset) leafKey
        pure (asset, outputKey)

{- | Holders of every asset of a policy, inside the caller's
transaction. A policy that is not 28 bytes is refused.
-}
queryPolicyHolders
    :: (MonadIO m, Ord key)
    => AssetContext key value hash
    -> Maybe (WithSentinel slot)
    -- ^ The chain point the answer is given at: the caller's statement.
    -> ByteString
    -> Transaction
        m
        cf
        (Columns slot hash key value)
        op
        (Either AssetIdFailure (AssetAnswer slot key hash))
queryPolicyHolders ctx tip policy =
    case policyPrefix policy of
        Left failure -> pure (Left failure)
        Right prefix ->
            Right
                <$> answerFor ctx tip prefix (splitPolicyLeaf policy prefix)

{- | Split the leaf key of a policy query into its asset and the tail
that is the output's tree key.
-}
splitPolicyLeaf :: ByteString -> Key -> Key -> Maybe (AssetId, Key)
splitPolicyLeaf policy prefix leafKey = do
    afterPolicy <- stripPrefix prefix leafKey
    (lengthBits, afterLength) <- splitExactly 8 afterPolicy
    nameLength <- BS.uncons (keyToByteString lengthBits)
    (nameBits, outputKey) <-
        splitExactly (8 * fromIntegral (fst nameLength)) afterLength
    asset <-
        either
            (const Nothing)
            Just
            (mkAssetId policy (keyToByteString nameBits))
    pure (asset, outputKey)
  where
    splitExactly n xs =
        let (a, b) = splitAt n xs
        in  if length a == n then Just (a, b) else Nothing

{- | Everything an answer holds, read in the caller's transaction:
tip, root, leaves under the prefix with the outputs they name, and the
proof.
-}
answerFor
    :: (MonadIO m, Ord key)
    => AssetContext key value hash
    -> Maybe (WithSentinel slot)
    -> Key
    -> (Key -> Maybe (AssetId, Key))
    -> Transaction
        m
        cf
        (Columns slot hash key value)
        op
        (AssetAnswer slot key hash)
answerFor ctx@AssetContext{assetHashing} tip prefix splitLeaf = do
    marked <- hasAssetIndexMarker
    unless marked $ do
        empty <- utxoSetIsEmpty
        unless empty $ liftIO $ throwIO LegacyStoreRefused
    assetRoot <- root assetHashing AssetsCol []
    leaves <- collectValues AssetsCol [] prefix
    holders <- traverse (holderOf ctx splitLeaf) leaves
    proof <- generateProof AssetsCol [] prefix
    when (isJust assetRoot && null holders && not (emptinessProved proof))
        $ failWith "a populated asset tree gave no proof of an empty prefix"
    when (not (null holders) && not (membershipProved proof))
        $ failWith "holders were found but the tree gave no completeness proof"
    pure
        AssetAnswer
            { answerTip = tip
            , answerRoot = assetRoot
            , answerHolders = holders
            , answerProof = proof
            }
  where
    emptinessProved (Just (CompletenessEmpty _)) = True
    emptinessProved _ = False
    membershipProved (Just CompletenessWitness{}) = True
    membershipProved _ = False

failWith :: (MonadIO m) => String -> Transaction m cf d op a
failWith = liftIO . throwIO . AssetTreeInconsistent

-- | Read the output a leaf names, and the quantity it carries.
holderOf
    :: (MonadIO m, Ord key)
    => AssetContext key value hash
    -> (Key -> Maybe (AssetId, Key))
    -> Indirect hash
    -> Transaction m cf (Columns slot hash key value) op (Holder key)
holderOf AssetContext{assetFromKV = FromKV{isoK}, assetStoredBytes} splitLeaf Indirect{jump} =
    case splitLeaf jump of
        Nothing -> failWith "an asset leaf key does not follow the layout"
        Just (asset, outputKey) -> do
            let key = review isoK outputKey
            query KVCol key >>= \case
                Nothing -> failWith "an asset leaf names an output that is not stored"
                Just value -> do
                    let bytes = assetStoredBytes value
                    case outputAssets bytes of
                        Right assets
                            | Just quantity <- lookup asset assets ->
                                pure
                                    Holder
                                        { holderAsset = asset
                                        , holderOutput = key
                                        , holderBytes = bytes
                                        , holderQuantity = quantity
                                        }
                        _ ->
                            failWith
                                "an asset leaf names an output that does not hold the asset"

{- | Check an answer against a trusted asset root.

The answer is accepted exactly when

* its root is the trusted root;
* every holder belongs to the query, and its quantity is the one its
  stored bytes carry;
* the leaves rebuilt from the holders, with the proof, recompute the
  trusted root (a populated tree), or the holder list is empty and the
  proof is an exclusion proof of the queried prefix under the trusted
  root (a populated tree), or there is no root, no holder and no proof
  (an empty tree).

Total: a malformed proof is rejected, never raised.
-}
verifyAssetAnswer
    :: (Eq hash)
    => AssetContext key value hash
    -> Maybe hash
    -- ^ The trusted asset root; 'Nothing' for an empty asset tree.
    -> AssetQuery
    -> AssetAnswer slot key hash
    -> Bool
verifyAssetAnswer ctx trusted q answer =
    fromMaybe False $ do
        prefix <- queryPrefixOf q
        guard (answerRoot answer == trusted)
        leaves <- traverse (leafOf ctx q) (answerHolders answer)
        case (trusted, leaves, answerProof answer) of
            (Nothing, [], Nothing) -> Just True
            (Nothing, _, _) -> Just False
            (Just _, _, Nothing) -> Just False
            (Just rootHash, _, Just proof) ->
                Just
                    $ proofCovers prefix leaves proof
                        && foldCompletenessProof
                            (assetHashing ctx)
                            rootHash
                            prefix
                            leaves
                            proof
                            == Just rootHash

{- | What the proof library's fold does not check, and a complete answer
needs. Every rule below is a precondition of the fold; with all of them
holding the fold cannot raise, so a malformed proof is rejected rather
than evaluated.

The fold's gaps are reported upstream as lambdasistemi/haskell-mts#178
(a witness for a longer prefix is accepted as the complete answer for a
shorter one), lambdasistemi/haskell-mts#179 (leaves that the merge
operations never name are ignored, and out-of-range merge indices
raise) and lambdasistemi/haskell-mts#172 (the declared key of an
exclusion witness is not checked against the root jump).

A witness must:

* merge every leaf it is given into one subtree, each merge placing the
  leaf that continues with the left bit on the left and the other on the
  right (the fold takes the sides from operand order only);
* hang that subtree from a branch above the end of the prefix, so no
  sibling subtree holds a leaf with the prefix;
* consume steps that each take at least one bit and together no more
  than the path to the subtree.

An exclusion witness must declare a key that starts with its root jump,
and whose remaining bits its steps consume exactly, each step at least
one bit: then every bit used to judge divergence from the prefix is a bit
the trusted root authenticates. The vacuous exclusion proof is refused.
-}
proofCovers
    :: Key -> [Indirect hash] -> CompletenessProof hash -> Bool
proofCovers _ _ (CompletenessEmpty ExclusionEmpty) = False
proofCovers _ leaves (CompletenessEmpty (ExclusionWitness _ path)) =
    null leaves && pathAuthenticated path
proofCovers prefix leaves (CompletenessWitness mergeOps steps) =
    not (null leaves)
        && mergesWithDirections
        && hangsAbovePrefix
        && stepsFit steps (length prefix + length common)
  where
    relative = drop (length prefix) . jump <$> leaves
    mergesWithDirections =
        go (Map.fromList (zip [0 :: Int ..] relative)) mergeOps
      where
        go slots [] = Map.keys slots == [0]
        go slots ((i, j) : rest) =
            case (Map.lookup i slots, Map.lookup j slots) of
                (Just left, Just right)
                    | i /= j
                    , (shared, L : _, R : _) <- compareKeys left right ->
                        go (Map.insert i shared (Map.delete j slots)) rest
                _ -> False
    common = foldr1 commonPrefix relative
    commonPrefix (a : as) (b : bs) | a == b = a : commonPrefix as bs
    commonPrefix _ _ = []
    hangsAbovePrefix = case steps of
        [] -> True
        step : _ -> length common < stepConsumed step

{- | Every step takes at least one bit and no more than the path that is
left, and the path left after the last step. Each step is compared with
what remains before it is taken, so no sum of untrusted lengths is formed.
-}
stepsLeft :: [ProofStep hash] -> Int -> Maybe Int
stepsLeft [] left = Just left
stepsLeft (ProofStep{stepConsumed} : rest) left
    | stepConsumed >= 1 && stepConsumed <= left =
        stepsLeft rest (left - stepConsumed)
    | otherwise = Nothing

-- | The steps fit in the path: each takes a bit, together at most the path.
stepsFit :: [ProofStep hash] -> Int -> Bool
stepsFit steps pathLength = isJust (stepsLeft steps pathLength)

{- | The declared key of an inclusion proof is the path its root jump and
steps authenticate, and nothing else.
-}
pathAuthenticated :: InclusionProof hash -> Bool
pathAuthenticated InclusionProof{proofKey, proofSteps, proofRootJump} =
    proofRootJump `isPrefixOf` proofKey
        && stepsLeft proofSteps (length proofKey - length proofRootJump)
            == Just 0

-- | The leaf a holder claims, if the holder belongs to the query.
leafOf
    :: AssetContext key value hash
    -> AssetQuery
    -> Holder key
    -> Maybe (Indirect hash)
leafOf AssetContext{assetFromKV = FromKV{isoK, fromV}, assetFromBytes} q Holder{..} = do
    guard (belongs q holderAsset)
    guard (decodedQuantity == Just holderQuantity)
    pure
        Indirect
            { jump = assetLeafKey holderAsset (view isoK holderOutput)
            , value = fromV (assetFromBytes holderBytes)
            }
  where
    decodedQuantity =
        either (const Nothing) (lookup holderAsset) (outputAssets holderBytes)
    belongs (ByAsset a) asset = a == asset
    belongs (ByPolicy p) asset = assetPolicy asset == p
