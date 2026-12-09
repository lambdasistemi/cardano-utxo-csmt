{- |
Module      : Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
Description : Asset identity, asset key layout v1, asset extraction

An asset is a (policy id, asset name) pair. The asset tree holds one
leaf per live output and distinct native asset the output carries.

== Asset key layout v1

The tree key of a leaf is the bits (most significant bit first) of

> policy (28 bytes) || nameLength (1 byte) || name (0..32 bytes)
>   || the output's stored key

The first three parts are the /asset prefix/; the first part alone is
the /policy prefix/. Because the policy has a fixed length and the name
length is stated, no asset prefix is a prefix of another asset's key,
and the policy prefix covers exactly the assets of that policy.
-}
module Cardano.UTxOCSMT.Application.Database.Implementation.AssetKey
    ( AssetId
    , assetPolicy
    , assetName
    , AssetIdFailure (..)
    , mkAssetId
    , policyPrefix
    , assetPrefix
    , assetLeafKey
    , AssetDecodeFailure (..)
    , outputAssets
    )
where

import CSMT (Key)
import CSMT.Hashes (byteStringToKey)
import Cardano.Crypto.Hash.Class (hashToBytes)
import Cardano.Ledger.Babbage.TxOut (BabbageTxOut)
import Cardano.Ledger.Binary (decodeFull, natVersion)
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (valueTxOutL)
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , PolicyID (..)
    , flattenMultiAsset
    )
import Control.Lens ((^.))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short (fromShort)
import Data.Functor ((<&>))
import Numeric.Natural (Natural)

{- | A native asset: a 28-byte policy id and a raw name of 0..32 bytes.

The constructor and the fields are not exported: the only way to obtain a
value is 'mkAssetId', so no value outside the layout exists.
-}
data AssetId = AssetId
    { policyBytes :: ByteString
    , nameBytes :: ByteString
    }
    deriving stock (Eq, Ord, Show)

-- | The 28 policy bytes.
assetPolicy :: AssetId -> ByteString
assetPolicy = policyBytes

-- | The raw name bytes, 0..32 of them.
assetName :: AssetId -> ByteString
assetName = nameBytes

-- | Why a policy or name was refused.
data AssetIdFailure
    = -- | The policy was not 28 bytes; carries its length.
      PolicyLengthInvalid Int
    | -- | The name was longer than 32 bytes; carries its length.
      NameTooLong Int
    deriving stock (Eq, Show)

-- | Why the assets of a stored output could not be read.
data AssetDecodeFailure
    = -- | The bytes are not a Conway-era output.
      OutputUndecodable String
    | -- | A decoded asset was refused by 'mkAssetId'.
      AssetRefused AssetIdFailure
    deriving stock (Eq, Show)

policyLength, maxNameLength :: Int
policyLength = 28
maxNameLength = 32

-- | Build an asset identity; wrong lengths are refused, never truncated.
mkAssetId :: ByteString -> ByteString -> Either AssetIdFailure AssetId
mkAssetId policy name
    | BS.length policy /= policyLength =
        Left (PolicyLengthInvalid (BS.length policy))
    | BS.length name > maxNameLength =
        Left (NameTooLong (BS.length name))
    | otherwise = Right (AssetId policy name)

-- | Key prefix covering exactly the assets of one policy.
policyPrefix :: ByteString -> Either AssetIdFailure Key
policyPrefix policy
    | BS.length policy /= policyLength =
        Left (PolicyLengthInvalid (BS.length policy))
    | otherwise = Right (byteStringToKey policy)

-- | Key prefix covering exactly the leaves of one asset.
assetPrefix :: AssetId -> Key
assetPrefix AssetId{policyBytes, nameBytes} =
    byteStringToKey
        $ policyBytes
            <> BS.singleton (fromIntegral (BS.length nameBytes))
            <> nameBytes

{- | Leaf key of an output for an asset: the asset prefix followed by the
output's stored key as a tree key.
-}
assetLeafKey :: AssetId -> Key -> Key
assetLeafKey asset outputKey = assetPrefix asset <> outputKey

{- | The native assets with positive quantity of a stored output, each
exactly once. Bytes that do not decode are an error, never an empty list.

This is the only place the stored bytes are interpreted: it decodes the
output with the ledger decoder that the address prefix uses, and returns
nothing but the (asset, quantity) pairs.
-}
outputAssets
    :: ByteString -> Either AssetDecodeFailure [(AssetId, Natural)]
outputAssets stored =
    case decodeFull (natVersion @11) (BL.fromStrict stored) of
        Left e -> Left (OutputUndecodable (show e))
        Right (txOut :: BabbageTxOut ConwayEra) ->
            let MaryValue _ multiAsset = txOut ^. valueTxOutL
            in  traverse
                    toPair
                    [ entry
                    | entry@(_, _, quantity) <-
                        flattenMultiAsset multiAsset
                    , quantity > 0
                    ]
  where
    toPair (PolicyID (ScriptHash policy), AssetName name, quantity) =
        first
            AssetRefused
            (mkAssetId (hashToBytes policy) (fromShort name))
            <&> (,fromInteger quantity)
