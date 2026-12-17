{- | Rollback point types and serialization.

Re-exports 'RollbackPoint' from @chain-follower@
and provides a pattern synonym for
backward-compatible field access.
-}
module Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( -- * Re-exports from chain-follower
      RP.RollbackPoint (..)

      -- * Pattern synonym
    , pattern UTxORollbackPoint

      -- * Metadata alias
    , Meta

      -- * Inverse of an embedded block
    , EmbeddedInverse (..)

      -- * KV alias
    , RollbackPointKV

      -- * Sentinel wrapper (re-exported from Interface)
    , WithSentinel (..)

      -- * Serialization
    , rollbackPointPrism
    , rollbackListPrism
    , embeddedRollbackPrism
    , withSentinelPrism
    )
where

import Cardano.UTxOCSMT.Application.Database.Interface
    ( Operation (..)
    , WithSentinel (..)
    )
import ChainFollower.Rollbacks.Column (RollbackKV)
import ChainFollower.Rollbacks.Types qualified as RP
import Codec.CBOR.Decoding qualified as CBOR
import Codec.CBOR.Encoding qualified as CBOR
import Codec.CBOR.Read qualified as CBOR
import Codec.CBOR.Write qualified as CBOR
import Control.Lens
    ( Prism'
    , preview
    , prism'
    , review
    )
import Control.Monad (guard, replicateM)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL

-- | KV pair for rollback point storage.
type RollbackPointKV slot hash key value =
    RollbackKV
        (WithSentinel slot)
        (Operation key value)
        (hash, Maybe hash)

{- | Metadata type for downstream rollback points.

First component is the block hash (always present),
second is the optional merkle root.
-}
type Meta hash = (hash, Maybe hash)

{- | What an embedded store keeps to undo one block: the point of the
record stored before the block's own, the operations that undo the UTxO
set and both trees, and the inverse of the caller's columns. The point
chains the records, so that a rollback can tell that one is missing.
-}
data EmbeddedInverse slot key value inv = EmbeddedInverse
    { inversePrevious :: WithSentinel slot
    , inverseUtxo :: [Operation key value]
    , inverseCaller :: inv
    }
    deriving stock (Eq, Show)

{- | Pattern synonym mapping the generic 'RollbackPoint'
to downstream field names.

@
UTxORollbackPoint
    { rbpHash :: hash
    , rbpInverseOperations :: [Operation key value]
    , rpbMerkleRoot :: Maybe hash
    }
@
-}
pattern UTxORollbackPoint
    :: hash
    -> [Operation key value]
    -> Maybe hash
    -> RP.RollbackPoint (Operation key value) (Meta hash)
pattern UTxORollbackPoint h ops mr =
    RP.RollbackPoint
        { rpInverses = ops
        , rpMeta = Just (h, mr)
        }

{-# COMPLETE UTxORollbackPoint #-}

-- | Encode a CBOR value to strict 'ByteString'.
encodeCBOR :: CBOR.Encoding -> ByteString
encodeCBOR = BL.toStrict . CBOR.toLazyByteString

-- | Decode a strict 'ByteString' with a CBOR decoder.
decodeCBOR
    :: (forall s. CBOR.Decoder s a)
    -> ByteString
    -> Maybe a
decodeCBOR decoder bs =
    case CBOR.deserialiseFromBytes
        decoder
        (BL.fromStrict bs) of
        Right (_, x) -> Just x
        Left _ -> Nothing

-- | Encode a prism-encoded value as CBOR bytes.
encodeReview
    :: Prism' ByteString a -> a -> CBOR.Encoding
encodeReview p x = CBOR.encodeBytes (review p x)

-- | Decode a prism-encoded value from CBOR bytes.
decodePreview
    :: Prism' ByteString a -> CBOR.Decoder s a
decodePreview p = do
    bs <- CBOR.decodeBytes
    case preview p bs of
        Just x -> pure x
        Nothing ->
            fail "decodePreview: prism decoding failed"

-- | Prism for serializing/deserializing RollbackPoint
rollbackPointPrism
    :: forall hash key value
     . Prism' ByteString hash
    -> Prism' ByteString key
    -> Prism' ByteString value
    -> Prism'
        ByteString
        ( RP.RollbackPoint
            (Operation key value)
            (Meta hash)
        )
rollbackPointPrism hashPrism keyPrism valuePrism =
    prism' encode decode
  where
    encode
        :: RP.RollbackPoint
            (Operation key value)
            (Meta hash)
        -> ByteString
    encode (UTxORollbackPoint h ops mr) =
        encodeCBOR
            $ CBOR.encodeListLen 3
                <> encodeReview hashPrism h
                <> encodeOps ops
                <> encodeMaybe mr

    encodeOps :: [Operation key value] -> CBOR.Encoding
    encodeOps ops =
        CBOR.encodeListLen
            (fromIntegral $ length ops)
            <> foldMap encodeOp ops

    encodeOp :: Operation key value -> CBOR.Encoding
    encodeOp (Delete k) =
        CBOR.encodeListLen 2
            <> CBOR.encodeWord 0
            <> encodeReview keyPrism k
    encodeOp (Insert k v) =
        CBOR.encodeListLen 3
            <> CBOR.encodeWord 1
            <> encodeReview keyPrism k
            <> encodeReview valuePrism v

    encodeMaybe :: Maybe hash -> CBOR.Encoding
    encodeMaybe Nothing = CBOR.encodeListLen 0
    encodeMaybe (Just h) =
        CBOR.encodeListLen 1
            <> encodeReview hashPrism h

    decode
        :: ByteString
        -> Maybe
            ( RP.RollbackPoint
                (Operation key value)
                (Meta hash)
            )
    decode = decodeCBOR $ do
        _ <- CBOR.decodeListLen
        h <- decodePreview hashPrism
        opsLen <- CBOR.decodeListLen
        ops <-
            replicateM opsLen decodeOp
        mbLen <- CBOR.decodeListLen
        mr <- case mbLen of
            0 -> pure Nothing
            1 -> Just <$> decodePreview hashPrism
            _ ->
                fail
                    "rollbackPointPrism: invalid\
                    \ merkle root array length"
        pure $ UTxORollbackPoint h ops mr

    decodeOp :: CBOR.Decoder s (Operation key value)
    decodeOp = do
        len <- CBOR.decodeListLen
        tag <- CBOR.decodeWord
        case (tag, len) of
            (0, 2) -> Delete <$> decodePreview keyPrism
            (1, 3) ->
                Insert
                    <$> decodePreview keyPrism
                    <*> decodePreview valuePrism
            _ ->
                fail
                    "rollbackPointPrism: invalid\
                    \ operation"

-- | Prism for 'WithSentinel' using CBOR encoding.
withSentinelPrism
    :: forall slot
     . Prism' ByteString slot
    -> Prism' ByteString (WithSentinel slot)
withSentinelPrism slotP = prism' encode decode
  where
    encode :: WithSentinel slot -> ByteString
    encode Sentinel =
        encodeCBOR $ CBOR.encodeWord 0
    encode (Value slot) =
        encodeCBOR
            $ CBOR.encodeListLen 2
                <> CBOR.encodeWord 1
                <> encodeReview slotP slot

    decode :: ByteString -> Maybe (WithSentinel slot)
    decode = decodeCBOR $ do
        tokenType <- CBOR.peekTokenType
        case tokenType of
            CBOR.TypeUInt -> do
                tag <- CBOR.decodeWord
                case tag of
                    0 -> pure Sentinel
                    _ ->
                        fail
                            "withSentinelPrism:\
                            \ invalid tag"
            CBOR.TypeListLen -> do
                _ <- CBOR.decodeListLen
                tag <- CBOR.decodeWord
                case tag of
                    1 ->
                        Value
                            <$> decodePreview slotP
                    _ ->
                        fail
                            "withSentinelPrism:\
                            \ invalid tag"
            _ ->
                fail
                    "withSentinelPrism:\
                    \ unexpected token"

{- | Prism for the new rollback column where
@inv = [Operation key value]@. Same CBOR format as
'rollbackPointPrism' but wraps the ops list in
@rpInverses = [ops]@ (one block = one inv).
-}

{- | Prism for the new rollback column where
@inv = [Operation key value]@. Same CBOR format as
'rollbackPointPrism' but wraps the ops list in
@rpInverses = [ops]@ (one block = one inv).
-}
rollbackListPrism
    :: forall hash key value
     . Prism' ByteString hash
    -> Prism' ByteString key
    -> Prism' ByteString value
    -> Prism'
        ByteString
        ( RP.RollbackPoint
            [Operation key value]
            (Meta hash)
        )
rollbackListPrism hashPrism keyPrism valuePrism =
    prism' encode decode
  where
    encode
        :: RP.RollbackPoint
            [Operation key value]
            (Meta hash)
        -> ByteString
    encode RP.RollbackPoint{rpInverses, rpMeta} =
        encodeCBOR
            $ CBOR.encodeListLen 3
                <> encodeHash rpMeta
                <> encodeOps (concat rpInverses)
                <> encodeMerkle rpMeta

    encodeHash :: Maybe (hash, Maybe hash) -> CBOR.Encoding
    encodeHash (Just (h, _)) = encodeReview hashPrism h
    encodeHash Nothing = CBOR.encodeBytes ""

    encodeMerkle :: Maybe (hash, Maybe hash) -> CBOR.Encoding
    encodeMerkle (Just (_, mr)) = encodeMaybe mr
    encodeMerkle Nothing = encodeMaybe Nothing

    encodeOps :: [Operation key value] -> CBOR.Encoding
    encodeOps ops =
        CBOR.encodeListLen
            (fromIntegral $ length ops)
            <> foldMap encodeOp ops

    encodeOp :: Operation key value -> CBOR.Encoding
    encodeOp (Delete k) =
        CBOR.encodeListLen 2
            <> CBOR.encodeWord 0
            <> encodeReview keyPrism k
    encodeOp (Insert k v) =
        CBOR.encodeListLen 3
            <> CBOR.encodeWord 1
            <> encodeReview keyPrism k
            <> encodeReview valuePrism v

    encodeMaybe :: Maybe hash -> CBOR.Encoding
    encodeMaybe Nothing = CBOR.encodeListLen 0
    encodeMaybe (Just h) =
        CBOR.encodeListLen 1
            <> encodeReview hashPrism h

    decode
        :: ByteString
        -> Maybe
            ( RP.RollbackPoint
                [Operation key value]
                (Meta hash)
            )
    decode = decodeCBOR $ do
        _ <- CBOR.decodeListLen
        h <- decodePreview hashPrism
        opsLen <- CBOR.decodeListLen
        ops <- replicateM opsLen decodeOp
        mbLen <- CBOR.decodeListLen
        mr <- case mbLen of
            0 -> pure Nothing
            1 -> Just <$> decodePreview hashPrism
            _ ->
                fail
                    "rollbackListPrism: invalid\
                    \ merkle root array length"
        pure $ UTxOListRP h ops mr

    decodeOp :: CBOR.Decoder s (Operation key value)
    decodeOp = do
        len <- CBOR.decodeListLen
        tag <- CBOR.decodeWord
        case (tag, len) of
            (0, 2) -> Delete <$> decodePreview keyPrism
            (1, 3) ->
                Insert
                    <$> decodePreview keyPrism
                    <*> decodePreview valuePrism
            _ ->
                fail
                    "rollbackListPrism: invalid\
                    \ operation"

-- | Pattern for the new rollback point type.
pattern UTxOListRP
    :: hash
    -> [Operation key value]
    -> Maybe hash
    -> RP.RollbackPoint [Operation key value] (Meta hash)
pattern UTxOListRP h ops mr <-
    RP.RollbackPoint
        { rpInverses = [ops]
        , rpMeta = Just (h, mr)
        }
    where
        UTxOListRP h ops mr =
            RP.RollbackPoint
                { rpInverses = [ops]
                , rpMeta = Just (h, mr)
                }

{- | Prism for the rollback record of an embedded block: the metadata,
then for each inverse the point of the record before, the UTxO operations
and the inverse of the caller.

A record either decodes to all of its parts or is rejected: the decoder
refuses truncated bytes, trailing bytes and any bytes that are not the
encoding it would itself produce, so no part can be dropped silently.
-}
embeddedRollbackPrism
    :: forall slot hash key value inv
     . Prism' ByteString slot
    -> Prism' ByteString hash
    -> Prism' ByteString key
    -> Prism' ByteString value
    -> Prism' ByteString inv
    -> Prism'
        ByteString
        ( RP.RollbackPoint
            (EmbeddedInverse slot key value inv)
            (Meta hash)
        )
embeddedRollbackPrism slotPrism hashPrism keyPrism valuePrism invPrism =
    prism' encode decodeCanonical
  where
    previousPrism :: Prism' ByteString (WithSentinel slot)
    previousPrism = withSentinelPrism slotPrism

    encode
        :: RP.RollbackPoint
            (EmbeddedInverse slot key value inv)
            (Meta hash)
        -> ByteString
    encode RP.RollbackPoint{rpInverses, rpMeta} =
        encodeCBOR
            $ CBOR.encodeListLen 2
                <> encodeMeta rpMeta
                <> CBOR.encodeListLen (fromIntegral $ length rpInverses)
                <> foldMap encodeEntry rpInverses

    encodeMeta :: Maybe (Meta hash) -> CBOR.Encoding
    encodeMeta Nothing = CBOR.encodeListLen 0
    encodeMeta (Just (h, mr)) =
        CBOR.encodeListLen 2
            <> encodeReview hashPrism h
            <> maybe
                (CBOR.encodeListLen 0)
                ( \r ->
                    CBOR.encodeListLen 1 <> encodeReview hashPrism r
                )
                mr

    encodeEntry
        :: EmbeddedInverse slot key value inv -> CBOR.Encoding
    encodeEntry (EmbeddedInverse previous ops c) =
        CBOR.encodeListLen 3
            <> encodeReview previousPrism previous
            <> CBOR.encodeListLen (fromIntegral $ length ops)
            <> foldMap (encodeOperation keyPrism valuePrism) ops
            <> encodeReview invPrism c

    decodeCanonical
        :: ByteString
        -> Maybe
            ( RP.RollbackPoint
                (EmbeddedInverse slot key value inv)
                (Meta hash)
            )
    decodeCanonical bytes = do
        record <- decodeComplete decode bytes
        guard $ encode record == bytes
        pure record

    decode
        :: CBOR.Decoder
            s
            ( RP.RollbackPoint
                (EmbeddedInverse slot key value inv)
                (Meta hash)
            )
    decode = do
        CBOR.decodeListLenOf 2
        meta <- decodeMeta
        count <- CBOR.decodeListLen
        inverses <- replicateM count decodeEntry
        pure RP.RollbackPoint{rpInverses = inverses, rpMeta = meta}

    decodeMeta :: CBOR.Decoder s (Maybe (Meta hash))
    decodeMeta = do
        len <- CBOR.decodeListLen
        case len of
            0 -> pure Nothing
            2 -> do
                h <- decodePreview hashPrism
                rootLen <- CBOR.decodeListLen
                mr <- case rootLen of
                    0 -> pure Nothing
                    1 -> Just <$> decodePreview hashPrism
                    _ -> fail "embeddedRollbackPrism: merkle root"
                pure $ Just (h, mr)
            _ -> fail "embeddedRollbackPrism: metadata"

    decodeEntry
        :: CBOR.Decoder s (EmbeddedInverse slot key value inv)
    decodeEntry = do
        CBOR.decodeListLenOf 3
        previous <- decodePreview previousPrism
        count <- CBOR.decodeListLen
        ops <- replicateM count (decodeOperation keyPrism valuePrism)
        EmbeddedInverse previous ops <$> decodePreview invPrism

-- | Encode one operation: a tag, the key, and the value of an insert.
encodeOperation
    :: Prism' ByteString key
    -> Prism' ByteString value
    -> Operation key value
    -> CBOR.Encoding
encodeOperation keyPrism _ (Delete k) =
    CBOR.encodeListLen 2
        <> CBOR.encodeWord 0
        <> encodeReview keyPrism k
encodeOperation keyPrism valuePrism (Insert k v) =
    CBOR.encodeListLen 3
        <> CBOR.encodeWord 1
        <> encodeReview keyPrism k
        <> encodeReview valuePrism v

-- | Decode one operation written by 'encodeOperation'.
decodeOperation
    :: Prism' ByteString key
    -> Prism' ByteString value
    -> CBOR.Decoder s (Operation key value)
decodeOperation keyPrism valuePrism = do
    len <- CBOR.decodeListLen
    tag <- CBOR.decodeWord
    case (tag, len) of
        (0, 2) -> Delete <$> decodePreview keyPrism
        (1, 3) ->
            Insert
                <$> decodePreview keyPrism
                <*> decodePreview valuePrism
        _ -> fail "decodeOperation: invalid operation"

{- | Decode a whole byte string: the decoder must consume all of it.
Truncated and trailing bytes are both refused.
-}
decodeComplete
    :: (forall s. CBOR.Decoder s a)
    -> ByteString
    -> Maybe a
decodeComplete decoder bs =
    case CBOR.deserialiseFromBytes decoder (BL.fromStrict bs) of
        Right (rest, x) | BL.null rest -> Just x
        _ -> Nothing
