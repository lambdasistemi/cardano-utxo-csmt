{- |
Module      : Embed.Smoke.Transactions
Description : The embedder's own column: transactions by identifier

Everything in this module is written by the embedder and knows nothing
of the UTxO or asset trees: one column, a backend over that column
alone, and the serialization of its inverse.
-}
module Embed.Smoke.Transactions
    ( TransactionColumns (..)
    , TransactionBlock
    , TransactionInverse
    , transactionsBackend
    , transactionCodecs
    , transactionInversePrism
    , transactionFamilies
    , lookupTransaction
    )
where

import ChainFollower.Backend
    ( Following (..)
    , Init (..)
    , Restoring (..)
    )
import Codec.Serialise (deserialiseOrFail, serialise)
import Control.Lens (Prism', prism', type (:~:) (Refl))
import Control.Monad (forM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Database.KV.Transaction
    ( Codecs (..)
    , DMap
    , DSum ((:=>))
    , GCompare (..)
    , GEq (..)
    , GOrdering (..)
    , KV
    , Transaction
    , delete
    , fromList
    , insert
    , query
    )

-- | The embedder's columns.
data TransactionColumns x where
    -- | Transaction bytes by transaction identifier.
    TransactionsById
        :: TransactionColumns (KV ByteString ByteString)

instance GEq TransactionColumns where
    geq TransactionsById TransactionsById = Just Refl

instance GCompare TransactionColumns where
    gcompare TransactionsById TransactionsById = GEQ

-- | The transactions of a block: identifier and bytes.
type TransactionBlock = [(ByteString, ByteString)]

{- | What undoes a block: for each transaction, the bytes it replaced,
or nothing when it was new.
-}
type TransactionInverse = [(ByteString, Maybe ByteString)]

-- | Names of the column families of 'TransactionColumns'.
transactionFamilies :: [String]
transactionFamilies = ["transactions"]

-- | Serialization of the column's keys and values.
transactionCodecs :: DMap TransactionColumns Codecs
transactionCodecs =
    fromList
        [ TransactionsById
            :=> Codecs
                { keyCodec = prism' id Just
                , valueCodec = prism' id Just
                }
        ]

-- | Serialization of the inverse of a block.
transactionInversePrism :: Prism' ByteString TransactionInverse
transactionInversePrism =
    prism'
        (BL.toStrict . serialise)
        ( either (const Nothing) Just
            . deserialiseOrFail
            . BL.fromStrict
        )

-- | The transaction stored under an identifier.
lookupTransaction
    :: (Monad m)
    => ByteString
    -> Transaction m cf TransactionColumns op (Maybe ByteString)
lookupTransaction = query TransactionsById

{- | The backend over the embedder's column alone: restoration writes
without inverses, following records what each write replaced.
-}
transactionsBackend
    :: (Monad m)
    => Init
        m
        (Transaction m cf TransactionColumns op)
        TransactionBlock
        TransactionInverse
        ()
transactionsBackend = Init{start = pure restoring}
  where
    restoring =
        Restoring
            { restore = \block -> do
                forM_ block $ uncurry (insert TransactionsById)
                pure restoring
            , toFollowing = pure following
            }
    following =
        Following
            { follow = \block -> do
                inverse <- forM block $ \(txId, bytes) -> do
                    old <- query TransactionsById txId
                    insert TransactionsById txId bytes
                    pure (txId, old)
                pure (reverse inverse, Nothing, following)
            , toRestoring = pure restoring
            , applyInverse = \inverse ->
                forM_ inverse $ \(txId, old) ->
                    maybe
                        (delete TransactionsById txId)
                        (insert TransactionsById txId)
                        old
            }
