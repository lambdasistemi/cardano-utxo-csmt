{- |
Module      : Cardano.UTxOCSMT.Application.Database.Embed.Pair
Description : Run two chain-follower backends over one block stream

Generic: nothing here mentions UTxOs, trees or Cardano types. Candidate
for promotion to @chain-follower@ next to its @liftInit@; it stays in
this repository until then.
-}
module Cardano.UTxOCSMT.Application.Database.Embed.Pair
    ( pairInit
    )
where

import ChainFollower.Backend
    ( Following (..)
    , Init (..)
    , Restoring (..)
    )

{- | Pair two backends that share one transaction monad.

Both see the same block through the given projections. A block is
applied to the left backend first, then to the right one; the stored
inverse is the pair of both inverses and is undone right first, then
left. Phase transitions run on both, left first. The metadata stored
with a block is the left backend's.
-}
pairInit
    :: (Monad m, Monad t)
    => (block -> blockL)
    -> (block -> blockR)
    -> Init m t blockL invL meta
    -> Init m t blockR invR metaR
    -> Init m t block (invL, invR) meta
pairInit projectL projectR left right =
    Init
        { start = do
            l <- start left
            r <- start right
            pure (restoringOf l r)
        }
  where
    restoringOf l r =
        Restoring
            { restore = \block -> do
                l' <- restore l (projectL block)
                r' <- restore r (projectR block)
                pure (restoringOf l' r')
            , toFollowing = do
                l' <- toFollowing l
                r' <- toFollowing r
                pure (followingOf l' r')
            }
    followingOf l r =
        Following
            { follow = \block -> do
                (invL, meta, l') <- follow l (projectL block)
                (invR, _, r') <- follow r (projectR block)
                pure ((invL, invR), meta, followingOf l' r')
            , toRestoring = do
                l' <- toRestoring l
                r' <- toRestoring r
                pure (restoringOf l' r')
            , applyInverse = \(invL, invR) -> do
                applyInverse r invR
                applyInverse l invL
            }
