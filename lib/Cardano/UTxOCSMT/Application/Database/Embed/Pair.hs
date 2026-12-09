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

import ChainFollower.Backend (Init)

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
pairInit _ _ _ _ = error "pairInit: not implemented"
