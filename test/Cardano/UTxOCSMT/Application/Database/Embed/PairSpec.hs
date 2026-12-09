{- | The pairing of two backends: order of effects, what is stored, what
each side receives. Both sides log into one list, so an order that is
wrong shows as a different list.
-}
module Cardano.UTxOCSMT.Application.Database.Embed.PairSpec
    ( spec
    )
where

import Cardano.UTxOCSMT.Application.Database.Embed.Pair (pairInit)
import ChainFollower.Backend
    ( Following (..)
    , Init (..)
    , Restoring (..)
    )
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Test.Hspec (Spec, describe, it, shouldBe)

{- | A backend over the plain IO monad. Its inverse is the number of
blocks it had followed, so a continuation that is not threaded shows.
-}
side
    :: IORef [String]
    -> String
    -> Init IO IO Int Int String
side logRef name = Init{start = pure (restoring 0)}
  where
    say line = modifyIORef logRef (<> [name <> ":" <> line])
    restoring n =
        Restoring
            { restore = \b -> do
                say ("restore " <> show b)
                pure (restoring (n + 1))
            , toFollowing = do
                say "toFollowing"
                pure (following n)
            }
    following n =
        Following
            { follow = \b -> do
                say ("follow " <> show b)
                pure (n, Just (name <> show b), following (n + 1))
            , toRestoring = do
                say "toRestoring"
                pure (restoring n)
            , applyInverse = \i -> say ("undo " <> show i)
            }

paired
    :: IORef [String]
    -> Init IO IO (Int, Int) (Int, Int) String
paired logRef =
    pairInit
        fst
        snd
        (side logRef "left")
        (side logRef "right")

spec :: Spec
spec = describe "pairInit" $ do
    it "gives each side its own part of the block, left first" $ do
        logRef <- newIORef []
        Restoring{restore} <- start (paired logRef)
        _ <- restore (1, 20)
        logged logRef
            ["left:restore 1", "right:restore 20"]
    it "transitions both sides, left first" $ do
        logRef <- newIORef []
        Restoring{toFollowing} <- start (paired logRef)
        _ <- toFollowing
        logged logRef
            ["left:toFollowing", "right:toFollowing"]
    it "pairs the inverses, keeps the left meta and threads both sides" $ do
        logRef <- newIORef []
        Restoring{toFollowing} <- start (paired logRef)
        Following{follow} <- toFollowing
        (inv1, meta1, next) <- follow (1, 20)
        let Following{follow = followNext} = next
        (inv2, meta2, _) <- followNext (2, 30)
        (inv1, meta1) `shouldBe` ((0, 0), Just "left1")
        (inv2, meta2) `shouldBe` ((1, 1), Just "left2")
    it "undoes the right side first, then the left" $ do
        logRef <- newIORef []
        Restoring{toFollowing} <- start (paired logRef)
        Following{applyInverse} <- toFollowing
        applyInverse (3, 4)
        logged logRef
            [ "left:toFollowing"
                       , "right:toFollowing"
                       , "right:undo 4"
                       , "left:undo 3"
                       ]
    it "transitions back on both sides, left first" $ do
        logRef <- newIORef []
        Restoring{toFollowing} <- start (paired logRef)
        Following{toRestoring} <- toFollowing
        _ <- toRestoring
        logged
            logRef
            [ "left:toFollowing"
            , "right:toFollowing"
            , "left:toRestoring"
            , "right:toRestoring"
            ]

logged :: IORef [String] -> [String] -> IO ()
logged logRef expected = readIORef logRef >>= (`shouldBe` expected)
