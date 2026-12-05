{-# LANGUAGE BlockArguments, LambdaCase, RankNTypes, LexicalNegation #-}
module Utils where

import Control.Monad
import Control.Monad.State
import Data.Bifunctor
import Data_
import Linear
import Raylib.Core
import Raylib.Types.Core
import Types
import Control.Applicative
import Data.Maybe
import Control.Lens

-- untilM :: Monad m => (a -> Bool) -> m a -> m a from: utility-ht
loopUntil :: (Monad m) => (a -> Bool) -> StateT s m a -> s -> m ([a], a)
loopUntil p m s = do
  (x, s') <- runStateT m s
  if p x then return ([], x) else first (x :) <$> loopUntil p m s'

-- from: split
-- chunksOf :: Int -> [e] -> [[e]]
-- chunksOf i ls = map (take i) (splitter ls (:) [])
--   where
--     splitter :: [e] -> ([e] -> a -> a) -> a -> a
--     splitter [] _ n = n
--     splitter l c n = l `c` splitter (drop i l) c n

-- also :: (a -> Bool) -> (a -> State s a) -> a -> State s [a]
untilM :: (Monad m) => (a -> Bool) -> (a -> m a) -> a -> m ([a], a)
untilM p m = loopUntil p (get >>= lift . m)

untilM' :: (Monad m) => (a -> Bool) -> m a -> m ([a], a)
untilM' p m = loopUntil p (lift m) ()

tee :: Monad m => m a -> (a -> m b) -> m a
tee x y = do
  r <- x
  y r
  return r

persistent :: Lens' Model Persistent
persistent = lens g s
  where
    g (Level _ p) = p
    g (Select _ p) = p
    g (Main p) = p
    s (Level ld _) p = Level ld p
    s (Select i _) p = Select i p
    s (Main _) p = Main p

enumPrism :: (Eq s, Bounded a, Enum a) => (a -> s) -> Prism' s a
enumPrism inject = prism' inject (`lookup` table)
  where
    table = [(inject b, b) | b <- [minBound..maxBound]]

_LevelData :: Traversal' Model LevelData
_LevelData = _Level . _1

_DirVec :: Prism' (V2 Int) Direction 
_DirVec = enumPrism \case
  Up -> V2 0 -1
  Down -> V2 0 1
  Left' -> V2 -1 0
  Right' -> V2 1 0

_DirKey :: Prism' KeyboardKey Direction 
_DirKey = enumPrism \case
  Up -> KeyUp
  Down -> KeyDown
  Left' -> KeyLeft
  Right' -> KeyRight

-- from: agda
liftMaybe :: Alternative f => Maybe a -> f a
liftMaybe = maybe empty pure

funcMaybe :: Maybe (a -> a) -> a -> a
funcMaybe = fromMaybe id

appMaybe :: Maybe p -> p -> p
appMaybe = flip fromMaybe

-- lesser utils

tilClose :: StateT m IO () -> StateT m IO ()
tilClose x = void $ untilM' id (x >> liftIO windowShouldClose)

getKeysPressed :: IO [KeyboardKey]
getKeysPressed = fst <$> untilM' (== KeyNull) getKeyPressed

getKeysDown :: IO [KeyboardKey]
getKeysDown = filterM isKeyDown (toEnum <$> keysint)

rectTo2V :: Rectangle -> (Vector2, Vector2)
rectTo2V (Rectangle x y w h) = (V2 x y, V2 (x + w) (y + h))

intToRect :: (Int, Int) -> Rectangle
intToRect z =
  let (x', y') = (both %~ fromIntegral . (* tilesLen)) z
  in Rectangle x' y' tilesLen tilesLen

rounded :: Vector2 -> Vector2
rounded p = (fromIntegral :: Int -> Float) . (* tilesLen) . (`div` tilesLen) . floor <$> p
