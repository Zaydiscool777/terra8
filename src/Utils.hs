module Utils where

import Control.Monad (filterM, void)
import Control.Monad.State
  ( MonadIO (liftIO),
    MonadState (get),
    MonadTrans (lift),
    StateT (runStateT),
  )
import Data.Bifunctor (first)
import Data_
import Linear (V2 (V2))
import Raylib.Core (isKeyDown, windowShouldClose, getKeyPressed)
import Raylib.Types.Core
  ( KeyboardKey (..),
    Rectangle (Rectangle),
    Vector2,
  )
import Types
import Control.Applicative (Alternative (..))
import Data.Maybe (fromMaybe)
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

persistent :: Lens' Model Persistent
persistent = lens g s
  where
    g (Level _ p) = p
    g (Select p) = p
    g (Main p) = p
    s (Level ld _) p = Level ld p
    s (Select _) p = Select p
    s (Main _) p = Main p

_LevelData :: Traversal' Model LevelData
_LevelData = _Level . _1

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
