{-# LANGUAGE BlockArguments #-}
module Edit where

import Raylib.Types.Core
import Utils
import Raylib.Core
import Control.Monad

newtype Cursor = Cursor Vector2

main :: IO ()
main = do
  (_, k) <- untilM' (== KeyNull) getKeyPressed
  case k of
    KeyUp -> return ()
    KeyDown -> return ()
    KeyLeft -> return ()
    KeyRight -> return ()
    KeyZero -> return ()
    KeyOne -> return ()
    KeyTwo -> return ()
    KeyThree -> return ()
    KeyFour -> return ()
    KeyFive -> return ()
    KeySix -> return ()
    KeyP -> return ()
    _ -> return ()
  shouldClose <- windowShouldClose
  unless shouldClose main
