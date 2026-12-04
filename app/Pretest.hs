module Pretest (main) where

import Data_ (tiles)
import Lib (ixtiles)

main :: IO ()
main = mapM_ print
  [(level, index) |
  level <- [0..pred (length tiles)],
  (index, tile) <- ixtiles level,
  tile == '3']
