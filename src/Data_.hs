{-# LANGUAGE BlockArguments #-}
module Data_ where

import Types

import Linear
import Raylib.Types
import Data.Bifunctor
import Control.Lens

load :: [LoadData]
load =
  map (review _LoadData . first lines)
    [
      ("       1      \n\
       \1 11111111111 \n\
       \1 3           \n\
       \111111   11111\n\
       \          2   \n\
       \   111111111  ",
       (2, 2)),
      ("       1      \n\
       \1 11111111111 \n\
       \1         2   \n\
       \111111   11111\n\
       \          3   \n\
       \   111111111  ",
       (10, 4)),
      ("       1  2   \n\
       \1 11111111111 \n\
       \1         3   \n\
       \111111   11111\n\
       \              \n\
       \   111111111  ",
       (10, 2)),
      ("          3   \n\
       \1 11 11   111 \n\
       \    2  1      \n\
       \11  11  11   1\n\
       \              \n\
       \   11  1 11   ",
       (10, 0)),
      ("              \n\
       \              \n\
       \    3         \n\
       \11  11  11   1\n\
       \  1  1  1  21 \n\
       \   11  1 11   ",
       (4, 2)),
      ("       1      \n\
       \1 11111111211 \n\
       \1             \n\
       \1        11111\n\
       \1      45 3   \n\
       \11111111111111",
       (10, 4)),
      ("     2              \n\
      \14 64  6  46 4 6 4 61\n\
      \555555555555555555555\n\
      \        3            \n\
      \111111111111111111111",
      (8, 3)),
      ("           111 \n\
       \           1  1\n\
       \          1   1\n\
       \           1  1\n\
       \           1  1\n\
       \  1111111111  1\n\
       \      13     1 \n\
       \     211       \n\
       \   5 4 5       \n\
       \    111        ",
      (1+2+3+4-3+6-7+1-1+1, let x = 6 in x))
    ]

tiles :: [[[Char]]]
tiles = load & traversed %~ view (_LoadData._1)

playerRad, tilesLen, enemRad, playerVel, playerJump :: Num a => a
playerRad = 15
tilesLen = 50
enemRad = playerRad
playerVel = 7
playerJump = 20

keysint :: [Int]
keysint = concat [[0, 4, 5, 24, 25, 32, 39, 59, 61, 96],
  [44..57], [65..93], [256..269], [280..284], [290..301], [320..336], [340..348]]

restart :: Int -> Vector2 -> [Enemy] -> LevelData
restart lvlnum_ ppos_ enemies_ = LevelData {
  _player = Player {
    _ppos = ppos_,
    _uvel = V2 0 0,
    _tvel = V2 0 0,
    _air = True
  },
  _lvlnum = lvlnum_,
  _enemies = enemies_
}

restart' :: LevelData -> LevelData
restart' l = l
  & player %~
    (tvel .~ V2 0 0)
    . (uvel .~ V2 0 0)
    . (air .~ True)
