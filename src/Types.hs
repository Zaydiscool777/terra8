{-# LANGUAGE TemplateHaskell #-}
module Types where

import Control.Lens (makeLenses, makePrisms)
import Data.Map (Map)
import Raylib.Types.Core (KeyboardKey, Vector2)
import Raylib.Types.Core.Textures (Texture)

data Player = Player {
  _ppos :: Vector2,
  _uvel :: Vector2,
  _tvel :: Vector2,
  _air :: Bool
}
makeLenses ''Player

data Enemy = Enemy {
  _epos :: Vector2,
  _evel :: Vector2,
  _euvel :: Vector2,
  _eflipt :: Int
}
makeLenses ''Enemy

data Persistent = Persistent { 
  _ptex :: Texture,
  _etex :: Texture,
  _tiletex :: Map Char Texture
}
makeLenses ''Persistent

data LevelData = LevelData {
  _player :: Player,
  _enemies :: [Enemy],
  _lvlnum :: Int
}
makeLenses ''LevelData

data LoadData = LoadData {
  _ltiles :: [[Char]],
  _stpos :: (Int, Int)
}
makeLenses ''LoadData
makePrisms ''LoadData

data Model =
  Level LevelData Persistent
  | Select Persistent
  | Main Persistent
makePrisms ''Model

data Action =
  AStart
  | AEnd
  | AKey KeyboardKey

data Chlvl =
  Next
  | LevelsEnd
  | Continue
