{-# LANGUAGE TemplateHaskell, FlexibleInstances, MultiParamTypeClasses, InstanceSigs #-}
module Types where

import Control.Lens (makeLenses, makePrisms, Field1(..), Field2(..), Lens')
import Data.Map (Map)
import Raylib.Types.Core (KeyboardKey, Vector2)
import Raylib.Types.Core.Textures (Texture)
import Linear (V2)

data Player = Player {
  _ppos :: Vector2,
  _uvel :: Vector2,
  _tvel :: Vector2,
  _air :: Bool
} deriving Show
makeLenses ''Player

data Enemy = Enemy {
  _epos :: Vector2,
  _evel :: Vector2,
  _euvel :: Vector2,
  _eflipt :: Int
} deriving Show
makeLenses ''Enemy

data Persistent = Persistent { 
  _ptex :: Texture,
  _etex :: Texture,
  _ktex :: Texture,
  _tiletex :: Map Char Texture
} deriving Show
makeLenses ''Persistent

data LevelData = LevelData {
  _player :: Player,
  _enemies :: [Enemy],
  _lvlnum :: Int,
  _keys :: [V2 Int],
  _chkpt :: Vector2
} deriving Show
makeLenses ''LevelData

data LoadData = LoadData {
  _ltiles :: [[Char]],
  _stpos :: (Int, Int)
} deriving Show
makeLenses ''LoadData
makePrisms ''LoadData

data Model =
  Level LevelData Persistent
  | Select Int Persistent
  | Main Persistent deriving Show
makePrisms ''Model

data Action =
  AStart
  | AEnd
  | AKey KeyboardKey

data Chlvl =
  Next
  | LevelsEnd
  | Continue

newtype Cursor = Cursor (V2 Int) deriving Show
makePrisms ''Cursor

data Field = Field Cursor (Map (Int, Int) Char) deriving Show
makeLenses ''Field
instance Field1 Field Field Cursor Cursor where
  _1 :: Lens' Field Cursor
  _1 f (Field a b) = fmap (`Field` b) (f a)
instance Field2 Field Field (Map (Int, Int) Char) (Map (Int, Int) Char) where
  _2 :: Lens' Field (Map (Int, Int) Char)
  _2 f (Field a b) = fmap (Field a) (f b)

data EdModel = EdModel {
  _field :: Field,
  _edttex :: Map Char Texture,
  _ctex :: Texture}
makeLenses ''EdModel

data Direction =
  Up
  | Down
  | Left'
  | Right'
  deriving (Bounded, Enum)
