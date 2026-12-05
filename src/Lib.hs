{-# LANGUAGE BlockArguments, LexicalNegation, MultiWayIf, RecordWildCards #-}

module Lib where

import Data_
import Types
import Utils

import Raylib.Core.Textures as Texture (drawTextureV)
import Raylib.Core.Text (drawText, measureText)
import Raylib.Core.Shapes (checkCollisionRecs)

import Raylib.Types.Core (Rectangle (..), Vector2)
import Raylib.Types.Core.Textures as Textures (Texture)

import Raylib.Util.Colors (white, black, red)
import Raylib.Util.GUI (guiButton, guiSpinner)

import Control.Lens
  (Field1 (_1), Field2 (_2), Field3 (_3),
  (%~), (&), (.~), (^.), (^?!),
  itoList, traversed, ix)
import Control.Monad (forM_)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Linear (R1 (_x), R2 (_y), V2 (V2))
import Data.List ((!?))

-- draw

-- thanks to https://discord.com/users/1276891525451743295
drawtiles :: Int -> M.Map Char Texture -> IO ()
drawtiles l i = forM_ (ixtiles l) \((r, c), i') -> case M.lookup i' i of
  Just tex -> drawTextureV tex (fromIntegral . (* tilesLen) <$> V2 r c) white
  Nothing -> return () -- error $ "failed texture lookup: " ++ show (i', x, y)

drawplayer :: Vector2 -> Texture -> IO ()
drawplayer v i = drawTextureV i (v - pure playerRad) white

drawenems :: [Vector2] -> Texture -> IO ()
drawenems v' i = forM_ v' \v -> drawTextureV i (v - pure enemRad) red

drawgui :: Vector2 -> Int -> IO (Either Int Int)
drawgui (V2 w h) s = do
  (_, i) <- guiSpinner Rectangle {
    rectangle'x = 0,
    rectangle'y = 0,
    rectangle'width = w,
    rectangle'height = h / 2
  } Nothing s 0 (pred (length load)) True
  b <- guiButton Rectangle {
    rectangle'x = 0,
    rectangle'y = h / 2,
    rectangle'width = w,
    rectangle'height = h / 2
  } (Just "enter")
  return $ (if b then Right else Left) i

drawmain :: Vector2 -> IO Bool
drawmain (V2 w h) = do
  tw <- measureText "game" 240
  drawText "game" ((floor w `div` 2) - (tw `div` 2)) (floor h `div` 6) 240 black
  guiButton Rectangle {
    rectangle'x = 0,
    rectangle'y = h / 2,
    rectangle'width = w,
    rectangle'height = h / 2
  } (Just "start")

-- misc

move :: Int -> Player -> Player
move l Player {..} =
  Player {_ppos = p' + t', _uvel = V2 0 0, _tvel = t', _air = a'}
  where
    l' = [intToRect ca | (ca, d) <- ixtiles l, d == '1']
    t1 = (_uvel + V2 0 1 +) $ _tvel & _x %~ (* 0.7)
    (p', t', a') = foldr block (_ppos, t1, _air) l'

block :: Rectangle -> (Vector2, Vector2, Bool) -> (Vector2, Vector2, Bool)
block (Rectangle rx ry rw rh) t@(V2 px py, V2 tx ty, _) = (blockv . blockh) t
  where
    pr = playerRad
    -- thanks to https://discord.com/users/1276891525451743295
    blockv = if
      | not (px + pr > rx && px - pr < rx + rw) -> id
      | py + pr <= ry && py + ty + pr >= ry ->
        (_1._y .~ ry - pr) . (_2._y .~ 0) . (_3 .~ False)
      | py - pr >= ry + rh && py + ty - pr <= ry + rh ->
        (_1._y .~ ry + rh + pr) . (_2._y .~ 0)
      | otherwise -> id
    blockh = if
      | not (py + pr > ry && py - pr < ry + rh) -> id
      | px + pr <= rx && px + tx + pr >= rx ->
        (_1._x .~ rx - pr) . (_2._x .~ 0)
      | px - pr >= rx + rw && px + tx - pr <= rx + rw ->
        (_1._x .~ rx + rw + pr) . (_2._x .~ 0)
      | otherwise -> id

updenem :: Int -> Enemy -> Enemy -- very similar to move.
updenem l Enemy {..} =
  Enemy {_epos = p' + v', _evel = v', _euvel = v'', _eflipt = f}
  where
    l' = [intToRect ca | (ca, d) <- ixtiles l, d `elem` "15"]
    t1 = (_euvel + V2 0 1 +) $ _evel & _x %~ (* 0.7)
    (p', v', _) = foldr block (_epos, t1, False) l'
    flips = (v'^._x) == 0 && _eflipt == 0
    v'' = _euvel & if flips then _x %~ negate else id
    f = if flips then 5 else 0 `max` pred _eflipt 

inputted :: Model -> Model
inputted m@(Level (LevelData {..}) p) =
  case chlvl (_player^.ppos) _lvlnum of
    Continue -> m & _LevelData %~
      (player %~ move _lvlnum)
      . (enemies.traversed %~ updenem _lvlnum)
      . chkenems
    LevelsEnd -> Main p
    Next -> Level (tolevel (succ _lvlnum)) p
inputted m = m

chlvl :: Vector2 -> Int -> Chlvl
chlvl p l = if
  | not $ any ((== '2') . snd) at_blocks -> Continue
  | succ l >= length tiles -> LevelsEnd
  | otherwise -> Next
  where
    at_blocks = [b | b@(x, _) <- ixtiles l, (fst . rectTo2V . intToRect) x == rounded p]

tolevel :: Int -> LevelData
tolevel l = restart l (startPos l) (startEnems l)

chkenems :: LevelData -> LevelData
chkenems l = if any (chkenem (l^.player)) (l^.enemies) then tolevel (l^.lvlnum) else l

chkenem :: Player -> Enemy -> Bool
chkenem p' e' = checkCollisionRecs p e -- this doesn't check for velocity. a true one would be like block
  where
    p = let V2 px py = p'^.ppos in Rectangle px py pr pr
    e = let V2 ex ey = e'^.epos in Rectangle ex ey er er
    (pr, er) = (playerRad, enemRad)

startPos :: Int -> Vector2
startPos l = (+ pure (tilesLen / 2)) . fst . rectTo2V . intToRect
  $ (load^?!ix l.stpos) -- see comment on Data_.tiles

startEnems :: Int -> [Enemy]
startEnems l =
  [Enemy {_epos = x, _evel = pure 0, _euvel = V2 hvel 0, _eflipt = 0} |
  (ca, d) <- ixtiles l, d `elem` "46",
  let x = ((+ pure (tilesLen / 2)) . fst . rectTo2V . intToRect) ca,
  let hvel = if d == '6' then -5 else 5]

ixtiles :: Int -> [((Int, Int), Char)]
ixtiles l = [((c, a), d) |
  let row = fromMaybe [] (tiles !? l),
  (a, b) <- itoList row, -- a is column number
  (c, d) <- itoList b]
