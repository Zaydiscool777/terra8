{-# LANGUAGE BlockArguments, LexicalNegation, RecordWildCards #-}

module Elm (init', tick, tilClose) where

import Data_
import Lib
import Types
import Utils

import Raylib.Core
import Raylib.Types.Core (KeyboardKey (..))
import Raylib.Util.Colors (lightGray, rayWhite, blue)
import Raylib.Core.Textures (imageResize, loadImage, loadTextureFromImage)
import Raylib.Types.Core.Camera (Camera2D (Camera2D))

import Linear (V2 (V2))
import Control.Lens ((%~), (&), (.~), (^.), (^?))
import Control.Monad.State (MonadIO (liftIO), MonadState (get, put), StateT)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Control.Monad ((>=>))
import Data.List ((!?))

startPersistent :: IO Persistent
startPersistent = do
  let squaretexture l = loadImage >=> (\p -> imageResize p l l) >=> loadTextureFromImage
  img0 <- squaretexture (playerRad * 2) "./assets/ball.png"
  img1 <- squaretexture tilesLen "./assets/wall.png"
  img2 <- squaretexture tilesLen "./assets/portal.png"
  img3 <- squaretexture tilesLen "./assets/sportal.png"
  return $ Persistent {
    _ptex = img0,
    _etex = img0,
    _tiletex = M.fromList
      [ ('1', img1),
        ('2', img2),
        ('3', img3)
      ]
  }

init' :: IO Model
init' = Main <$> startPersistent

tick :: StateT Model IO ()
tick = get >>= liftIO . (sub >=> view') >>= put

sub :: Model -> IO Model
sub i = do
  x <- getKeysDown
  let i1 = upd i AStart
  let i2 = foldr (flip upd . AKey) i1 x -- thanks to https://discord.com/users/1276891525451743295
  return $ upd i2 AEnd

upd :: Model -> Action -> Model
upd m AStart = m & _LevelData.player.uvel .~ pure 0
upd m (AKey KeyQ) = Select 0 (m^.persistent)
upd m (AKey KeyUp) = -- this one is questionable. can i move this to move?
  m
    & _LevelData.player.air .~ True
    & _LevelData.player.uvel %~ (+ V2 0 if fromMaybe False $ m^?_LevelData.player.air then 0 else -playerJump)
upd m (AKey KeyDown) = m & _LevelData.player.uvel %~ (+ V2 0 playerVel)
upd m (AKey KeyLeft) = m & _LevelData.player.uvel %~ (- V2 playerVel 0)
upd m (AKey KeyRight) = m & _LevelData.player.uvel %~ (+ V2 playerVel 0)
upd m (AKey KeyX) = Main (m ^. persistent)
upd m (AKey KeyR) = case m^?_LevelData.lvlnum of -- maybe use review(#) to shorten?
  Nothing -> m
  Just x -> Level (tolevel x) (m^.persistent)
upd m AEnd = inputted m
upd m _ = m

view' :: Model -> IO Model
view' m = do
  beginDrawing
  w <- getScreenWidth
  h <- getScreenHeight
  let wh = fromIntegral <$> V2 w h
  m' <- case m of
    Level (LevelData {..}) p -> do
      clearBackground rayWhite
      beginMode2D (Camera2D 
        -(_player^.ppos) ((/ -2) <$> wh)
        0 1)
      case tiles !? _lvlnum of
        Nothing -> return $ Main p
        Just _ -> do
          drawtiles _lvlnum (p^.tiletex)
          drawplayer (_player^.ppos) (p^.ptex)
          drawenems (map _epos _enemies) (p^.etex)
          return m
    Select i p -> do
      clearBackground lightGray
      x <- drawgui wh i
      return case x of
        Left i' -> Select i' p
        Right i' -> Level (tolevel i') p
    Main p -> do
      clearBackground blue
      x <- drawmain wh
      return if x then Level (tolevel 0) p else m
  endMode2D
  endDrawing -- presents frame to user
  return m'
