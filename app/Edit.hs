{-# LANGUAGE BlockArguments, RankNTypes, LexicalNegation, ViewPatterns #-}
module Edit (main) where

import Utils
import Types
import Data_ ( tilesLen )

import Raylib.Core
import Raylib.Core.Textures

import Raylib.Types
import Raylib.Util.Colors

import Control.Lens
import Control.Monad.State
import qualified Data.Map as M
import Data.Maybe (listToMaybe)
import Linear

tick :: StateT (Field, M.Map Char Texture) IO ()
tick = do
  k <- liftIO getKeyPressed
  case k ^? _DirKey of
    Just k' -> _1._1 %= moveCursor k'
    Nothing -> case isTile k of
      Just k' -> _1 %= putCursor k'
      Nothing -> return ()
  s <- get
  liftIO do
    beginDrawing
    clearBackground rayWhite
    w <- getScreenWidth
    h <- getScreenHeight
    let wh = fromIntegral <$> V2 w h
    beginMode2D (Camera2D
      -((* tilesLen) . fromIntegral <$> (s^._1._1._Cursor))
      ((/ -2) <$> wh) 0 1)
    view' s
    endMode2D
    endDrawing

isTile :: KeyboardKey -> Maybe Char
isTile k = case k of
  KeyNull -> Nothing -- just in case
  KeySpace -> Just ' '
  KeyZero -> Just ' '
  KeyOne -> Just '1'
  KeyTwo -> Just '2'
  KeyThree -> Just '3'
  KeyFour -> Just '4'
  KeyFive -> Just '5'
  KeySix -> Just '6'
  _ -> Nothing

init' :: Field
init' = Field (Cursor (V2 0 0)) (M.singleton (0, 0) '3')

main :: IO ()
main = do
  setTargetFPS 30
  window <- initWindow 1000 1000 "game"
  p <- startPersistent
  (x, _) <- execStateT (tilClose tick) (init', p)
  closeWindow (Just window)
  putStrLn ""
  putStrLn (maybe "aw shucks." show (toLoad x))

moveCursor :: Direction -> Cursor -> Cursor
moveCursor (review _DirVec -> v) (Cursor c) = Cursor (c + v)

putCursor :: Char -> Field -> Field
putCursor c f =
  let Cursor (V2 a b) = f^._1
  in f & _2 %~ M.insert (a, b) c

lookupKey :: Eq v => v -> M.Map k v -> [k]
lookupKey val = M.foldrWithKey go [] where
  go key value found =
    if value == val
    then key:found
    else found

toLoad :: Field -> Maybe LoadData
toLoad (Field _ g) = LoadData g'' <$> listToMaybe (lookupKey '3' g')
  where
    keys = M.keys g
    minx = minimum (map fst keys)
    miny = minimum (map snd keys)
    g' = M.mapKeys ((_1 -~ minx) . (_2 -~ miny)) g
    keys' = M.keys g'
    maxx = maximum (map fst keys')
    maxy = maximum (map snd keys')
    g'' = [[M.findWithDefault ' ' (r, c) g'
      | r <- [0..maxx]] | c <- [0..maxy]]

view' :: (Field, M.Map Char Texture) -> IO ()
view' (Field _ f, p) = do
  iforM_ f \(r, c) i' ->
    case M.lookup i' p of
      Just tex -> drawTextureV tex
        (fromIntegral . (* tilesLen) <$> V2 r c) white
      Nothing -> return ()
squaretex :: Int -> String -> (Image -> IO Image) -> IO Texture
squaretex l s f =
  loadImage ("./assets/" ++ s ++ ".png") >>= f >>=
  (\p -> imageResize p l l) >>=
  loadTextureFromImage

startPersistent :: IO (M.Map Char Texture)
startPersistent = do
  let square' = squaretex tilesLen
  let square = flip square' return
  img1 <- square "wall"
  img2 <- square "portal"
  img3 <- square "sportal"
  img4 <- square "enemy"
  img5 <- square' "wall" (`imageColorTint` red)
  img6 <- square' "enemy" imageFlipHorizontal
  return $ M.fromList
    [
      ('1', img1),
      ('2', img2),
      ('3', img3),
      ('4', img4),
      ('5', img5),
      ('6', img6)
    ]
