{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}

module Grid where

import Control.Monad.ST
import Data.Array.ST
import qualified Data.Array.Unboxed as U

type Pos = (Int, Int)

type Dir = (Int, Int)

data Grid a = Grid {arr :: U.UArray Pos a, bounds :: Pos}

data MGrid s a = MGrid { marr :: STUArray s Pos a, mbounds :: Pos}

instance Show (Grid Char) where
  show g = unlines (map (map (gridAt g)) (gridRange2D g))

-- instance Show (MGrid s Char) where
--   show g = 

gridRange :: Grid a -> [(Int, Int)]
gridRange (Grid _ (w, h)) = range ((0, 0), (w - 1, h - 1))

mgridRange :: MGrid s a -> [(Int, Int)]
mgridRange (MGrid _ (w, h)) = range ((0, 0), (w - 1, h - 1))

gridRange2D :: Grid a -> [[(Int, Int)]]
gridRange2D (Grid _ (w, h)) =
  [[(x, y) | x <- [0 .. w - 1]] | y <- [0 .. h - 1]]

mgridRange2D :: MGrid s a -> [[(Int, Int)]]
mgridRange2D (MGrid _ (w, h)) =
  [[(x, y) | x <- [0 .. w - 1]] | y <- [0 .. h - 1]]

gridAt :: (U.IArray U.UArray a) => Grid a -> Pos -> a
gridAt g (x, y) = arr g U.! (y, x)

mgridAt :: (MArray (STUArray s) a (ST s)) => MGrid s a -> Pos -> ST s a
mgridAt g (x, y) = readArray (marr g) (y, x)

mgridSet :: (MArray (STUArray s) a (ST s)) => MGrid s a -> Pos -> a -> ST s ()
mgridSet g (x, y) v = writeArray (marr g) (y, x) v

gridAtMaybe :: (U.IArray U.UArray a) => Grid a -> Pos -> Maybe a
gridAtMaybe g (x, y) = arr g U.!? (y, x)

mgridAtMaybe :: (MArray (STUArray s) a (ST s)) => MGrid s a -> Pos -> ST s (Maybe a)
mgridAtMaybe g (x, y) = do
  bnds <- getBounds (marr g)
  if inRange bnds (y, x) then
    Just <$> mgridAt g (x, y)
  else
    return Nothing

gridFromList :: (U.IArray U.UArray a) => [[a]] -> Grid a
gridFromList [] = error "Empty grid"
gridFromList ls = Grid (U.listArray ((0, 0), (h - 1, w - 1)) (concat ls)) (w, h)
  where
    (h, w) = (length ls, length (head ls))

mgridFromList :: (MArray (STUArray s) a (ST s)) => [[a]] -> ST s (MGrid s a)
mgridFromList [] = error "Empty Grid"
mgridFromList ls = MGrid <$> newListArray ((0, 0), (h - 1, w - 1)) (concat ls) <*> pure (w, h)
  where
    (h, w) = (length ls, length (head ls))

fl :: (b, a) -> (a, b)
fl (x, y) = (y, x)

up :: Dir
up = (0, -1)

down :: Dir
down = (0, 1)

left :: Dir
left = (-1, 0)

right :: Dir
right = (1, 0)

scale :: Dir -> Int -> Dir
scale (dx, dy) k = (k * dx, k * dy)

step :: Pos -> Dir -> Pos
step (x, y) (dx, dy) = (x + dx, y + dy)
