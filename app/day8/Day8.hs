{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Avoid reverse" #-}
module Day8 where

import Utils
import Debug.Trace
import Data.List.Split
import Data.List (sort)
import qualified Data.Map as M

newtype DSet a = DSet (M.Map a a)

instance Show a => Show (DSet a) where
    show (DSet m) = show m

dsetEmpty :: DSet a
dsetEmpty = DSet M.empty

dsetInsert :: Ord a => DSet a -> a -> DSet a
dsetInsert (DSet m) x = DSet $ M.insert x x m

dsetUnionFind :: Ord a => DSet a -> a -> (a, DSet a)
dsetUnionFind (DSet m) x =
    case m M.!? x of
        Nothing -> (x, DSet $ M.insert x x m)
        Just y | y == x -> (y, DSet m)
               | otherwise ->
                    let (z, DSet m') = dsetUnionFind (DSet m) y in
                    (z, DSet $ M.insert x z m')

dsetFind :: Ord a => DSet a -> a -> a
dsetFind d x = fst $ dsetUnionFind d x

dsetUnion :: Ord a => DSet a -> a -> a -> DSet a
dsetUnion d x y = DSet $ M.insert w z m'
    where (z, d') = dsetUnionFind d y
          (w, DSet m') = dsetUnionFind d' x

dsetInvert :: Ord a => DSet a -> M.Map a [a]
dsetInvert d@(DSet m) = M.foldrWithKey doInsert M.empty m
    where doInsert x y = M.insertWith (++) (dsetFind d y) [x]

getInput :: IO [(Int, Int, Int)]
getInput = do
    content <- readFile "app/day8/input.txt"
    return $ map ((\[x, y, z] -> (x, y, z)) . map read . splitOn ",") $ lines content

edgeSet :: [(Int, Int, Int)] -> [(Int, Int, Int)]
edgeSet pts = [ (dst a b, i, j) | (a, i) <- indexed, (b, j) <- indexed, i < j]
    where indexed = zip pts [0..]
          dst (x, y, z) (x', y', z') = (x - x')^2 + (y - y')^2 + (z - z')^2

solve1 :: [(Int, Int, Int)] -> Int
solve1 ps = product $ take 3 $ reverse $ sort $ map length $ M.elems m
    where top = sort $ edgeSet ps
          m = dsetInvert $ foldr (\(d, x, y) s -> dsetUnion s x y) dsetEmpty $ take 1000 top

solve2 :: [(Int, Int, Int)] -> Int
solve2 ps = x1 * x2
    where es = sort $ edgeSet ps
          n = length ps
          (i, j) = unionN (n - 1) dsetEmpty es
          (x1, _, _) = ps !! i
          (x2, _, _) = ps !! j

          unionN 0 s _ = (-1, -1)
          unionN _ s [] = (-1, -1)
          unionN n s ((d, x, y):xs)
            | dsetFind s x == dsetFind s y = unionN n s xs
            | n == 1 = (x, y)
            | otherwise = unionN (n - 1) (dsetUnion s x y) xs


part1 :: IO ()
part1 = getInput >>= print . solve1

part2 :: IO ()
part2 = getInput >>= print . solve2