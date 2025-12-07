module Day7 where

import Utils
import Debug.Trace
import qualified Data.Set as S
import qualified Data.MultiSet as M

getInput :: IO ((Int, Int), Int, S.Set (Int, Int))
getInput = do
    content <- readFile "app/day7/input.txt"
    let ls = lines content
        start = head $ [ (x, y) | (row, y) <- zip ls [0..], (val, x) <- zip row [0..], val == 'S']
        splits = S.fromList [ (x, y) | (row, y) <- zip ls [0..], (val, x) <- zip row [0..], val == '^']
    return (start, length ls, splits)

stepAndCount1 :: Int -> S.Set (Int, Int) -> S.Set (Int, Int) -> Int
stepAndCount1 ht tachs splits = if null flt then 0 else cnt + stepAndCount1 ht next splits
    where flt = [ (x, y+1) | (x,y) <- S.elems tachs, y <= ht ]
          cnt = count doesSplit flt
          next = S.fromList $ concatMap doSplit flt
          doesSplit = (`S.member` splits)
          doSplit (x, y) = if doesSplit (x,y) then [(x - 1, y), (x + 1, y)] else [(x, y)]
           

solve1 :: ((Int, Int), Int, S.Set (Int, Int)) -> Int
solve1 (start, ht, splits) = stepAndCount1 ht (S.singleton start) splits

stepAndCount2 :: Int -> M.MultiSet (Int, Int) -> S.Set (Int, Int) -> Int
stepAndCount2 ht tachs splits = if null flt then M.size tachs else stepAndCount2 ht next splits
    where flt = [ (x, y+1, n) | ((x, y), n) <- M.toOccurList tachs, y <= ht ]
          next = foldr (\(x, y, n) acc -> M.insertMany (x, y) n acc) M.empty $ concatMap doSplit flt
          doesSplit (x, y, n) = (x, y) `S.member` splits
          doSplit (x, y, n) = if doesSplit (x, y, n) then [(x - 1, y, n), (x + 1, y, n)] else [(x, y, n)]

solve2 :: ((Int, Int), Int, S.Set (Int, Int)) -> Int
solve2 (start, ht, splits) = stepAndCount2 ht (M.singleton start) splits

part1 :: IO ()
part1 = getInput >>= print . solve1

part2 :: IO ()
part2 = getInput >>= print . solve2