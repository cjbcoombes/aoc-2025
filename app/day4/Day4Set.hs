module Day4Set where

import Utils
import qualified Data.Set as S
import Debug.Trace


getInput :: IO (S.Set (Int, Int))
getInput = do
    content <- readFile "app/day4/input.txt"
    let assocs = concat $ zipWith (\y line -> zipWith (\x char -> ((x, y), char)) [0..] line) [0..] (lines content)
        set = S.fromList $ map fst $ filter ((== '@') . snd) assocs
    return set

nbrs :: (Int, Int) -> [(Int, Int)]
nbrs (x, y) = [ (x + dx, y + dy) | dx <- [-1, 0, 1], dy <- [-1, 0, 1]]

solve1 :: S.Set (Int, Int) -> Int
solve1 s = count checkPos $ S.elems s
    where checkPos p = count (`S.member` s) (nbrs p) <= 4

solve2 :: S.Set (Int, Int) -> Int
solve2 s =
    case iter s of
        (_, 0) -> 0
        (s', i) -> i + solve2 s'
    where iter s = S.fold step (s, 0) s
          step p (s, i)
            | count (`S.member` s) (nbrs p) <= 4 = (S.delete p s, i + 1)
            | otherwise = (s, i)

part1 :: IO ()
part1 = getInput >>= print . solve1

part2 :: IO ()
part2 = getInput >>= print . solve2