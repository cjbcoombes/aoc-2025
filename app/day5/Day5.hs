module Day5 where

import Utils
import Debug.Trace
import Data.List.Split

getInput :: IO ([(Integer, Integer)], [Integer])
getInput = do
    content <- readFile "app/day5/input.txt"
    let [rs, ns] = splitOn [""] (lines content)
        rs' = map (mkRange . splitOn "-") rs
        mkRange [a, b] = (read a, read b) :: (Integer, Integer)
        ns' = map read ns :: [Integer]
    return (rs', ns')

solve1 :: ([(Integer, Integer)], [Integer]) -> Integer
solve1 (rs, ns) = foldr (\n acc -> if inAnyRange n then acc + 1 else acc) 0 ns
    where inAnyRange n = any (inRange n) rs
          inRange n (lo, hi) = lo <= n && n <= hi

joinRangeList :: (Integer, Integer) -> [(Integer, Integer)] -> [(Integer, Integer)]
joinRangeList r [] = [r]
joinRangeList (l,h) ((l',h'):xs)
    | h < l' = (l, h) : (l', h') : xs
    | h' < l = (l', h') : joinRangeList (l, h) xs
    | otherwise = joinRangeList (min l l', max h h') xs

solve2 :: ([(Integer, Integer)], [Integer]) -> Integer
solve2 (rs, _) = sum $ map rangeSize joinedRanges
    where joinedRanges = foldr joinRangeList [] rs
          rangeSize (a, b) = b - a + 1

part1 :: IO ()
part1 = getInput >>= print . solve1

part2 :: IO ()
part2 = getInput >>= print . solve2 -- . const ([(1, 1), (2, 10), (5, 7), (4, 5), (7, 20)], [])