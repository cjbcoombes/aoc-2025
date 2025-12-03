module Day2 where

import Utils
import Data.List.Split
import Debug.Trace

getInput :: IO [(String, String)]
getInput = do
    content <- readFile "app/day2/input.txt"
    let ranges = splitOn "," content
        nums = map ((\[a,b] -> (a, b)) . splitOn "-") ranges
    return nums

halve :: [a] -> ([a], [a])
halve s = (take l s, drop l s)
    where l = length s `div` 2

raise :: String -> Integer
raise s = let l = length s in
    if even l then
        let (x',y') = halve s; x = read x'; y = read y' in if y > x then x + 1 else x
    else
        10 ^ (l `div` 2)

lower :: String -> Integer
lower s = let l = length s in
    if even l then
        let (x',y') = halve s; x = read x'; y = read y' in if y < x then x - 1 else x
    else
        10 ^ (l `div` 2) - 1

solve1Item :: (String, String) -> Integer
solve1Item (s1, s2) = sum $ map (\x -> read $ show x ++ show x) [lo..hi]
    where hi = lower s2
          lo = raise s1

isRep :: String -> Bool
isRep s = any repWith [1..l]
    where l = length s
          repWith n = n * 2 <= l && l `mod` n == 0 && s == take l (cycle (take n s))

solve2Item :: (String, String) -> Int
solve2Item (lo, hi) = sum . filter (isRep . show) $ [lo'..hi']
    where lo' = read lo :: Int
          hi' = read hi :: Int

part1 :: IO ()
part1 = do
    getInput >>= print . sum . map solve1Item -- 
    -- getInput >>= print . map (\(a,b) -> (a,raise a, b, lower b))

part2 :: IO ()
part2 = do
    getInput >>= print . sum . map solve2Item