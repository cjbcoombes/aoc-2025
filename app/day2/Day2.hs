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

isDup :: String -> Bool
isDup s = repWith (l `div` 2)
    where l = length s
          repWith n = n * 2 == l && s == take l (cycle (take n s))

isRep :: String -> Bool
isRep s = any repWith [1..l]
    where l = length s
          repWith n = n * 2 <= l && l `mod` n == 0 && s == take l (cycle (take n s))

solveItem :: (String -> Bool) -> (String, String) -> Int
solveItem check (lo, hi) = sum . filter (check . show) $ [lo'..hi']
    where lo' = read lo :: Int
          hi' = read hi :: Int

part1 :: IO ()
part1 = do
    getInput >>= print . sum . map (solveItem isDup)

part2 :: IO ()
part2 = do
    getInput >>= print . sum . map (solveItem isRep)