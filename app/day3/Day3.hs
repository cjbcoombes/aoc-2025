module Day3 where

import Utils
import Debug.Trace

getInput :: IO [[Int]]
getInput = do
    content <- readFile "app/day3/input.txt"
    return $ map (map (\c -> read [c])) (lines content)

solve1 :: [[Int]] -> Int
solve1 = sum . map joltage
    where joltage = joltage2
        --   joltage1 [a,b] = a * 10 + b
        --   joltage1 (x:xs) = max (joltage1 xs) (x * 10 + foldr max 0 xs)
          joltage2 = (\(a,b) -> a * 10 + b) . foldr acc (-1, -1)
          acc n (a, b)
            | a == -1 || b == -1 = (n, a)
            | n >= a = (n, max a b)
            | otherwise = (a, b)

solve2 :: Int -> [[Int]] -> Int
solve2 k = sum . map joltage
    where joltage = numify . foldr acc []
          numify = foldl (\acc n -> acc * 10 + n) 0
          acc n l
            | length l < k = n : l
            | otherwise = prop n l
          prop n [] = []
          prop n (x:xs)
            | n >= x = n:prop x xs
            | otherwise = x:xs


part1 :: IO ()
part1 = getInput >>= print . solve1

part2 :: IO ()
part2 = do
    getInput >>= print . solve2 12