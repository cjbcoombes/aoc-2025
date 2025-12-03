module Day1 where

import Utils
import Debug.Trace

getInput :: IO [Integer]
getInput = do
    content <- readFile "app/day1/input.txt"
    let tonum (c:n) = (if c == 'L' then -1 else 1) * read n
    return $ map tonum (lines content)

solve1 :: [Integer] -> Int
solve1 = count ((== 0) . (`mod` 100)) . scanl (+) 50

solve2 :: [Integer] -> Integer
solve2 l = sum . map rot $ zipped
    where q100 x = if x < 0 then (x - 99) `quot` 100 else x `quot` 100 -- could use `div` instead of `quot` ??
          loops = scanl (+) 50 l
          zipped = zip loops (drop 1 loops)
          rot (a,b) = if b < a then q100 (-b) - q100 (-a) else q100 b - q100 a
        --   rot (a,b) = abs (q100 a - q100 b) + (if b < a && (b `mod` 100) == 0 then 1 else 0) + (if b < a && (a `mod` 100) == 0 then -1 else 0)

part1 :: IO ()
part1 = getInput >>= print . solve1

part2 :: IO ()
part2 = getInput >>= print . solve2