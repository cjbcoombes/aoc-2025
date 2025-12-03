module Template where

import Utils
import Debug.Trace

getInput :: IO String
getInput = do
    content <- readFile "app/day1/input.txt"
    return content

solve1 :: String -> String
solve1 s = s

solve2 :: String -> String
solve2 s = s

part1 :: IO ()
part1 = getInput >>= print . solve1

part2 :: IO ()
part2 = getInput >>= print . solve2