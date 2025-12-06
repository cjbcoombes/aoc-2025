module Day6 where

import Utils
import Debug.Trace
import Data.List (zipWith4)
import Text.Read (readMaybe)

getInput1 :: IO ([[Int]], [String])
getInput1 = do
    content <- readFile "app/day6/input.txt"
    let things = map words $ lines content
    return (map (map read) (init things), last things)

getInput2 :: IO [([Int], Char)]
getInput2 = do
    content <- readFile "app/day6/input.txt"
    let things = lines content
    return $ procInput (init things) (last things) []

procInput :: [String] -> String -> [([Int], Char)] -> [([Int], Char)]
procInput _ [] acc = acc
procInput ss (o:os) acc = procInput (map tail ss) os $ 
    case (o, num) of
        (' ', Just n) -> let (a,b) = head acc in (n:a, b):tail acc
        (op, Just n) -> ([n], op):acc
        (_, Nothing) -> acc
    where firsts = map head ss
          num = readMaybe firsts :: Maybe Int
          
solve1 :: ([[Int]], [String]) -> Int
solve1 (_, []) = 0
solve1 (ns, o:os) = f (map head ns) + solve1 (map (drop 1) ns, os)
    where f = if o == "*" then product else sum

solve2 :: [([Int], Char)] -> Int
solve2 = sum . map go
    where go (l, '*') = product l
          go (l, _) = sum l

part1 :: IO ()
part1 = getInput1 >>= print . solve1

part2 :: IO ()
part2 = getInput2 >>= print . solve2