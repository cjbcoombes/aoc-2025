{-# LANGUAGE LambdaCase #-}
module Day4 where

import Utils
import Grid
import Debug.Trace
import Data.Array.ST ( Ix(range) )
import Control.Monad.ST
import Data.STRef
import Control.Monad

getInput1 :: IO (Grid Char)
getInput1 = do
    content <- readFile "app/day4/input.txt"
    return $ gridFromList $ lines content

getInput2 :: IO [[Char]]
getInput2 = do
    content <- readFile "app/day4/input.txt"
    return $ lines content

solve1 :: Grid Char -> Int
solve1 g = count checkPos $ gridRange g
    where checkPos p = isRoll p && count isRoll (nbrs p) <= 4
          nbrs p = map (step p) (range ((-1, -1), (1, 1)))
          isRoll p = gridAtMaybe g p == Just '@'

iter :: MGrid s Char -> ST s Int
iter g = do
    let coords = mgridRange g
    foldM folder 0 coords
    where folder i p = do
            r <- isRoll p
            if r then do
                ns <- length . filter id <$> mapM isRoll (nbrs p)
                if ns <= 4 then do
                    mgridSet g p '.'
                    return (i + 1)
                else
                    return i
            else
                return i
          nbrs p = map (step p) (range ((-1, -1), (1, 1)))
          isRoll p = (== Just '@') <$> mgridAtMaybe g p


solve2 :: [[Char]] -> Int
solve2 ls = runST $ do
    grid <- mgridFromList ls
    loop grid
    where loop g = iter g >>= (\case
            0 -> return 0
            i -> (+i) <$> loop g)

    -- (\case
    --             (_, 0) -> 0
    --             (g', i) -> (+i) <$> loop g')
            

part1 :: IO ()
part1 = getInput1 >>= print . solve1

part2 :: IO ()
part2 = do
    ls <- getInput2
    print $ solve2 ls