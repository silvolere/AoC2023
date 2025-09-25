{-# LANGUAGE ParallelListComp #-}

import Data.Matrix

------ Part 1 ------

maxAndMin :: [(Char,Int)] -> [Int] -> [Int] -> ((Int,Int),(Int,Int))
maxAndMin [] row col = ((maximum row - minimum row + 1, maximum col - minimum col + 1),(-minimum row, -minimum col))
maxAndMin (d:ds) row col
    | fst d == 'R' = maxAndMin ds ((snd d + head row) : row) col
    | fst d == 'L' = maxAndMin ds ((-(snd d) + head row) : row) col
    | fst d == 'D' = maxAndMin ds row ((snd d + head col) : col)
    | fst d == 'U' = maxAndMin ds row ((-(snd d) + head col) : col)

digGenerate :: [(Char,Int)] -> ((Int,Int),(Int,Int)) -> Matrix Int
digGenerate dirs start = digGenerate' (uncurry zero (fst start)) dirs (snd start) -- check with larger matrix
  where
    digGenerate' mat [] curr = setElem 1 curr mat
    digGenerate' mat (d:ds) curr
        | fst curr < 0 = mat
        | fst d == 'R' = if snd d > 1
                         then digGenerate' (setElem 1 curr mat) ((fst d, snd d - 1):ds) curr --(setSnd curr 1)
                         else digGenerate' (setElem 1 curr mat) ds (setSnd curr 1)
        | fst d == 'L' = if snd d > 1
                         then digGenerate' (setElem 1 curr mat) ((fst d, snd d - 1):ds) curr --(setSnd curr (-1))
                         else digGenerate' (setElem 1 curr mat) ds (setSnd curr (-1))
        | fst d == 'D' = if snd d > 1
                         then digGenerate' (setElem 1 curr mat) ((fst d, snd d - 1):ds) curr --(setFst curr 1)
                         else digGenerate' (setElem 1 curr mat) ds (setFst curr 1)
        | fst d == 'U' = if snd d > 1
                         then digGenerate' (setElem 1 curr mat) ((fst d, snd d - 1):ds) curr --(setFst curr (-1))
                         else digGenerate' (setElem 1 curr mat) ds (setFst curr (-1))
    setFst (r, c) n = (r + n, c)
    setSnd (r, c) n = (r, c + n)

------ Part 2 ------

------ Main ------

main :: IO()
main = do
    input <- readFile "adventDay18.txt"
    let inputLines = lines input
    let directions = [ (d, l) | d <- map head inputLines | l <- map (read . reverse . drop 9. reverse . drop 2) inputLines] :: [(Char, Int)]
    let hexCodes = map (reverse . take 9 . reverse) inputLines
    print $ maxAndMin directions [0] [0]
    print $ digGenerate directions (maxAndMin directions [0] [0])