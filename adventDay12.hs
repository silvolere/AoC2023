import Data.List.Split (splitOn)
import Data.List (permutations,group,sort,singleton)
import Data.Char (isDigit)

------Part 1------

springGen :: String -> [String] -> [String]
springGen spr nums = simpleFilter (concat $ numReplace nums) $ permutations (replicate (length spr - sum (map read nums)) '.' ++ concat (numReplace nums))

numReplace :: [String] -> [String]
numReplace = replace "10" "j" . replace "11" "k" . replace "12" "l" . replace "13" "m" . replace "14" "n" . replace "15" "o"

isoNumReplace :: [String] -> [String]
isoNumReplace = replace "1" "#" . replace "2" "##" . replace "3" "###" . replace "4" "####" . replace "5" "#####"
     . replace "6" "######" . replace "7" "#######" . replace "8" "########" . replace "9" "#########"
     . replace "j" "##########" . replace "k" "###########" . replace "l" "############" . replace "m" "#############"
     . replace "n" "##############" . replace "o" "###############"

replace :: Eq t => t -> t -> [t] -> [t]
replace _ _ []  = []
replace n m (x:xs) = if x == n then m : replace n m xs else x : replace n m xs

isBigDigit :: Char -> Bool
isBigDigit x
    | isDigit x = True
    | x == 'j' || x == 'k' || x == 'l' || x == 'm' || x == 'n' || x == 'o' = True
    | otherwise = False

simpleFilter :: String -> [String] -> [String]
simpleFilter nums = orderFilter . repeatFilter
    where
        repeatFilter = map head . group . sort
        orderFilter = filter (\cs -> filter isBigDigit cs == nums)

springFilter :: String -> String -> [String] -> [String]
springFilter spr nums coms = (mismFilter . swapNums . adjFilter) coms
    where
        adjFilter = filter (\x -> length x == length (head coms)) . map adjFilter'
        adjFilter' [x] = [x]
        adjFilter' (x:xm:xs) = if isBigDigit xm && isBigDigit x then [] else x : adjFilter' (xm:xs)
        swapNums = map (concat . isoNumReplace . map singleton)
        mismFilter = filter (mismFilter' spr)
        mismFilter' [] _ = True
        mismFilter' (x:xs) (c:cs)
            | x == '?' = mismFilter' xs cs
            | x == c = mismFilter' xs cs
            | otherwise = False

arrangements :: [String] -> [[String]] -> [Int]
arrangements [] _ = []
arrangements (x:xs) (n:ns) = length (springFilter x (concat $ numReplace n) (springGen x n)) : arrangements xs ns

------Part 2------

------Main------

main :: IO ()
main = do
    springData <- readFile "adventDay12.txt"
    let springs = map (head . splitOn " ") $ lines springData
    let damageNums = map (splitOn "," . last . splitOn " ") $ lines springData
    print $ arrangements springs damageNums
    --print $ springFilter (springs !! 3) (concat $ numReplace (damageNums !! 3)) (springGen (springs !! 3) (damageNums !! 3))