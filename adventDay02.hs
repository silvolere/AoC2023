import Data.List (isInfixOf)
import Data.Char (isNumber)

numFilter :: String -> String
numFilter [] = []
numFilter (x:xs)
    | isNumber x = x : numFilter xs
    | otherwise = numFilter xs

evensElm :: [a] -> [a]
evensElm  [] = []
evensElm [x] = [x]
evensElm (x:y:ys) = y : evensElm ys

oddsElm :: [a] -> [a]
oddsElm  [] = []
oddsElm [x] = [x]
oddsElm (x:y:ys) = x : oddsElm ys

combine :: [[a]] -> [[a]] -> [[a]]
combine = zipWith (++)

wordCombine :: [String] -> [String]
wordCombine [] = []
wordCombine list = combine (oddsElm list) (evensElm list)

valCheck :: String -> String
valCheck [] = []
valCheck string
    | "red" `isInfixOf` string = if read (numFilter string) <= 12
                                    then "t"
                                    else "f"
    | "green" `isInfixOf` string = if read (numFilter string) <= 13
                                    then "t"
                                    else "f"
    | "blue" `isInfixOf` string = if read (numFilter string) <= 14
                                    then "t"
                                    else "f"
    | otherwise = []

valCheckList :: [String] -> String
valCheckList = unwords . map valCheck

possibleSum :: String -> Int
possibleSum [] = 0
possibleSum list = if "f" `isInfixOf` valCheckList (wordCombine $ words list)
                    then 0
                    else read $ numFilter (head (wordCombine $ words list))

mapPosSum :: String -> Int
mapPosSum list = sum (map possibleSum (lines list))

colorValsR :: String -> [Int] -> [Int]
colorValsR [] _ = []
colorValsR list valsR
    | "red" `isInfixOf` list = read (numFilter list) : valsR
    | otherwise = []

colorListR :: String -> [Int]
colorListR list = colorValsR list []

colorValsG :: String -> [Int] -> [Int]
colorValsG [] _ = []
colorValsG list valsG
    | "green" `isInfixOf` list = read (numFilter list) : valsG
    | otherwise = []

colorListG :: String -> [Int]
colorListG list = colorValsG list []

colorValsB :: String -> [Int] -> [Int]
colorValsB [] _ = []
colorValsB list valsB
    | "blue" `isInfixOf` list = read (numFilter list) : valsB
    | otherwise = []

colorListB :: String -> [Int]
colorListB list = colorValsB list []

powers :: String -> [Int]
powers [] = []
powers list = maximum optFormatR ++ maximum optFormatG ++ maximum optFormatB
    where optFormatR = map colorListR (wordCombine $ words list)
          optFormatG = map colorListG (wordCombine $ words list)
          optFormatB = map colorListB (wordCombine $ words list)

powerSumMap :: String -> Int
powerSumMap list = sum (map (product . powers) (lines list))

main :: IO ()
main = do
    gameResults <- readFile "adventDay02.txt"
    print (mapPosSum gameResults)
    print (powerSumMap gameResults)