import Data.Char
import Data.List ( isInfixOf, stripPrefix )

numFilter :: String -> String
numFilter [] = []
numFilter (x:xs)
    | isLetter x = numFilter xs
    | otherwise = x : numFilter xs

numFirstLast :: String -> Int
numFirstLast [] = 0
numFirstLast list = read [head list, last list]

txtNumSum :: String -> Int
txtNumSum = sum . map (numFirstLast . numFilter) . lines

replace :: Eq a => [a] -> [a] -> [a] -> [a]
replace [] to xs = go xs
    where go [] = to
          go (x:xs) = to ++ x : go xs
replace from to xs | Just xs <- stripPrefix from xs = to ++ replace from to xs
replace from to (x:xs) = x : replace from to xs
replace from to [] = []

numReplace :: String -> String
numReplace list
    | "three" `isInfixOf` list = numReplace (replace "three" "t3e" list)
    | "four" `isInfixOf` list = numReplace (replace "four" "f4r" list)
    | "five" `isInfixOf` list = numReplace (replace "five" "f5e" list)
    | "six" `isInfixOf` list = numReplace (replace "six" "s6x" list)
    | "seven" `isInfixOf` list = numReplace (replace "seven" "s7n" list)
    | "nine" `isInfixOf` list = numReplace (replace "nine" "n9e" list)
    | "eight" `isInfixOf` list = numReplace (replace "eight" "e8t" list)
    | "two" `isInfixOf` list = numReplace  (replace "two" "t2o" list)
    | "one" `isInfixOf` list = numReplace (replace "one" "o1e" list)
    | otherwise = list

txtWordSum :: String -> Int 
txtWordSum = sum . map (numFirstLast . numFilter . numReplace) . lines

txtWordSum' :: String -> [String]
txtWordSum' = map numReplace . lines

main :: IO ()
main = do
    calibrationVals <- readFile "adventDay01.txt"
    print (txtNumSum calibrationVals)
    print (txtWordSum calibrationVals)