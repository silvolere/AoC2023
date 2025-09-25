import Data.Char (ord,isLetter)
import Data.List (sortBy)

------Part 1------

hashAlg :: Int -> String -> Int
hashAlg n [] = n
hashAlg acc (x:xs) = hashAlg (((acc + ord x) * 17) `mod` 256) xs

replace :: Eq a => a -> a -> [a] -> [a]
replace a b = map $ \c -> if c == a then b else c

hashParse :: String -> Int
hashParse list = sum $ map (hashAlg 0) (words (replace ',' ' ' list))

------Part 2------

labelParse :: String -> String
labelParse (x:xs)
    | isLetter x = x : labelParse xs
    | otherwise = []

lensOrganize :: [String] -> [(String,String)]
lensOrganize xs = [(labelParse x, check $ go x) | x <- xs]
    where
        go x = drop (length (labelParse x)) x
        check x = if head x == '=' then drop 1 x else x

setup :: [Char] -> [(String, String)]
setup = lensOrganize . words . replace ',' ' '

boxOrder :: [(String,String)] -> [(String,String)]
boxOrder = sortBy (\(a,_) (b,_) -> compare (hashAlg 0 a) (hashAlg 0 b))

boxReduce :: [(String, String)] -> [(String,String)] -> [(String, String)]
boxReduce acclist [] = acclist
boxReduce acclist ((a0,b0):xs)
    | b0 == "-" = boxReduce (filter (\(a,_) -> a0 /= a) acclist) xs
    | otherwise = if a0 `elem` map fst acclist
                  then boxReduce (hashReplace (a0,b0) acclist) xs
                  else boxReduce (acclist ++ [(a0,b0)]) xs
    where hashReplace (a,b) = map $ \(c,d) -> if a == c then (a,b) else (c,d)

boxHashGroup :: [(String,String)] -> [[(String,String)]]
boxHashGroup [] = []
boxHashGroup list@((a0,_):xs) = takeWhile (\(a,_) -> hashAlg 0 a == hashAlg 0 a0) list
    : boxHashGroup (dropWhile (\(a,_) -> hashAlg 0 a == hashAlg 0 a0) list)

focusPower :: Int -> [(String,String)] -> Int
focusPower _ [] = 0
focusPower acc ((a,b):xs) = ((1 + hashAlg 0 a) * acc * read b) + focusPower (acc + 1) xs

totalPower :: String -> Int
totalPower = sum . map (focusPower 1 . boxReduce []) . boxHashGroup . boxOrder . setup 

------Main------

main :: IO ()
main = do
    lensVals <- readFile "adventDay15.txt"
    print $ hashParse lensVals
    print $ totalPower lensVals