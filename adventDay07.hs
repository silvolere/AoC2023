import Data.Map (toList,fromListWith)
import Data.List (isInfixOf,isPrefixOf,sortBy)

data HandType a = HighCard a | OnePair a | TwoPair a | ThreeKind a |
    FullHouse a | FourKind a | FiveKind a
    deriving (Show, Eq, Ord)

------Part 1------

getBids :: [String] -> [Int]
getBids list = map read (getBids' list)
    where
        getBids' [] = []
        getBids' (x:y:xs) = y : getBids' xs

getHands :: [String] -> [String]
getHands [] = []
getHands (x:y:xs) = x : getHands xs

iterList :: String -> [Int]
iterList xs = [snd x | x <- charIter xs]
    where charIter xs = toList $ fromListWith (+) [(x, 1) | x <- xs]

replace :: (Eq a) => a -> a -> [a] -> [a]
replace _ _ []  = []
replace n m (x:xs) = if x == n then m : replace n m xs else x : replace n m xs

handVals :: String -> String
handVals = replace '2' 'a' . replace '3' 'b' . replace '4' 'c' . replace '5' 'd' .
    replace '6' 'e' . replace '7' 'f' . replace '8' 'g' . replace '9' 'h' .
    replace 'T' 'i' . replace 'J' 'j' . replace 'Q' 'k' . replace 'K' 'l' .
    replace 'A' 'm'

handTypeSort :: (String -> [Int]) -> [String] -> [HandType String]
handTypeSort _ [] = []
handTypeSort iter (x:xs)
    | [5] `isInfixOf` iter x = FiveKind x : handTypeSort iter xs
    | [4] `isInfixOf` iter x = FourKind x : handTypeSort iter xs
    | [3,2] `isInfixOf` iter x = FullHouse x : handTypeSort iter xs
    | [2,3] `isInfixOf` iter x = FullHouse x : handTypeSort iter xs
    | [3] `isInfixOf` iter x = ThreeKind x : handTypeSort iter xs
    | [1,2,2] `isInfixOf` iter x = TwoPair x : handTypeSort iter xs
    | [2,1,2] `isInfixOf` iter x = TwoPair x : handTypeSort iter xs
    | [2,2,1] `isInfixOf` iter x = TwoPair x : handTypeSort iter xs
    | [2] `isInfixOf` iter x = OnePair x : handTypeSort iter xs
    | otherwise = HighCard x : handTypeSort iter xs

handBidCombine :: ([String] -> [HandType String]) -> (String -> String) -> String -> [(HandType String, Int)]
handBidCombine sort vals list = handBidCombine'
    (sort $ map vals $ getHands $ words list) (getBids $ words list)
    where
        handBidCombine' _ [] = []
        handBidCombine' [] _ = []
        handBidCombine' (x:xs) (y:ys)  = (x,y) : handBidCombine' xs ys

handSort :: (Ord a, Ord b) => [(a,b)] -> [(a,b)]
handSort = sortBy (\(a,_) (b,_) -> compare a b)

winnings :: String -> Int
winnings = winnings' . handSort . handBidCombine (handTypeSort iterList) handVals
    where
        winnings' hands = sum $ zipWith (*) [snd hand | hand <- hands] [1..length hands]

------Part 2------

jokerFilter :: [(Char, b)] -> [(Char, b)]
jokerFilter = filter (\(a,_) -> a /= 'J') 

wildHandVals :: String -> String
wildHandVals = replace '2' 'a' . replace '3' 'b' . replace '4' 'c' . replace '5' 'd' .
    replace '6' 'e' . replace '7' 'f' . replace '8' 'g' . replace '9' 'h' .
    replace 'T' 'i' . replace 'Q' 'k' . replace 'K' 'l' . replace 'A' 'm'

wildIterList :: String -> [Int]
wildIterList xs = [snd x | x <- filter (\(a,_) -> a /= 'J') $ wildSum $ charIter xs]
    where charIter cs = toList $ fromListWith (+) [(c, 1) | c <- cs]

wildSum :: [(Char, Int)] -> [(Char, Int)]
wildSum ts
    | "J" `isInfixOf` map fst ts = wildSum' ts
    | otherwise = ts
    where
        wildSum' [] = []
        wildSum' [('J',5)] = [('m',5)]
        wildSum' ((a,b):ys)
            | (b == maximum (map snd $ jokerFilter ts)) && (a /= 'J') = (a,b + (snd . head . filter (\(n,_) -> 'J' == n)) ts) : ys
            | otherwise = (a,b) : wildSum' ys

wildWinnings :: String -> Int
wildWinnings = winnings' . handSort . handBidCombine (handTypeSort wildIterList) wildHandVals
    where
        winnings' hands = sum $ zipWith (*) [snd hand | hand <- hands] [1..length hands]

------Main------

main :: IO ()
main = do
    pokerHands <- readFile "adventDay07.txt"
    print $ winnings pokerHands
    print $ wildWinnings pokerHands