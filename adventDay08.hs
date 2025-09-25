import Data.Char (isLetter)

------Part 1------

networkFormat :: [String] -> [(String,(String,String))]
networkFormat [] = []
networkFormat (x:xs) = (take 3 $ sift x,(take 3 $ drop 3 $ sift x,drop 6 $ sift x)) : networkFormat xs
    where sift = filter isLetter

pathFind :: String -> [(String,(String,String))] -> String -> Int -> Int
pathFind (i:is) nw key acc
    | key == "ZZZ" = acc
    | i == 'R' = pathFind is nw (snd $ snd $ head (filter (\(x,_) -> key == x) nw)) (acc + 1)
    | i == 'L' = pathFind is nw (fst $ snd $ head (filter (\(x,_) -> key == x) nw)) (acc + 1)

------Part 2------

pathFindLast :: String -> [(String,(String,String))] -> String -> Int -> Int
pathFindLast (i:is) nw key acc
    | last key == 'Z' = acc
    | i == 'R' = pathFindLast is nw (snd $ snd $ head (filter (\(x,_) -> key == x) nw)) (acc + 1)
    | i == 'L' = pathFindLast is nw (fst $ snd $ head (filter (\(x,_) -> key == x) nw)) (acc + 1)

multiPathFind :: String -> [(String,(String,String))] -> [String] -> Int
multiPathFind instructs netw keys = foldr lcm 1 $ multiPathFind' instructs netw keys
    where
        multiPathFind' _ _ [] = []
        multiPathFind' ins nw (k:ks) = pathFindLast ins nw k 0 : multiPathFind' ins nw ks

------Main------

main :: IO()
main = do
    file <- readFile "adventDay08.txt"
    let instructions = cycle $ head $ take 1 $ lines file
    let network = networkFormat $ drop 2 $ lines file
    let aList = map fst $ filter (\(x,_) -> last x == 'A') network
    print $ pathFind instructions network "AAA" 0
    print $ multiPathFind instructions network aList