import Data.Char (isSymbol,isDigit)
import Data.List (isInfixOf,groupBy,intersect)
import Data.Array (Ix,assocs,listArray,Array)

type Index = (Int,Int)
type Assoc = (Index,Char)
type NumAssoc = ([Index],String)

------Part 1------

isPartSymbol :: Char -> Bool
isPartSymbol a
    | isSymbol a = True
    | a == '-' = True
    | a == '#' = True
    | a == '*' = True
    | a == '%' = True
    | a == '@' = True
    | a == '/' = True
    | a == '&' = True
    | otherwise = False

filterNumArray :: Array Index Char -> [[Assoc]]
filterNumArray arr = map pure $ filter (\(_,e) -> isDigit e) $ assocs arr

filterSymbolArray :: Array Index Char -> [Assoc]
filterSymbolArray arr = filter (\(_,e) -> isPartSymbol e) $ assocs arr

numGroup1 :: [[Assoc]] -> [[Assoc]]
numGroup1 [x,xm] = if (succ . snd . fst . last) x == (snd . fst . last) xm then [x ++ xm] else [xm]
numGroup1 (x:xm:xs) = if (succ . snd . fst . last) x == (snd . fst . last) xm
                    then numGroup1 ((x ++ xm):xs)
                    else x : numGroup1 (xm:xs)

numGroup2 :: [Assoc] -> NumAssoc
numGroup2 [(i1,e1)] = ([i1],[e1])
numGroup2 [(i1,e1),(i2,e2)] = ([i1,i2],[e1,e2])
numGroup2 [(i1,e1),(i2,e2),(i3,e3)] = ([i1,i2,i3],[e1,e2,e3])

genAdjacents :: [Assoc] -> [Index]
genAdjacents [] = []
genAdjacents (((r,c),_):xs) = (r - 1,c):(r - 1,c - 1):(r,c - 1):(r + 1,c - 1):
    (r + 1,c):(r + 1,c + 1):(r,c + 1):(r - 1,c + 1):genAdjacents xs

validNums :: [NumAssoc] -> [Index] -> Int -> Int
validNums [] _ acc = acc
validNums ((rcs,e):as) ixs acc = if ixs `intersect` rcs /= []
                                then validNums as ixs (acc + read e)
                                else validNums as ixs acc

partNumSum :: Array Index Char -> Int
partNumSum arr = validNums (map numGroup2 $ numGroup1 $ filterNumArray arr) (genAdjacents $ filterSymbolArray arr) 0

------Part 2------

filterStarArray :: Array Index Char -> [Assoc]
filterStarArray arr = filter (\(_,e) -> e == '*') $ assocs arr

genAdjacent1 :: Index -> [Index]
genAdjacent1 (r,c) = [(r - 1,c),(r - 1,c - 1),(r,c - 1),
    (r + 1,c - 1),(r + 1,c),(r + 1,c + 1),(r,c + 1),(r - 1,c + 1)]

getGears :: [NumAssoc] -> Index -> [Int]
getGears nums i = map (read . snd) (filter (\(ix,_) -> ix `intersect` genAdjacent1 i /= []) nums)

gearRatios :: [NumAssoc] -> [Index] -> Int -> Int
gearRatios _ [] acc = acc
gearRatios nums (i:is) acc
    | length (getGears nums i) == 2 = gearRatios nums is (acc + product (getGears nums i))
    | otherwise = gearRatios nums is acc

gearRatiosTotal :: Array Index Char -> Int
gearRatiosTotal arr = gearRatios (map numGroup2 $ numGroup1 $ filterNumArray arr) (map fst $ filterStarArray arr) 0

------Main------

main :: IO ()
main = do
    engineSchem <- readFile "adventDay03.txt"
    let engineArray = listArray ((1,1),(140,140)) (filter (/= '\n') engineSchem)
    print $ partNumSum engineArray
    print $ gearRatiosTotal engineArray