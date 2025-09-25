import Data.List (transpose,sortBy,intercalate)
import Data.List.Split (splitOn)

------Part 1------

rotate90 :: [[a]] -> [[a]]
rotate90 = reverse . transpose

rotate270 :: [[a]] -> [[a]]
rotate270 = map reverse . transpose

rockSort :: [Char] -> [Char]
rockSort = intercalate "#" . map (sortBy rockCompare) . splitOn "#"
    where
        rockCompare 'O' '.' = LT
        rockCompare '.' 'O' = GT
        rockCompare '.' '.' = EQ
        rockCompare 'O' 'O' = EQ

rollCount :: [[Char]] -> Int
rollCount plat = sum $ zipWith (*) [1..length $ head plat] $ map (rockCount 0) $ rotate90 plat
    where
        rockCount acc [] = acc
        rockCount acc (y:ys) | y == 'O'  = rockCount (acc + 1) ys
                             | otherwise = rockCount acc ys

------Part 2------

rollCycle :: [[Char]] -> [[Char]]
rollCycle = rotate270 . map rockSort . rotate270 . map rockSort . rotate270 . map rockSort . rotate270 . map rockSort

cycleCheck :: [[Char]] -> [[[Char]]] -> Int -> [[Char]]
cycleCheck plat xs num
    | plat `elem` xs = remCycle plat (num `mod` getCLength plat xs 1)
    | otherwise = cycleCheck (rollCycle plat) (plat : xs) (num - 1)
    where
        getCLength p (y:ys) acc = if p == y then acc else getCLength p ys (acc + 1)
        remCycle p 0 = p
        remCycle p n = remCycle (rollCycle p) (n - 1)

spinCycle :: [[Char]] -> Int
spinCycle plat = rollCount $ cycleCheck plat [] 1000000000

------Main------

main :: IO ()
main = do
    platform <- readFile "adventDay14.txt"
    let parReflDish = rotate90 $ lines platform
    print $ rollCount $ map rockSort parReflDish
    print $ spinCycle parReflDish