import Data.List (maximumBy)
import Data.Function (on)

------Part 1------

parseSeedData :: Int -> Int -> String -> [[Int]]
parseSeedData t d = map (map read . words) . take t . drop d . lines

mid :: [c] -> c
mid = head . tail

almanac :: [[Int]] -> [Int] -> [Int]
almanac _ [] = []
almanac mappings (x:xs) = convert x : almanac mappings xs
    where
        convert :: Int -> Int
        convert y
            | last (mapAccess y) + mid (mapAccess y) >= y = y + head (mapAccess y) - mid (mapAccess y)
            |                otherwise                    = y
        mapAccess :: Int -> [Int]
        mapAccess n = maximumBy (compare `on` mid) $ filter (\ms -> mid ms <= n) mappings

multiAlmanac :: [[Int]] -> [[Int]] -> [[Int]] -> [[Int]] -> [[Int]] -> [[Int]] -> [[Int]] -> [Int] -> Int
multiAlmanac i1 i2 i3 i4 i5 i6 i7 = minimum . almanac i7 . almanac i6 . almanac i5 . almanac i4 . almanac i3 . almanac i2 . almanac i1

------Part 2------

seedRangeParse :: [Int] -> [(Int,Int)]
seedRangeParse [] = []
seedRangeParse (x:xm:xs) = (x,x + xm - 1) : seedRangeParse xs



------Main------

main :: IO ()
main = do
    seedData <- readFile "adventDay05.txt"
    let seeds = map read $ words $ drop 7 $ head $ lines seedData :: [Int]
        seed2soil = parseSeedData 37 3 seedData
        soil2fert = parseSeedData 10 42 seedData
        fert2water = parseSeedData 36 54 seedData
        water2light = parseSeedData 46 92 seedData
        light2temp = parseSeedData 28 140 seedData
        temp2humid = parseSeedData 40 170 seedData
        humid2local = parseSeedData 42 212 seedData
    print $ multiAlmanac seed2soil soil2fert fert2water water2light light2temp temp2humid humid2local seeds

    let seedRanges = seedRangeParse seeds
    print seedRanges 
    --print $ multiAlmanac seed2soil soil2fert fert2water water2light light2temp temp2humid humid2local 