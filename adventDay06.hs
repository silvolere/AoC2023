time :: [Int]
time = [38,67,76,73]
distance :: [Int]
distance = [234,1027,1157,1236]

newTime :: Double
newTime = 38677673
newDistance :: Double
newDistance = 234102711571236

------Part 1------

timeCombos :: [Int] -> [[Int]]
timeCombos xs = [[0..x] | x <- xs]

timeDistances :: [Int] -> [Int]
timeDistances xs = zipWith (*) xs (reverse xs)

timeDistMap :: [[Int]] -> [[Int]]
timeDistMap = map timeDistances

bestDistanceNums :: [Int] -> [[Int]] -> [Int]
bestDistanceNums [] _ = []
bestDistanceNums _ [] = []
bestDistanceNums (d:ds) (x:xs) = length (filter (>d) x):bestDistanceNums ds xs

bestDistProducts :: [Int] -> [Int] -> Int
bestDistProducts times dists = product $ bestDistanceNums dists (timeDistMap $ timeCombos times)

------Part 2 (too long)------

bestDistNum :: Ord a => a -> [a] -> Int
bestDistNum dists xs = length $ filter (>dists) xs

finalDist :: Int -> Int -> Int
finalDist dists times = bestDistNum dists (timeDistances [0..times])

------Part 2 (optimized)------

quadraticBest :: (Floating a,RealFrac a) => a -> a -> Int
quadraticBest time dist = ceiling $ (time - sqrt ((time * time) - (4 * dist))) / 2 + 0.001

optFinalDist :: (RealFrac a, Floating a) => a -> a -> Int
optFinalDist time dist = (round time - (2 * quadraticBest time dist)) + 1

------Main------

main :: IO ()
main = do
    print $ bestDistProducts time distance
    print $ optFinalDist newTime newDistance
