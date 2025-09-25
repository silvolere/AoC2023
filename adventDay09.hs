
------Part 1------

diffs :: [Int] -> [Int]
diffs [_] = []
diffs (x:xm:xs) = (xm - x) : diffs (xm:xs)

extrapolate :: ([Int],[Int]) -> ([Int],[Int])
extrapolate (lastVals,list)
    | sum list == 0 = (lastVals,list)
    | otherwise = extrapolate (last list:lastVals,diffs list)

xtrpls :: [Int] -> Int
xtrpls list = sum $ fst $ extrapolate ([],list)

xtrplSum :: String -> Int
xtrplSum = sum . map (xtrpls . map read . words) . lines

------Part 2------

backExtrapolate :: ([Int],[Int]) -> ([Int],[Int])
backExtrapolate (headVals,list)
    | sum list == 0 = (headVals,list)
    | otherwise = backExtrapolate (head list:headVals,diffs list)

backXtrpls :: [Int] -> Int
backXtrpls list = foldr1 (-) $ reverse $ fst $ backExtrapolate ([],list)

backXtrplSum :: String -> Int
backXtrplSum = sum . map (backXtrpls . map read . words) . lines

------Main------

main :: IO ()
main = do
    oasisVals <- readFile "adventDay09.txt"
    print $ xtrplSum oasisVals
    print $ backXtrplSum oasisVals