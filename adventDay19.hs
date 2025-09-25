import Data.Char (isDigit)

------Part 1------

partParse :: String -> [(Char,Int)]
partParse part = []  




------Part 2------


------Main------

main :: IO ()
main = do
    workflowsAndParts <- readFile "adventDay19.txt"
    let workflows = take 523 $ lines workflowsAndParts
    let parts = drop 524 $ lines workflowsAndParts
    print 1