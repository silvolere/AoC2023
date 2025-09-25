import Data.Char (isDigit)
import Data.List (take,drop,isInfixOf)

------Part 1------

winningNums :: [String] -> [Int]
winningNums = map read . take 10 . drop 2

myNums :: [String] -> [Int]
myNums = map read . drop 13

sameNums :: [Int] -> [Int] -> [Int]
sameNums ws ms = filter (>=0) [if [m] `isInfixOf` ws then m else -1 | m <- ms]

sameNums' :: [String] -> [Int]
sameNums' list = sameNums (winningNums list) (myNums list)

points :: [Int] -> Int
points [] = 0
points list = 2 ^ (length list - 1)

ticketPoints :: [Char] -> Int
ticketPoints file = sum $ map (points . sameNums') list
    where list = map words $ lines file

------Part 2------

allMatchNums :: [[String]] -> [Int]
allMatchNums = map $ length . sameNums'

onesNums :: [Int] -> [(Int,Int)]
onesNums xs = [(x,1) | x <- xs]

increaseNext :: (Int,Int) -> [(Int, Int)] -> [(Int, Int)]
increaseNext _ [] = []
increaseNext (0,_) ((n,m):ys) = (n,m):ys
increaseNext (x,y) ((n,m):ys) = (n,m + y) : increaseNext (x-1,y) ys

increaseSuccessors :: [(Int, Int)] -> [(Int, Int)]
increaseSuccessors [] = []
increaseSuccessors ((x,y):xs) = (x,y) : increaseSuccessors (increaseNext (x,y) xs)

scratchNum :: [(Int,Int)] -> Int
scratchNum list = sum [snd x | x <- list]

totalScratches :: String -> Int
totalScratches file = scratchNum . increaseSuccessors . onesNums . allMatchNums $ list
    where list = map words $ lines file

------Main------

main :: IO ()
main = do
    scratchTickets <- readFile "adventDay04.txt"
    print $ ticketPoints scratchTickets --part 1
    print $ totalScratches scratchTickets --part 2