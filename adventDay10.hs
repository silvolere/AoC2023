import Data.Array.IArray (Ix,Array,listArray,(!),elems)
import Data.Array.IO (IOArray,writeArray,newArray,readArray,freeze)

data Direction = N | S | E | W
    deriving (Show,Eq)

------Part 1------

pathCount :: (Ix a,Num a) => Array (a,a) Char -> (a,a) -> Direction -> Int -> Int
pathCount arr (r,c) dir acc
    | (arr!(r,c) == 'S') && (acc > 1) = acc `div` 2
    | ((arr!(r,c) == 'S') || (arr!(r,c) == '-')) && (dir == E) = pathCount arr (r,c + 1) E (acc + 1)
    | (arr!(r,c) == '-') && (dir == W) = pathCount arr (r,c - 1) W (acc + 1)
    | (arr!(r,c) == '|') && (dir == N) = pathCount arr (r - 1,c) N (acc + 1)
    | (arr!(r,c) == '|') && (dir == S) = pathCount arr (r + 1,c) S (acc + 1)
    | (arr!(r,c) == 'J') && (dir == E) = pathCount arr (r - 1,c) N (acc + 1)
    | (arr!(r,c) == 'J') && (dir == S) = pathCount arr (r,c - 1) W (acc + 1)
    | (arr!(r,c) == '7') && (dir == N) = pathCount arr (r,c - 1) W (acc + 1)
    | (arr!(r,c) == '7') && (dir == E) = pathCount arr (r + 1,c) S (acc + 1)
    | (arr!(r,c) == 'F') && (dir == W) = pathCount arr (r + 1,c) S (acc + 1)
    | (arr!(r,c) == 'F') && (dir == N) = pathCount arr (r,c + 1) E (acc + 1)
    | (arr!(r,c) == 'L') && (dir == S) = pathCount arr (r,c + 1) E (acc + 1)
    | (arr!(r,c) == 'L') && (dir == W) = pathCount arr (r - 1,c) N (acc + 1)

------Part 2------

pipeTrace :: Array (Int,Int) Char -> IOArray (Int,Int) Char -> (Int,Int) -> Direction -> Int -> IO ()
pipeTrace arr iarr (r,c) dir check
    | (arr!(r,c) == 'S') && (check == 1) = return ()
    | ((arr!(r,c) == 'S') || (arr!(r,c) == '-')) && (dir == E) = ioWrite >> pipeTrace arr iarr (r,c + 1) E 1
    | (arr!(r,c) == '-') && (dir == W) = ioWrite >> pipeTrace arr iarr (r,c - 1) W 1
    | (arr!(r,c) == '|') && (dir == N) = ioWrite >> pipeTrace arr iarr (r - 1,c) N 1
    | (arr!(r,c) == '|') && (dir == S) = ioWrite >> pipeTrace arr iarr (r + 1,c) S 1
    | (arr!(r,c) == 'J') && (dir == E) = ioWrite >> pipeTrace arr iarr (r - 1,c) N 1
    | (arr!(r,c) == 'J') && (dir == S) = ioWrite >> pipeTrace arr iarr (r,c - 1) W 1
    | (arr!(r,c) == '7') && (dir == N) = ioWrite >> pipeTrace arr iarr (r,c - 1) W 1
    | (arr!(r,c) == '7') && (dir == E) = ioWrite >> pipeTrace arr iarr (r + 1,c) S 1
    | (arr!(r,c) == 'F') && (dir == W) = ioWrite >> pipeTrace arr iarr (r + 1,c) S 1
    | (arr!(r,c) == 'F') && (dir == N) = ioWrite >> pipeTrace arr iarr (r,c + 1) E 1
    | (arr!(r,c) == 'L') && (dir == S) = ioWrite >> pipeTrace arr iarr (r,c + 1) E 1
    | (arr!(r,c) == 'L') && (dir == W) = ioWrite >> pipeTrace arr iarr (r - 1,c) N 1
    where ioWrite = writeArray iarr (r,c) (arr!(r,c))

loopFormat :: Array (Int,Int) e -> [[e]]
loopFormat = loopFormat' . elems
    where
        loopFormat' [] = []
        loopFormat' xs = take 140 xs : loopFormat' (drop 140 xs)

evenOddCount :: String -> Int
evenOddCount xs = evenOddCount' xs 0 0
    where
        evenOddCount' [] _ acc = acc
        evenOddCount' (y:ys) lcount acc
            | (y == '.') && even lcount = evenOddCount' ys lcount acc
            | (y == '.') && odd lcount = evenOddCount' ys lcount (acc + 1)
            | y == '|' = evenOddCount' ys (lcount + 1) acc
            | y == 'F' = evenOddCountF ys lcount acc
            | y == 'L' = evenOddCountL ys lcount acc
        evenOddCountL (l:ls) lcount acc
            | l == 'J' = evenOddCount' ls lcount acc
            | l == '7' = evenOddCount' ls (lcount + 1) acc
            | otherwise = evenOddCountL ls lcount acc
        evenOddCountF (f:fs) lcount acc
            | f == '7' = evenOddCount' fs lcount acc
            | f == 'J' = evenOddCount' fs (lcount + 1) acc
            | otherwise = evenOddCountF fs lcount acc

getLoopTiles :: Array (Int,Int) Char -> Int
getLoopTiles = sum . map evenOddCount . loopFormat

------Main------

main :: IO()
main = do
    pipeData <- readFile "adventDay10.txt"
    let pipeArray = listArray ((1,1),(140,140)) (filter (/= '\n') pipeData)
    print $ pathCount pipeArray (87,90) E 1

    loopPipeCopy <- newArray ((1,1),(140,140)) '.' :: IO (IOArray (Int,Int) Char)
    pipeTrace pipeArray loopPipeCopy (87,90) E 0
    loopPipeArray <- freeze loopPipeCopy :: IO (Array (Int,Int) Char)
    print $ getLoopTiles loopPipeArray