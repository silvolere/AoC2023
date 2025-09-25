import Data.Matrix
    ( extendTo,
      fromList,
      fromLists,
      getCol,
      getRow,
      joinBlocks,
      splitBlocks,
      toList,
      Matrix(..) )
import qualified Data.Vector as V (replicate)
import Data.Array ( Ix, assocs, listArray, Array )

------Part 1------

expandCols :: Matrix Char -> Matrix Char --very suboptimal
expandCols mat = expandCols' [1..ncols mat] mat
    where
    expandCols' [] mat = mat
    expandCols' (c:cs) mat
        | getCol c mat == V.replicate (nrows mat) '.' = expandCols' ((\xs -> if xs /= []
            then xs ++ [1 + last xs] else []) $ tail cs) (joinBlocks $ (\c (tl,tr,bl,br) ->
            (extendTo '.' 0 (c + 1) tl,tr,extendTo '.' 0 (c + 1) bl,br)) c $ splitBlocks 1 c mat)
        | otherwise = expandCols' cs mat

expandRows :: Matrix Char -> Matrix Char
expandRows mat = expandRows' [1..nrows mat] mat
    where
    expandRows' [] mat = mat
    expandRows' (r:rs) mat
        | getRow r mat == V.replicate (ncols mat) '.' = expandRows' ((\xs -> if xs /= []
            then xs ++ [1 + last xs] else []) $ tail rs) (joinBlocks $ (\r (tl,tr,bl,br) ->
            (extendTo '.' (r + 1) 0 tl,extendTo '.' (r + 1) 0 tr,bl,br)) r $ splitBlocks r 1 mat)
        | otherwise = expandRows' rs mat

mat2arr :: Matrix a -> Array (Int,Int) a
mat2arr mat = listArray ((1,1),(nrows mat,ncols mat)) $ toList mat

numAssocs :: Ix i => Array i Char -> [i]
numAssocs = map fst . filter (\(_,e) -> e == '#') . assocs

galaxyDists :: [(Int,Int)] -> Int
galaxyDists gals = sum $ map (uncurry distance) $ createGroups gals
    where
        createGroups [] = []
        createGroups (x:xs) = map (x,) xs ++ createGroups xs
        distance (l1,r1) (l2,r2) = abs (l2 - l1) + abs (r2 - r1)

totalDists2 :: Matrix Char -> Int
totalDists2 = galaxyDists . numAssocs . mat2arr . expandCols . expandRows

------Part 2------

emptyMatrixCounter :: Matrix Char -> ([Int],[Int])
emptyMatrixCounter mat = (rowCounter [1..nrows mat] mat [],colCounter [1..ncols mat] mat [])
    where
        rowCounter [] _ xs = xs
        rowCounter (r:rs) mat xs
            | getRow r mat == V.replicate (ncols mat) '.' = rowCounter rs mat (xs ++ [r])
            | otherwise = rowCounter rs mat xs
        colCounter [] _ ys = ys
        colCounter (c:cs) mat ys
            | getCol c mat == V.replicate (nrows mat) '.' = colCounter cs mat (ys ++ [c])
            | otherwise = colCounter cs mat ys

spaceExpand :: [(Int,Int)] -> ([Int],[Int]) -> Int -> [(Int,Int)]
spaceExpand [] _ _ = []
spaceExpand ((r,c):ts) (ers,ecs) exp = (r + expander r ers,c + expander c ecs) : spaceExpand ts (ers,ecs) exp
    where
        expander :: Int -> [Int] -> Int
        expander x ys = length (filter (< x) ys) * (exp - 1)

totalDistsArbitrary :: Matrix Char -> Int -> Int
totalDistsArbitrary mat exp = galaxyDists $ spaceExpand (numAssocs $ mat2arr mat) (emptyMatrixCounter mat) exp

------Main------

main :: IO ()
main = do
    universe <- readFile "adventDay11.txt"
    let universeMatrix = fromLists $ lines universe
    print $ totalDists2 universeMatrix
    print $ totalDistsArbitrary universeMatrix 1000000