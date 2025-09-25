import Data.List.Split (splitOn)
import Data.Matrix (Matrix,fromLists,safeGetCol,safeGetRow,getCol,getRow)
import Data.Maybe (isNothing)
import Data.Vector (Vector,(!?))
import qualified Data.Vector as V

------Part 1 & 2------

verticalMirror :: Eq a => Int -> Matrix a -> Int
verticalMirror s mat = verMirA s mat 1 2
    where
        verMirA s m i j
            | isNothing (safeGetCol j m) = 0
            | scInt s m i j < 0 = verMirA s m (i + 1) (j + 1)
            | otherwise = verMirB (scInt s m i j) m (i - 1) (j + 1) i s
        verMirB s m i j record srecord
            | (isNothing (safeGetCol i m) || isNothing (safeGetCol j m)) && s == 0 = record
            | (isNothing (safeGetCol i m) || isNothing (safeGetCol j m)) && s /= 0 = verMirA srecord m (record + 1) (record + 2)
            | scInt s m i j < 0 = verMirA srecord m (record + 1) (record + 2)
            | otherwise = verMirB (scInt s m i j) m (i - 1) (j + 1) record srecord
        scInt s m i j = smudgeCheck (getCol i m) (getCol j m) s

horizontalMirror :: Eq a => Int -> Matrix a -> Int
horizontalMirror s mat = horMirA s mat 1 2
    where
        horMirA s m i j
            | isNothing (safeGetRow j m) = 0
            | scInt s m i j < 0 = horMirA s m (i + 1) (j + 1)
            | otherwise = horMirB (scInt s m i j) m (i - 1) (j + 1) i s
        horMirB s m i j record srecord
            | (isNothing (safeGetRow i m) || isNothing (safeGetRow j m)) && s == 0 = record * 100
            | (isNothing (safeGetRow i m) || isNothing (safeGetRow j m)) && s /= 0 = horMirA srecord m (record + 1) (record + 2)
            | scInt s m i j < 0 = horMirA srecord m (record + 1) (record + 2)
            | otherwise = horMirB (scInt s m i j) m (i - 1) (j + 1) record srecord
        scInt s m i j = smudgeCheck (getRow i m) (getRow j m) s

mirrorTotal :: Eq a => Int -> [Matrix a] -> Int
mirrorTotal s mats = sum $ zipWith (+) (map (verticalMirror s) mats) (map (horizontalMirror s) mats)

smudgeCheck :: Eq a => Vector a -> Vector a -> Int -> Int
smudgeCheck vec1 vec2 s = smudgeCheck' vec1 vec2 0 s
    where
        smudgeCheck' v1 v2 i s
            | isNothing (v1 V.!? i) = s
            | v1 V.!? i == v2 V.!? i = smudgeCheck' v1 v2 (i + 1) s
            | v1 V.!? i /= v2 V.!? i = smudgeCheck' v1 v2 (i + 1) (s - 1)

------Main------

main :: IO ()
main = do
    patternData <- readFile "adventDay13.txt"
    let patterns = map (fromLists . lines) $ splitOn "\n\n" patternData
    (print . mirrorTotal 0) patterns
    (print . mirrorTotal 1) patterns