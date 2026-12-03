import Data.Set (Set)
import qualified Data.Set as Set
import Data.List ( isSubsequenceOf )

ex2 :: [String]
ex2 = ["#..#",".##.",".##.","#..#"]
ex5 :: [String]
ex5 = ["#.#.#",".....","#.#.#",".....","#.#.#"]
ex30 :: [String]
ex30 = ["#####","#####","#####","#####","#####"]

input :: IO [[Char]]
input =  lines <$> readFile "Year2026/Inputs/Day03.txt"

getTrees :: [Char] -> [Int]
getTrees xs = [x | (x,c) <- zip [0..] xs, c=='#']

checkLeftTop :: Int -> [Int] -> [[Int]] -> Int
checkLeftTop _ [] rest       = 0
checkLeftTop x (y:ys) rest  | (y-x) <= length rest = fromEnum b + checkLeftTop x ys rest
                            | otherwise = 0
            where
                b = [x, y] `isSubsequenceOf` (rest !! (y - x - 1)) 

countSquares :: [Int] -> [[Int]] -> Int
countSquares _ []           = 0
countSquares [] grid        = countSquares (head grid) (tail grid)
countSquares (x:xs) grid    = checkLeftTop x xs grid + countSquares xs grid

sol1 :: [[Char]] -> Int
sol1 = countSquares [] . map getTrees

------------------------- Part 2 ------------------------- 
-- Completely new approach
getCoords :: [String] -> Set (Int, Int)
getCoords inp = Set.fromList [(x, y) | (x, row) <- zip [0..] inp, (y, c) <- zip [0..] row, c == '#']

ex2_1 :: [String]
ex2_1 = [".#...","....#",".....","#....","...#."]
ex1 = ["#...#",".....",".....",".....","#...#"]
ex2_2 = ["#..#..#",".......",".......","#..#..#",".......",".......","#..#..#"]
ex2_3 = ["..#....","....#..",".#....#","...#...","#....#.","..#....","....#.."]
ex2_4 = ["#######","#######","#######","#######","#######","#######","#######"]
--   0 1 2 3 4
-- 0   x        
-- 1         x  +3, +1
-- 2
-- 3 x          -1, +3
-- 4       x    +3-1, +3-1
--   0 1 2 3 4
-- 0   x     x  +3, +0
-- 1            
-- 2
-- 3   x     x  +0, +3  -- +3, +3


sol2 :: [String] -> Int
sol2 = getSquares . getCoords

getSquares :: Set (Int, Int) -> Int
getSquares s = Set.foldr (\c total -> hasSquare s c + total) 0 s

hasSquare :: Set (Int, Int) -> (Int, Int) -> Int
hasSquare s c = Set.size $ Set.filter (isSquare s c) $ Set.filter (bigger c) s

isSquare :: Set (Int, Int) -> (Int, Int) -> (Int, Int) -> Bool
isSquare s (a,b) (c,d) = (a + f, b - e) `Set.member` s && (a + e + f, b + f - e) `Set.member` s
    where
        e = c - a
        f = d - b

bigger ::(Int, Int) -> (Int, Int) -> Bool
bigger (a,b) (c,d) = c >= a && d > b && (a /= c || b /= d)