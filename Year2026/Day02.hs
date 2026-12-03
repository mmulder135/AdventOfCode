import Data.List (elemIndex, sort, group)

example :: [Char]
example = "obbvb"

input :: IO [Char]
input =  readFile "Year2026/Inputs/Day02.txt"

waypoints :: [Char]
waypoints = "roygbv"

sol1 :: [Char] -> Int
sol1 = runProgram 0 . map roboIndex

runProgram :: Int -> [Int] -> Int
runProgram _ [] = 0
runProgram y (x:xs) = distance y x + runProgram x xs

distance :: Int -> Int -> Int
distance cp np  | cp < np = np - cp
                | otherwise = 6 - cp + np

roboIndex :: Char -> Int
roboIndex x = i
    where Just i = elemIndex x waypoints

sol2 :: [Char] -> Int
sol2 xs = runProgram 0 $ zeroes ++ reverse rest 
        where
            sorted = sort $ map roboIndex xs
            zeroes = takeWhile (==0) sorted
            rest = dropWhile (==0) sorted

ex2 :: String
ex2 = "rybryb" -- rrbbyy = 004422 32