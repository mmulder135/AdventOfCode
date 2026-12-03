import Data.List (sort, group, sortOn)

example :: [Int]
example = [57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76]

input :: IO [Int]
input = map (read) <$> lines <$> readFile "Year2026/Inputs/Day01.txt"

sol1 :: [Int] -> Int
sol1 = foldl (*) 1 . map fst . take 3 . reverse . sortOn snd .map (\xs -> (head xs, length xs)) . group . sort

sol2 :: [Int] -> Int
sol2 = foldl (*) 1 . map fst . take 3  . sortOn snd . map (\xs -> (head xs, length xs)) . group . sort