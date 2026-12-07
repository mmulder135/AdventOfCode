import Data.List.Split (chunksOf)
import Data.List (tails)

-- It would've been better to not use custom data types, but it was fun
data Color = Red | Orange | Yellow | Green | Blue | Violet | Wildcard
    deriving (Show, Enum)

instance Eq Color where
    (==) Wildcard _ = True
    (==) _ Wildcard = True
    (==) x y        = fromEnum x == fromEnum y

instance Read Color where
    readsPrec _ [] = []
    readsPrec _ (c:cs) = case c of
        'r' -> [(Red, cs)]
        'o' -> [(Orange, cs)]
        'y' -> [(Yellow, cs)]
        'g' -> [(Green, cs)]
        'b' -> [(Blue, cs)]
        'v' -> [(Violet, cs)]
        '?' -> [(Wildcard, cs)]
        _   -> []

readColor :: Char -> Color
readColor = read . (: [])

examples :: [String]
examples = ["rgbrgbrgbr", "?rv", "o??v???y", "??bg?v??", "??b?????", "???"]
solutions :: [Integer]
solutions = [3,2,5,4,1,1] -- sum = 16

input :: IO [String]
input =  lines <$> readFile "Year2026/Inputs/Day04.txt"

sol2 :: [String] -> Int
sol2 = solve . concat

sol1 :: [String] -> Int
sol1 = sum . map solve

solve :: String -> Int
solve = findSolution 1 . map readColor

findSolution :: Int -> [Color] -> Int
findSolution i xs   | allMatch $ chunksOf i xs = i
                    | otherwise = findSolution (i+1) xs

allMatch :: [[Color]] -> Bool
allMatch inp = and [and $ zipWith (==) x y | (x:ys) <- tails inp, y <- ys]
-- (x:ys) <- tails inp, y <- ys ~~~ Gets all possible pairs of chunks
-- and $ zipWith (==) x y       ~~~ Checks if two chunks are the same