import Data.List.Split (splitOn)
import Data.List (sort)

data Instr = Add Int | Sub Int | WithCond Instr Cond
    deriving Show
data Cond = Bg Int | Lt Int
    deriving Show

example :: [String]
example = ["acc = acc + 48 if acc < 460","acc = 1538 - acc","acc = 2109 - acc if acc > 1055","acc = acc + 513","acc = acc + -8 if acc > 1554","acc = 3937 - acc","acc = 4773 - acc if acc > 2385","acc = acc + 1 if acc > 2380","acc = 4765 - acc if acc < 2382","acc = acc + -1 if acc < 2384","acc = 4769 - acc if acc < 2385","acc = acc + -359"]

input :: IO [String]
input =  lines <$> readFile "Year2026/Inputs/Day11.txt"

parseInstr :: String -> Instr
parseInstr inst | "if" `elem` wrds = WithCond (parseSimpleInstr simp) (parseCond cond)
                | otherwise = parseSimpleInstr wrds
                where
                    [simp, cond] = splitOn ["if"] wrds
                    wrds = words inst

parseSimpleInstr :: [String] -> Instr
parseSimpleInstr ["acc","=","acc","+",val] = Add (read val)
parseSimpleInstr ["acc","=",val,"-","acc"] = Sub (read val)

parseCond :: [String] -> Cond
parseCond ["acc","<", val] = Lt (read val)
parseCond ["acc",">", val] = Bg (read val)

sol1 :: [String] -> Int
sol1 = runProgram 2026 . map parseInstr

runProgram :: Int -> [Instr] -> Int
runProgram = foldl (flip executeInstr) 

executeInstr :: Instr -> Int -> Int
executeInstr (Add i) acc    = acc + i
executeInstr (Sub i) acc    = i - acc
executeInstr (WithCond instr cond) acc  
                            | checkCond cond acc    = executeInstr instr acc
                            | otherwise             = acc

checkCond :: Cond -> Int -> Bool
checkCond (Bg i) acc = acc > i
checkCond (Lt i) acc = acc < i                                

-------------------------------- part 2 --------------------------------
type Interval = (Int, Int)
loInf, hiInf :: Int
loInf = -10^15 -- negative infinity
hiInf =  10^15 -- positive infinity

sol2 :: [String] -> Int
sol2 = sum . map (\(lo, hi) -> hi - lo + 1) . foldr revStep [(2026, 2026)] . map parseInstr

revStep :: Instr -> [Interval] -> [Interval]
revStep (WithCond instr cond) is = normalize (true_branch ++ false_branch)
                where
                    (true_range, false_range) = condRanges cond
                    true_branch = intersectInterval true_range $ revInstr instr is
                    false_branch = intersectInterval false_range is

revStep instr is = revInstr instr is

condRanges :: Cond -> (Interval, Interval)
condRanges (Lt t) = ((loInf, t - 1), (t, hiInf))
condRanges (Bg t) = ((t + 1, hiInf), (loInf, t))

intersectInterval :: Interval -> [Interval] -> [Interval]
intersectInterval (cLo, cHi) is = [ (max lo cLo, min hi cHi) | (lo, hi) <- is, max lo cLo <= min hi cHi ]  

revInstr :: Instr -> [Interval] -> [Interval]
revInstr (Add i) is = [ (lo - i, hi - i) | (lo, hi) <- is]
revInstr (Sub i) is = normalize [ (i - hi, i - lo) | (lo, hi) <- is]

normalize :: [Interval] -> [Interval]
normalize = merge . sort . filter (uncurry (<=))
  where
    merge [] = []
    merge [x] = [x]
    merge ((l1, h1) : (l2, h2) : xs)
      | h1 + 1 >= l2 = merge ((l1, max h1 h2) : xs)
      | otherwise    = (l1, h1) : merge ((l2, h2) : xs)

