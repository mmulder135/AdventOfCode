import Data.List.Split (splitOn)
import qualified Data.Map as M
import Data.Map (Map)
import Data.List (delete, minimumBy, partition) 
import Data.Ratio (denominator, numerator)
import Data.Ord (comparing)

example :: [String]
example = ["A is at 10606,13707","B is +17,-161 from A","C is -91,+60 from D","E is at 10379,13888","G is +0,-0 from H","SHOVEL is between F and C","F is at 9960,13817","D is between E and B"]

input :: IO [String]
input =  lines <$> readFile "Year2026/Inputs/Day07.txt"

data Location = Coord Int Int | Rel String Dif Dif | Between String String
    deriving Show
data Dif = Dif Op Int
    deriving Show
data Op = Plus | Min
    deriving Show

parseLine :: String -> (String, Location)
parseLine = parse . words

parse :: [String] -> (String, Location)
parse [name, "is", "at", c] = (name, toLoc $ splitOn "," c)
parse [name, "is", diff, "from", rel] = (name, toLoc (rel : splitOn "," diff))
parse [name, "is", "between", r1, "and", r2] = (name, Between r1 r2)

toLoc :: [String] -> Location
toLoc [x, y] = Coord (read x) (read y)
toLoc [name, xDif, yDif] = Rel name (toDif xDif) (toDif yDif)

toDif :: [Char] -> Dif
toDif ('-':num) = Dif Min (read num)
toDif ('+':num) = Dif Plus (read num)

sol1 :: [String] -> (Int, Int)
sol1 input = solve m "SHOVEL"
    where
        m = M.fromList $ map parseLine input

solve :: Map String Location -> String -> (Int, Int)
solve m item = parseLoc m loc
    where
        Just loc = M.lookup item m

parseLoc :: Map String Location -> Location -> (Int, Int)
parseLoc m (Coord x y) = (x, y)
parseLoc m (Rel n xd yd) = applyDif (parseLoc m loc) xd yd
    where
        Just loc = M.lookup n m
parseLoc m (Between a b) = getBetween c1 c2 
    where
        Just loca = M.lookup a m
        Just locb = M.lookup b m
        c1 = parseLoc m loca
        c2 = parseLoc m locb

getBetween :: (Int, Int) -> (Int, Int) -> (Int, Int)
getBetween (x1, y1) (x2, y2) = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

applyDif :: (Int, Int) -> Dif -> Dif -> (Int, Int)
applyDif (x, y) xd yd = (applyDif' x xd, applyDif' y yd)

applyDif' :: Int -> Dif -> Int
applyDif' x (Dif Plus i) = x + i
applyDif' x (Dif Min i) = x - i


---------------------------------- Part 2 --------------------------------
-- Fuck it, new approach

type IntVec = (Int, Int)
type RatVec = (Rational, Rational)

data Equation = Equation
  { eqCoeffs :: Map String Rational
  , eqConst  :: RatVec
  } deriving (Show, Eq)

parseEquation :: [String] -> Equation
parseEquation [name, "is", "at", c] = cleanEquation $ Equation (M.singleton name 1) (parseNegRatVec c)
parseEquation [name, "is", diff, "from", rel] = cleanEquation $ Equation (M.fromListWith (+) [(name, 1), (rel, -1)]) (parseNegRatVec diff)
parseEquation [name, "is", "between", r1, "and", r2] = cleanEquation $ Equation (M.fromListWith (+) [(name, 1), (r1, -1 / 2), (r2, -1 / 2)]) (0, 0)

parseNegRatVec :: String -> RatVec
parseNegRatVec str = (-readRat x, -readRat y)
  where
    [x, y] = splitOn "," str
    readRat s = toRational (read (dropWhile (== '+') s) :: Integer)

toVec :: [String] -> IntVec
toVec [x,y] = (read (dropWhile (=='+') x), read (dropWhile (=='+') y))

sol2 :: String -> [String] -> IntVec
sol2 target input = ratToIntVec $ equationToRatVec target $ head $ reduceToTarget target $ map (parseEquation . words) input

-- Gaussian Elemination on Equation instead of matrices
cleanEquation :: Equation -> Equation
cleanEquation (Equation cs k) = Equation (M.filter (/= 0) cs) k

prune :: [Equation] -> [Equation]
prune = snd . partition (M.null . eqCoeffs)

nextVarToEliminate :: String -> [Equation] -> [String]
nextVarToEliminate target eqs = take 1 [ v | eq <- eqs, v <- M.keys (eqCoeffs eq), v /= target ] 

eliminateVar :: String -> [Equation] -> [Equation]
eliminateVar var eqs = reduced ++ withoutVar
    where
        (withVar, withoutVar) = partition (M.member var . eqCoeffs) eqs
        pivot   = minimumBy (comparing (M.size . eqCoeffs)) withVar
        others  = delete pivot withVar
        reduced = map (eliminateWith var pivot) others

eliminateWith :: String -> Equation -> Equation -> Equation
eliminateWith key pivot eq = eliminateWith' $ M.lookup key (eqCoeffs eq)
    where
        eliminateWith' (Nothing) = eq
        eliminateWith' (Just eqCon) = cleanEquation $ Equation newCoeffs newConst
            where
                pivotConst = eqCoeffs pivot M.! key
                factor = eqCon / pivotConst
                scaledP = M.map (\c -> -factor * c) (eqCoeffs pivot)
                newCoeffs = M.unionWith (+) (eqCoeffs eq) scaledP
                (px, py) = eqConst pivot
                (ex, ey) = eqConst eq
                newConst = (ex - factor * px, ey - factor * py)

reduceToTarget :: String -> [Equation] -> [Equation]
reduceToTarget target eqs = reduce queue
    where
        active = prune eqs
        queue = nextVarToEliminate target active
        reduce (v:_)    = reduceToTarget target (eliminateVar v active)
        reduce []       = active

equationToRatVec :: String -> Equation -> RatVec
equationToRatVec target eq = (-cx / ct, -cy / ct)
    where
        ct = eqCoeffs eq M.! target
        (cx, cy) = eqConst eq

ratToIntVec :: RatVec -> IntVec
ratToIntVec (rx, ry) = (fromIntegral (numerator rx), fromIntegral (numerator ry))

ex2 :: [String]
ex2 = ["A is at 0,0","A is between SHOVEL and X","SHOVEL is 10,10 from X"]