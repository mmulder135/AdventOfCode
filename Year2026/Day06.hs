import qualified Data.Map as M
import Data.Map (Map)
import Data.List.Split (splitOn)
import Data.Set (Set)
import qualified Data.Set as S
import Data.List (intersect)

ex :: [String]
ex = ["7-8","6-9,8","1-4,6","5-7,6,2","9-2,4","3-1","8-3"]
-- 4--9--2
-- |  |  |
-- 1--6--5
-- |  |  |
-- 3--8--7

input :: IO [String]
input =  lines <$> readFile "Year2026/Inputs/Day06.txt"

sol1 :: [String] -> Int
sol1 inp = head $ M.keys $ sameDistance (sameDistance d1 d2) d3
    where
        graph = parse inp
        (c1:c2:c3:_) = getCorners graph
        d1 = getDistances graph c1
        d2 = getDistances graph c2
        d3 = getDistances graph c3

getCorners :: Map Int (Set Int) -> [Int]
getCorners graph = M.keys $ M.filter (\a -> length a == 2) graph

sameDistance :: Map Int Int -> Map Int Int -> Map Int Int
sameDistance m1 m2 = M.filterWithKey (\k v -> M.lookup k m2 == Just v) m1

getDistances :: Map Int (Set Int) -> Int -> Map Int Int
getDistances graph corner = bfs graph [corner] (M.singleton corner 0)

bfs :: Map Int (Set Int) -> [Int] -> Map Int Int -> Map Int Int
bfs _ [] s = s
bfs graph (u:q') seen = bfs graph newq seen' 
    where
        seen' = S.foldl (\s n -> M.insert n dist s) seen new 
        Just oldDist = M.lookup u seen
        dist = oldDist + 1
        newq = q' ++ S.toList new
        Just neigh = M.lookup u graph
        new = S.filter (\k -> M.notMember k seen) neigh


parse :: [String] -> Map Int (Set Int)
parse = foldr parseLine M.empty

parseLine :: String -> Map Int (Set Int) -> Map Int (Set Int)
parseLine str m = ins key values insertedKeys
        where
            insertedKeys = foldl (\acc value -> ins value (S.singleton key) acc) m values
            ins :: Int -> Set Int -> Map Int (Set Int) -> Map Int (Set Int)
            ins = M.insertWith (S.union)
            key = read i
            values :: Set Int
            values = S.fromList $ map read $ splitOn "," xs
            [i, xs] = splitOn "-" str

---------------- Part 2 ------------------
input_values ::  [(Int ,(Int, Int))]
input_values = [(1, (47,30)), (2, (29,59)), (3, (56,35))]
-- goal = 2026
example_values :: [(Int ,(Int, Int))]
example_values = [(1, (11,20)), (2, (10,22)), (3, (12, 20))]
-- goal = 7
-- 4--9--2  10
-- |  |  |
-- 1--6--5  11
-- |  |  |
-- 3--8--7  12
-- 20 21 22

toCheb :: (Int, Int) -> (Int, Int)
toCheb (x, y) = (x + y, x - y)

toCart :: (Int, Int) -> (Int, Int)
toCart (u, v) = ((u+v) `div` 2, (u-v) `div` 2)

getBoundingInterval :: (Int, Int) -> Int -> ([Int], [Int])
getBoundingInterval (u,v) d = ([u-d..u+d],[v-d..v+d])

-- Fuck it, adding random amount of anchors so it solves to one solution
sol2 :: [String] -> Set (Int, Int)
sol2 = solve2 input_values 2026 10

solve2 :: [(Int, (Int, Int))] -> Int -> Int -> [String] -> Set (Int, Int)
solve2 values g t input = S.fromList $ findPos grid g extra_values
        where
            grid = parse input
            known = [(i, S.fromList $ findPos grid i values) | i <- M.keys grid]
            def = map (\(i,cs) -> (i, head $ S.elems cs)) $ filter (\x -> (length $ snd x) == 1) known
            extra_values = values ++ take t def 

findPos :: Map Int (Set Int) -> Int ->  [(Int ,(Int, Int))] -> [(Int, Int)]
findPos grid g known = foldl1 intersect $ map (getOptions grid g) known

getOptions :: Map Int (Set Int) -> Int -> (Int, (Int, Int)) -> [(Int, Int)]
getOptions grid g (i, c) = map toCart $ filter (distFilter cheb dist) options
        where
            cheb = toCheb c
            Just dist = M.lookup g $ getDistances grid i
            (ux, vx) = getBoundingInterval cheb dist
            options = [(u, v) | u <- ux, v <- vx]

distFilter :: (Int, Int) -> Int -> (Int, Int) -> Bool
distFilter (u1,v1) d (u, v) =  (abs (u - u1) == d) || (abs (v - v1) == d)

