import Data.List.Split (splitOn, wordsBy)
import Data.Map (Map)
import qualified Data.Map as M
import Data.List (transpose)
import Data.PSQueue (PSQ)
import qualified Data.PSQueue as Q
import Data.Tuple (swap)
import Data.Maybe (isNothing, fromJust)

example :: [String]
example = ["###################","#@#...#@....#@....#","#.#.#.#.###.#.#####","#...#.#.#.#.#.#...#","#.#####.#.#.#.#.#.#","#....S#...#S#...#S#","###################","","#########################","#@..#.#@....#@..#.#@....#","#.###.#.#####.#.#.#####.#","#.....#.#...#.#.#.#.#...#","#####.#.#.###.###.#.#.###","#....S#....S#....S#....S#","#########################","","#########################","#@..#...#@....#.#@......#","#.#.#.#.#.#####.#.#.#####","#.#...#.#.#.....#.#.....#","#.#######.#.###.#.#####.#","#...#...#.#...#.#.#...#.#","#.#.#.###.###.#.#.###.#.#","#.#....S#.....#S#...#..S#","#########################"]

input :: IO [String]
input =  lines <$> readFile "Year2026/Inputs/Day10.txt"

type Coord = (Int, Int)
data Tile = Wall | Robot | Open | Goal
    deriving (Show, Eq)
data Maze = Maze 
    { start :: Coord
    , goal :: Coord
    , grid :: Map Coord Tile
    } deriving (Show)

translate :: String -> [Tile]
translate []        = []
translate ('#':xs)  = Wall : translate xs
translate ('.':xs)  = Open : translate xs
translate ('@':xs)  = Robot : translate xs
translate ('S':xs)  = Goal : translate xs

parse :: [String] -> [[Maze]]
parse = map parseBox . splitOn [[]] . map translate

parseBox :: [[Tile]] -> [Maze]
parseBox tiles = map parseSingle splitMazes
    where 
        cols = transpose tiles
        splitMazes = map transpose $ wordsBy (all (==Wall)) cols

parseSingle :: [[Tile]] -> Maze
parseSingle ls = Maze start goal grid
    where
        gridLs = concatMap (\(y,ls) -> map (\(x,v) -> ((x,y),v)) ls) $ zip [0..] $ map (zip [0..]) ls
        start = fst $ head $ filter ((==Robot) . snd) gridLs
        goal = fst $ head $ filter ((==Goal) . snd) gridLs
        grid = M.insert goal Open $ M.insert start Open $ M.fromList gridLs

sol1 :: [String] -> Int
sol1 = foldr (*) 1 . map solveGroup . parse
-- (0.32 secs, 25,147,152 bytes)

solveGroup :: [Maze] -> Int
solveGroup = sum . map (length . search)

search :: Maze -> [Coord]
search maze = search_run (grid maze) (goal maze) open_set came_from g_scores
    where
        open_set = Q.singleton (start maze) 1 :: PSQ Coord Int
        g_scores = M.singleton (start maze) 0 :: Map Coord Int
        came_from = M.empty :: Map Coord Coord

search_run :: Map Coord Tile -> Coord -> PSQ Coord Int -> Map Coord Coord -> Map Coord Int -> [Coord]
search_run grid goal open came_from g_scores
    | current == goal = reconstruct came_from current
    | otherwise = search_run grid goal open' came_from' g_scores'
    where
        current = findMin open :: Coord
        score = (g_scores M.! current) + 1 :: Int
        neighbours = getNeighbours current :: [Coord]
        new_neigh = isQuickerPath grid neighbours score g_scores :: [Coord]
        g_scores' = updateMap g_scores new_neigh score :: Map Coord Int
        nn_ws = map (,score) new_neigh :: [(Coord, Int)] --new neighbours with score
        open' = foldr (queueInsert) (Q.delete current open) nn_ws :: PSQ Coord Int
        came_from' = updateMap came_from new_neigh current :: Map Coord Coord

updateMap :: Ord b => Map b a -> [b] -> a -> Map b a
updateMap m [] _ = m
updateMap m (x:xs) c = updateMap (M.insert x c m) xs c

reconstruct :: Ord a => Map a a -> a -> [a]
reconstruct m c | isNothing from = []
                | otherwise = (fromJust from) : reconstruct m (fromJust from)
                    where
                        from = M.lookup c m

isQuickerPath :: Map Coord Tile -> [Coord] -> Int -> Map Coord Int -> [Coord]
isQuickerPath _ [] _ scores = []
isQuickerPath grid (x:xs) score scores
    | (M.lookup x grid) /= (Just Open)  = isQuickerPath grid xs score scores
    | compr score oldscore              = x : isQuickerPath grid xs score scores
    | otherwise                         = isQuickerPath grid xs score scores
    where
        oldscore = M.lookup x scores

compr :: Int -> Maybe Int -> Bool
compr n (Just o) = n < o
compr _ (Nothing) = True

findMin :: PSQ a Int -> a
findMin = Q.key . fromJust . Q.findMin

queueInsert :: Ord a => (a,Int) -> PSQ a Int -> PSQ a Int
queueInsert (c,i) q = Q.insert c i q

getNeighbours :: Coord -> [Coord]
getNeighbours (x,y) = [(x-1, y), (x+1, y), (x,y-1), (x,y+1)]


-- PART 2

sol2 :: [String] -> Int
sol2 = foldr (*) 1 . map solveGroup2 . parse
-- sol2 example == [21, 16, 34] == 11424
-- input takes: (31.16 secs, 9,139,706,824 bytes)

solveGroup2 :: [Maze] -> Int
solveGroup2 = length . search2

search2 :: [Maze]  -> [[Coord]]
search2 mzs = search_run2 grids hmaps goals open came_from scores
    where
        grids = map grid mzs
        hmaps = map getHMap mzs
        goals = map goal mzs
        open = Q.singleton (map start mzs) 1
        scores = M.singleton (map start mzs) 0
        came_from = M.empty

getHMap :: Maze -> Map Coord Int
getHMap mz = fillHMap (grid mz) [(goal mz, 0)] $ M.singleton (goal mz) 0 

fillHMap :: Map Coord Tile -> [(Coord, Int)] -> Map Coord Int -> Map Coord Int
fillHMap _ [] dists = dists
fillHMap grid ((c,d):queue) dists = fillHMap grid queue' dists'
    where
        validNeighs = [ n | n <- getNeighbours c
                          , M.lookup n grid == Just Open
                          , M.notMember n dists ]
        dists' = foldr (\n hmap -> M.insert n (d + 1) hmap) dists validNeighs
        queue' = queue ++ [(n,d + 1) | n <- validNeighs]

search_run2 :: [Map Coord Tile] -> [Map Coord Int] -> [Coord] -> PSQ [Coord] Int -> Map [Coord] [Coord] -> Map [Coord] Int -> [[Coord]]
search_run2 grids hmaps goal open came_from g_scores
    | current == goal = reconstruct came_from current
    | otherwise = search_run2 grids hmaps goal open' came_from' g_scores'
    where
        current = findMin open :: [Coord]
        g_score = (g_scores M.! current) + 1 :: Int
        neighbours = transpose $ map getNeighbours current :: [[Coord]]
        new_neigh = isQuickerPath2 grids current neighbours g_score g_scores :: [[Coord]]
        g_scores' = updateMap g_scores new_neigh g_score
        nn_ws = map (\state -> (state, g_score + getH state)) new_neigh :: [([Coord], Int)]
        open' = foldr (queueInsert) (Q.delete current open) nn_ws :: PSQ [Coord] Int
        came_from' = updateMap came_from new_neigh current :: Map [Coord] [Coord]

        getH :: [Coord] -> Int
        getH state = maximum $ map getDist $ zip state hmaps
        getDist :: (Coord, Map Coord Int) -> Int
        getDist (c, hmap) = hmap M.! c

isQuickerPath2 :: [Map Coord Tile] -> [Coord] -> [[Coord]] -> Int -> Map [Coord] Int -> [[Coord]]
isQuickerPath2 _ _ [] _ _ = []
isQuickerPath2 grids curr (x:xs) score scores
    | newState == curr      = next_step
    | compr score oldscore  = newState : next_step
    | otherwise             = next_step
    where
        next_step = isQuickerPath2 grids curr xs score scores
        oldscore = M.lookup newState scores
        newState = map move $ zip3 grids curr x
        move (grid, c, p)   | (M.lookup p grid) /= (Just Open)  = c
                            | otherwise                         = p
        


