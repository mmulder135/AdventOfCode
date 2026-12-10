import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)
import qualified Data.Set as S
import Data.Set (Set)
import Data.Tuple (swap)
import Data.Function (on)
import Data.List (groupBy, sortOn)
import Data.Maybe  (fromMaybe)

type Coord = (Int, Int)
type Grid = Map Coord Char

data Dir = L | R | U | D
    deriving (Eq, Show)

example = ["...#..","......","F...F.","L..7..","......","...#.."]
tiny = ["F-7","|#|","L-J"]
ex2 = ["..........",".|.F..|...","..|....-..","...L.F-..J","L...#...-.",".....-...|","..7#L..|..","|.........","..||..-.-.",".........."]

input :: IO [String]
input =  lines <$> readFile "Year2026/Inputs/Day09.txt"

-- 0 1 2 3 4 5
-- . . . # . . 0 (_,0)
-- . . . . . . 1 (_,1)
-- F . . . F . 2
-- L . . 7 . . 3
-- . . . . . . 4
-- . . . # . . 5

-- Goal
-- F - 7 # F 7
-- L . . . . .
-- F . . J F .
-- L . . 7 . .
-- F . . . . .
-- L - J # L J


-- run:
-- F - 7 # F 7
-- L . . . . .
-- F . . J F .
-- L . . 7 . .
-- F . . . . .
-- L - J # L J

-- Ex2 solution -> 1853455
-- 0 1 2 3 4 5 6 7 8 9
-- F 7 F - . . . . . 7 0 (_,0)
-- | | | F . . | L . . 1
-- . . | | F J L - . . 2
-- . . . L J F - . . J 3
-- L . . 7 # L . . - 7 4
-- F . . J F - . F 7 | 5
-- | F 7 # L . . | | | 6
-- | | | F . . . J L J 7
-- | | | | . . - - - 7 8
-- L J L J L - - - - J 9
 
sol1 :: [[Char]] -> Int
sol1 = calculateCost . solve . translate
sol1' = calculateCost . frontierSolve . translate

baseCost :: Char -> Int
baseCost '|' = 2
baseCost '-' = 3
baseCost 'F' = 5
baseCost '7' = 7
baseCost 'L' = 11
baseCost 'J' = 13
baseCost _   = 0

factorCost :: Coord -> Int
factorCost (x,y) = 1 + y + 1000 * x

cost :: Coord -> Char -> Int -> Int
cost co ch s = s + (factorCost co) * (baseCost ch)

calculateCost :: Grid -> Int
calculateCost = M.foldrWithKey cost 0

-- Just for debugging
toGrid :: Grid -> [[Char]]
toGrid m =
  map (map snd)
    . groupBy ((==) `on` (snd . fst))
    . sortOn (\((x, y), _) -> (y, x))
    $ M.toList m

translate :: [[Char]] -> Grid
translate = M.fromList . concatMap (\(y,ls) -> map (\(x,v) -> ((x,y),v)) ls) .  zip [0..] . map (zip [0..])

solve :: Grid -> Grid
solve grid  | grid == new_grid  = new_grid
            | otherwise         = solve new_grid
            where
                new_grid = run grid

run :: Grid -> Grid
run grid = M.mapWithKey (checkChar grid) grid

checkChar :: Grid -> Coord -> Char -> Char
checkChar grid co ch    | ch /= '.' = ch
                        | otherwise = replaceChar grid co

-- Faster alternative to solve
frontierSolve :: Grid -> Grid
frontierSolve grid = solve' grid frontier
    where
        frontier = M.keysSet $ M.filter (=='.') grid

solve' :: Grid -> Set Coord -> Grid
solve' grid frontier    | S.null frontier = grid
                        | otherwise = solve' updatedGrid newFrontier
            where
                updated = filter ((/= '.') . snd) $ map (\c -> (c, replaceChar grid c)) $ S.toList frontier

                updatedGrid = foldr (\(c, ch) g -> M.insert c ch g) grid updated

                newFrontier = S.fromList
                    . filter ((== Just '.') . (`M.lookup` updatedGrid))
                    . concatMap getNeighbours
                    . map fst
                    $ updated

getNeighbours :: Coord -> [Coord]
getNeighbours c = map (`getN` c) [L, R, U, D]
-- End alternative 

replaceChar :: Grid -> Coord -> Char
replaceChar grid c  | isBlocked L l && isBlocked U u    = 'F'
                    | isBlocked L l && isBlocked D d    = 'L'
                    | isBlocked L l && isBlocked R r    = '|'
                    | isBlocked R r && isBlocked U u    = '7'
                    | isBlocked R r && isBlocked D d    = 'J'
                    | isBlocked U u && isBlocked D d    = '-'
                    | hasTrace L l  && hasTrace U u     = 'J'
                    | hasTrace L l  && hasTrace R r     = '-'
                    | hasTrace L l  && hasTrace D d     = '7'
                    | hasTrace U u  && hasTrace R r     = 'L'
                    | hasTrace U u  && hasTrace D d     = '|'
                    | hasTrace R r  && hasTrace D d     = 'F'
                    | otherwise                         = '.'
                    where
                        l = getNChar grid L c
                        r = getNChar grid R c
                        u = getNChar grid U c
                        d = getNChar grid D c

isBlocked :: Dir -> Char -> Bool
isBlocked L c = c `elem` "|7J#"
isBlocked R c = c `elem` "|LF#"
isBlocked U c = c `elem` "-LJ#"
isBlocked D c = c `elem` "-F7#"

hasTrace :: Dir -> Char -> Bool
hasTrace L c = c `elem` "-FL"
hasTrace U c = c `elem` "|F7"
hasTrace R c = c `elem` "-7J"
hasTrace D c = c `elem` "|JL"

getMax :: Grid -> Coord
getMax = fst . M.findMax

getNChar :: Grid -> Dir -> Coord -> Char
getNChar grid dir c = getGridChar grid (getN dir c)

getGridChar :: Grid -> Coord -> Char
getGridChar grid c = fromMaybe '#' $ M.lookup c grid

getN :: Dir -> Coord -> Coord
getN L (x,y) = (x-1, y)
getN R (x,y) = (x+1, y)
getN U (x,y) = (x,y-1)
getN D (x,y) = (x,y+1)

---------------------------------------- Part 2 ----------------------------------------
sol2 :: [[Char]] -> Int
sol2 = calculateCost . solve2 . translate

solve2 :: Grid -> Grid
solve2 grid | S.null open = grid
            | otherwise = solve2 updatedGrid
            where
                open = M.keysSet $ M.filter (=='.') grid
                (updatedGrid, updated, newOpen) = foldl step (grid, [], S.size open) (S.toList open)

                step (g, acc, remOpen) c
                    | newCh == '.' = (g, acc, remOpen)
                    | otherwise    = (M.insert c newCh g, c : acc, remOpen - 1)
                    where
                        newCh = replaceChar2 g remOpen c

replaceChar2 :: Grid -> Int -> Coord -> Char
replaceChar2 grid o c   | length options == 1       = head options
                        | length extOptions == 1    = head extOptions
                        | otherwise                 = '.'
                    where
                        options = getOptions grid o c
                        extOptions = filter tryOption options

                        tryOption p = isConsistent possibleGrid (o-1) frontier
                            where
                                possibleGrid = M.insert c p grid
                                frontier = getNeighbours c

getOptions :: Grid -> Int -> Coord -> [Char]
getOptions grid o c = filter isValid "|-F7LJ"
    where
        neighbors = map (\d -> (d, getNChar grid d c)) [L, R, U, D]
        isValid p = all (\(dir, nc) -> canGo p dir nc) neighbors && not (closesPrematureLoop grid o c p)


isConsistent :: Grid -> Int -> [Coord] -> Bool
isConsistent grid open [] = True
isConsistent grid open (c : cs)
  | getGridChar grid c /= '.'   = isConsistent grid open cs -- Not of interest, move on
  | null options                = False -- Not consistent
  | length options == 1         = isConsistent (M.insert c (head options) grid) (open - 1) (getNeighbours c ++ cs) -- Try filling it in
  | otherwise                   = isConsistent grid open cs -- No new information, move on
  where
    options = getOptions grid open c

closesPrematureLoop :: Grid -> Int -> Coord -> Char -> Bool
closesPrematureLoop grid o c p  = (isPipe $ getGridChar grid neigh1) 
                                && (isPipe $ getGridChar grid neigh2) 
                                && walkLine grid c neigh1 == neigh2 
                                && o > 1
                where
                    [d1, d2] = pipeDirs p
                    neigh1 = getN d1 c
                    neigh2 = getN d2 c

isPipe :: Char -> Bool
isPipe = flip elem "|-F7LJ"

walkLine :: Grid -> Coord -> Coord -> Coord
walkLine grid prev curr
  | isPipe ch   = walkLine grid curr next
  | otherwise   = prev
  where
    ch = getGridChar grid curr
    next = head . filter (/= prev) . map (`getN` curr) $ pipeDirs ch

canGo :: Char -> Dir -> Char -> Bool
canGo p dir nc  | nc == '.' = True
                | otherwise = openN == openP
                where
                    openP = dir `elem` pipeDirs p
                    openN = opposite dir `elem` pipeDirs nc

pipeDirs :: Char -> [Dir]
pipeDirs '|' = [U, D]
pipeDirs '-' = [L, R]
pipeDirs 'F' = [R, D]
pipeDirs '7' = [L, D]
pipeDirs 'L' = [U, R]
pipeDirs 'J' = [U, L]
pipeDirs _   = []

opposite :: Dir -> Dir
opposite L = R
opposite R = L
opposite U = D
opposite D = U
