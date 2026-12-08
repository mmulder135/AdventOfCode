import Numeric (showOct)
import Data.List.Utils (replace)
import qualified Data.Set as Set
import Data.Set (Set)

data Button = A Int | Times Int | Div Int | To Int Int | Oct | Bksp
    deriving Show

press :: Int -> Button -> Int
press c (A a)       = c * 10 + a
press c (Times a)   = c * a
press c (Div a)     = c `div` a
press c (To a b)    = read $ replace (show a) (show b) (show c)
press c Oct         = read $ showOct c ""
press c Bksp        = c `div` 10 

-- [9] [*9] [/2] [1->9] [oct] [bksp]
ex = [A 9, Times 9, Div 2, To 1 9, Oct, Bksp]

-- [9] [3] [0->4] [/3] [*6] [bksp] [*9] [oct] [1->9]
input = [A 9, A 3, To 0 4, Div 3, Times 6, Bksp, Times 9, Oct, To 1 9]

sol1 :: [Button] -> Int
sol1 inp = sum . pressAgain inp $ pressAgain inp $ options inp 0
    
pressAgain :: [Button] -> Set Int -> Set Int
pressAgain inp s = Set.union s $ Set.unions $ Set.map (options inp) s
options :: [Button] -> Int -> Set Int
options inp i = Set.fromList $ map (press i) inp

sol2 :: [Button] -> Int
sol2 inp = sum . findMax inp Set.empty $ Set.singleton 0

findMax :: [Button] -> Set Int -> Set Int -> Set Int
findMax inp old frontier    | Set.null frontier = old
                            | otherwise         = findMax inp newOld newFrontier
    where
        new = Set.take 1 frontier
        newFrontier = Set.union added $ Set.drop 1 frontier
        results = Set.filter (<10000) $ pressAgain inp new
        added = Set.difference results old
        newOld = Set.union added old

