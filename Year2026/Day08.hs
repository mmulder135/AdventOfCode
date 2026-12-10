ex_seed = "abcde"
ex_start = 60 :: Int
ex_start2 = ex_start + 100000000000000
ex_length = 8 :: Int
ex_pass = "dceacbed"

seed = "spwrnjck"
start = 1680 :: Int
start2 = start + 100000000000000
len = 16 :: Int

enlongate :: [a] -> Int -> [a]
enlongate str i = str ++ addition
    where
        addition = reverse $ take i $ drop (i -1) str

getAndEnlongate :: [a] -> Int ->  Int -> [a]
getAndEnlongate seed start len = take len $ drop (start - 1) $ head $ dropWhile (\x -> length x < start + len) $ scanl enlongate seed [1..]

sol1 :: [a] -> Int -> Int -> [a]
sol1 = getAndEnlongate 

-- char P at start is added by step x where 
-- t_x + lenSeed <= start 
-- t_x + ls = p
-- t_x = p - ls
-- t_x = x(x+1)/2
-- x(x+1)/2 = p - ls
-- x^2 + x = 2p -2ls
-- x^2 + x - 2(p-ls) = 0
-- x^2 + x -2p + 2ls = 0
-- x = (-b +- sqrt (b^2 - 4ac))/2a
-- x = (-1 + sqrt (1 - 4(-2p+2ls)))/2  v x = (-1 + sqrt (1 + 4(-2p+2ls)))/2
-- x = (-1 + sqrt (1 - 4(-2p+2ls)))/2

-- ["spwrnjck","spwrnjcks","spwrnjckswp","spwrnjckswpnrw","spwrnjckswpnrwcjnr","spwrnjckswpnrwcjnrskcjn"]
-- To get 20th character, solve to x = 5, meaning that character got added in 5th step
-- seed seed, start 20, len 4 returns kcjn (characters 20, 21, 22, and 23)
-- step 5 added characters from 5 to 10 in reverse, so "njcks" adding "skcjn" to the string
-- step 5 added character t_5 + length seed, t_5 = x(x+1)/2 = 5(5+1)/2 = 15 -> t_5 + len = 23 -> so adding (23-5) = 19 upto incl 23
-- So to get start 20, len 4
-- 1. solve x = (-1 + sqrt (1 - 4(-2p+2ls)))/2 where p = start + length -1 and ls = length seed
--      1a. if x > lenght seed + len -> do algorithm to get characters
-- 2. Get characters [x..2x] (take x $ drop x-1)
-- 3. reverse string
-- 4. calculate start_sub = t_x + length seed - x = (x(x+1)/2) + length seed - x
-- 5. take len $ drop (start - start_sub)

--     0    1  2  3    4    5
-- spwrnjck|s|wp|nrw|cjnr|skcjn
-- 17, 4 -> nr|sk  -> sol2 seed 5 5

-- sol2 seed 20 4 - x = 5
-- sol2 seed 5 5  - x = 2 -> njck|s
-- sol2 seed 4 4  -       -> rnjc
-- sol2 seed start len = take len $ drop (start - start_sub - 1) $ reverse $ getChars x

sol2 :: [a] -> Int -> Int -> [a]
sol2 seed start len
    | lastCharIndex <= lenSeed = take len $ drop (start - 1) seed
    | start <= start_sub       = part1 ++ part2
    | otherwise                = reverse $ sol2 seed prevStart len
  where
    lastCharIndex = start + len - 1
    lenSeed       = length seed
    x             = t_x lastCharIndex lenSeed
    start_sub     = (x * (x + 1) `div` 2) + lenSeed - x

    in_1          = start_sub - start + 1
    part1         = sol2 seed start in_1
    part2         = sol2 seed (start_sub + 1) (len - in_1)

    prevStart     = 2 * x + start_sub - start - len + 1


t_x :: Int -> Int -> Int
t_x p lenSeed   | p <= lenSeed = 0
                | otherwise    = ceiling ((-1 + sqrt (fromIntegral (1 + 8 * (p - lenSeed)))) / 2)
