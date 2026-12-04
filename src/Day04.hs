module Day04(day04a, ex04a, ex04b, day04b, isSubsequence, expand,setUnknowns) where

import Data.List
import Data.List.Split(chunksOf)

day04a :: IO ()
day04a = solve04a "input/day04.txt"

ex04a :: IO ()
ex04a = solve04a "input/example04.txt"

day04b :: IO ()
day04b = solve04b "input/day04.txt"

ex04b :: IO ()
ex04b = solve04b "input/example04b.txt"

solve04a :: FilePath -> IO ()
solve04a file = do
    input <- readFile file
  
    print $ sum $ map repeatsFrom $  lines input

solve04b :: FilePath -> IO ()
solve04b file = do
    input <- readFile file
  
    print $  repeatsFrom $ concat $  lines input

isSubsequence x y = foldl' (&&) True $ zipWith equalOrUnknown x z
    where z = cycle $ expand x y

setUnknown x '?' = x
setUnknown _ y = y

setUnknowns x y = zipWith setUnknown y x  ++ drop (length y) x

equalOrUnknown x y = x == y || x == '?' 

expand x y = foldl setUnknowns y (chunksOf (length y) x)

repeatsFrom ls = go ls ((tail . inits) ls) 1
    where go _ [] i = i
          go l (x:xs) i 

            |isSubsequence l x = i
            |otherwise = go l xs (i+1)
