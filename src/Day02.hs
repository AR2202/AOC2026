
{-#LANGUAGE FlexibleContexts#-}
module Day02 (ex02a, day02a, ex02b, day02b) where

import Data.List
import qualified Data.Map as M

day02a :: IO Int
day02a = solve02a "input/day02.txt"

ex02a :: IO Int
ex02a = solve02a "input/example02.txt"

day02b :: IO ()
day02b = solve02b "input/day02.txt"

ex02b :: IO ()
ex02b = solve02b "input/example02b.txt"

waypoints :: [Char]
waypoints = cycle "roygbv"

solve02a :: FilePath -> IO Int
solve02a file =   travel2waypoints <$> readFile file 

solve02b :: FilePath -> IO ()
solve02b file = do
    input <- readFile file
    putStrLn $ sort "roygbv"
    print $ countPaths ( (lengthMap . group . sort) input)

-- helper functions

travel2waypoints :: [Char] -> Int
travel2waypoints s = go s "" (tail waypoints)
    where 
        go "" visited _ = length visited
        go (x:xs) visited remaining = go xs (visited ++ x: takeWhile (/= x) remaining) 
            ((tail . dropWhile (/= x)) remaining)

lengthMap :: Ord a => [[a]] -> M.Map a Int
lengthMap lists = M.fromList $ zip (map head lists) (map length lists)

countRed :: M.Map Char Integer -> Integer
countRed = M.findWithDefault 0 'r' 

countPath :: (Num a, Ord k) => M.Map k a -> k -> a
countPath  m c = 6 * M.findWithDefault 0 c m - 1

countPaths :: (Num a, Ord a) => M.Map Char a -> a
countPaths m =  (+1) $ sum $ dropWhile (<0) $ reverse $ map (countPath m) "rvbgyo"