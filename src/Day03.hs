{-# LANGUAGE FlexibleContexts #-}

module Day03 (ex03a, day03a, ex03b) where
import Data.List (group, intersect, isPrefixOf, isSuffixOf, sort, transpose)

import Common

day03a :: IO ()
day03a = solve03a "input/day03.txt"

ex03a :: IO ()
ex03a = solve03a "input/example03.txt"

ex03b :: IO ()
ex03b = solve03b "input/example03d.txt"

solve03a :: FilePath -> IO ()
solve03a file = do
  input <- readFile file

  print $ allSquares $ map treeCoordinatesLine $ lines input

solve03b :: FilePath -> IO ()
solve03b file = do
  input <- readFile file
  putStrLn "not yet solved"

  print $ parallels $ map fst . filter ((== '#') . snd) $ addCoordinates $ lines input

-- makeCoordinates :: Int -> Int -> [(Int, Int)]
-- makeCoordinates x y = (,) <$> [1 .. x] <*> [1 .. y]

-- addCoordinates :: [String] -> [((Int, Int), Char)]
-- addCoordinates ls = zip coordlist chars
--   where
--     coordlist = makeCoordinates ((length . head) ls) (length ls)
--     chars = (concat . transpose) ls

addCoordinateLine :: [b] -> [(Integer, b)]
addCoordinateLine = zip [1 ..]

treeCoordinatesLine :: [Char] -> [Integer]
treeCoordinatesLine l = map fst . filter ((== '#') . snd) $ addCoordinateLine l

squares :: (Num a, Eq a) => [a] -> [a] -> a -> Int
squares trees1 trees2 dist = length [x | x <- trees, x + dist `elem` trees]
  where
    trees = intersect trees1 trees2

lineSquares :: (Num t, Eq t) => [[t]] -> t -> Int
lineSquares (x : y : xs) d = squares x y d + lineSquares (x : xs) (d + 1)
lineSquares _ _ = 0

allSquares :: (Num t, Eq t) => [[t]] -> Int
allSquares [] = 0
allSquares (x : xs) = lineSquares (x : xs) 1 + allSquares xs

manhattenDistance :: (Num a, Num b) => (a, b) -> (a, b) -> (a, b)
manhattenDistance (x, y) (v, w) = (v - x, w - y)

allDistances2x (x : y : xs) = (manhattenDistance x y, b x y) : allDistances2x (x : xs)
allDistances2x _ = []

allDistances [] = []
allDistances (x : xs) = allDistances2x (x : xs) : allDistances xs

parallels l = map length $ filter ((>= 2) . length) $ group $ sort $ concat $ allDistances l

b (x, y) (v, w) = fromIntegral y - fromIntegral x * (fromIntegral w - fromIntegral y) / (fromIntegral v - fromIntegral x)