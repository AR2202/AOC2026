module Day07 (ex07a, day07a, ex07b) where

import Data.List
import Data.List.Split (splitOn)
import qualified Data.Map as M
import qualified Data.Set as S

data Location = At Int Int | From String Int Int | FromBetw String String | Between String String deriving (Show, Read, Eq, Ord)

day07a :: IO ()
day07a = solve07a "input/day07.txt"

ex07a :: IO ()
ex07a = solve07a "input/example07.txt"

solve07a :: FilePath -> IO ()
solve07a file = do
  input <- readFile file
  let locs = makeLocationMap $ lines input
  print $ findLocation locs "SHOVEL"

ex07b :: IO ()
ex07b = solve07b "input/example07.txt"
solve07b :: FilePath -> IO ()
solve07b file = do
  input <- readFile file
  let locs =  complementLoactionMap $makeLocationMap $ lines input
  print locs

splitIs :: [Char] -> [[Char]]
splitIs = splitOn " is "

addCoords :: (Num a, Num b) => a -> b -> (a, b) -> (a, b)
addCoords x y (v, w) = (x + v, y + w)
betweenCoords :: (Integral a, Integral b) => (a, b) -> (a, b) -> (a, b)

betweenCoords (x, y) (v, w) = ((x + v) `div` 2, (y + w) `div` 2)

findLocation :: M.Map String Location -> String -> (Int, Int)
findLocation m x = case M.lookup x m of
  Just (At i j) -> (i, j)
  Just (From y i j) -> addCoords i j $ findLocation m y
  Just (Between s t) -> betweenCoords (findLocation m s) (findLocation m t)
  Nothing -> (0, 0)

findLocation' :: M.Map String Location -> String -> (Int, Int)
findLocation' m x = case M.lookup x m of
  Just (At i j) -> (i, j)
  Just (From y i j) -> addCoords i j $ findLocation m y
  Just (Between s t) -> betweenCoords (findLocation m s) (findLocation m t)
  Nothing -> (0, 0)

list2tuple :: [b] -> (b, b)
list2tuple x = (head x, last x)

makeAtLoc :: [Char] -> Location
makeAtLoc = uncurry At . list2tuple . (map read) . (splitOn ",") . (drop 3)

makeBetweenLoc :: [Char] -> Location
makeBetweenLoc = uncurry Between . list2tuple . (splitOn " and ") . (drop 8)

makeFromLoc :: [Char] -> Location
makeFromLoc s =
  let parts = splitOn " from " s
      coords = (map readAsNumber . splitOn "," . head) parts
   in From (last parts) (head coords) (last coords)

readAsNumber :: Read a => [Char] -> a
readAsNumber s
  | "+" `isPrefixOf` s = read (drop 1 s)
  | otherwise = read s

parseAsLocation :: [Char] -> Location
parseAsLocation s
  | "at" `isPrefixOf` s = makeAtLoc s
  | "between" `isPrefixOf` s = makeBetweenLoc s
  | otherwise = makeFromLoc s

location :: [Char] -> ([Char], Location)
location s = (head (splitIs s), parseAsLocation (last (splitIs s)))

makeLocationMap :: [[Char]] -> M.Map [Char] Location
makeLocationMap = M.fromList . map location

complementLoactionMap m = M.unionsWith S.union [m',alt1, alt2]
    where m' = M.map S.singleton m
          alt1 =  M.map S.singleton $ M.foldrWithKey (\k v m -> uncurry M.insert  (complementLocation k v) m) M.empty m
          alt2 =  M.map S.singleton $ M.foldrWithKey (\k v m -> uncurry M.insert  (complementLocation' k v) m) M.empty m

keysWithX :: M.Map [Char] a -> [[Char]]
keysWithX m = filter (isInfixOf "X") $ M.keys m

complementLocation k (At i j) = (k, At i j)
complementLocation k (From a x y) = (a, From k (-1*x) (-1*y))
complementLocation k (Between a b) = (a, FromBetw b k)

complementLocation' k (Between a b) = (b, FromBetw a k)
complementLocation' k x = (k, x)