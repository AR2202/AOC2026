module Day07 (ex07a, day07a) where

import qualified Data.Map as M
import Data.List.Split(splitOn)
import Data.List

data Location = At Int Int | From String Int Int | Between String String deriving (Show, Read, Eq)

day07a :: IO ()
day07a = solve07a "input/day07.txt"

ex07a :: IO ()
ex07a = solve07a "input/example07.txt"


solve07a :: FilePath -> IO ()
solve07a file = do
    input<-readFile file
    let locs =  makeLocationMap $ lines input
    print $ findLocation locs "SHOVEL"



splitIs = splitOn " is "

addCoords x y (v,w) = (x+v, y+w) 

betweenCoords (x,y) (v,w) = ((x+v) `div`2, (y+w)`div`2)

findLocation m x = case M.lookup x m of 
    Just (At i j) -> (i, j)
    Just (From y i j) -> addCoords i j $ findLocation m y
    Just (Between s t) -> betweenCoords (findLocation m s) (findLocation m t)
    Nothing -> (0,0)
list2tuple x = (head x, last x)
makeAtLoc = uncurry At . list2tuple . (map read) . (splitOn ",") . (drop 3 )
makeBetweenLoc = uncurry Between . list2tuple . (splitOn " and ") . (drop 8)
makeFromLoc s = let parts = (splitOn " from ") s 
                    coords = ((map readAsNumber) . (splitOn ",") . head) parts
                in From (last parts) (head coords) (last coords)
readAsNumber s
    |"+" `isPrefixOf` s = read (drop 1 s)
    |otherwise = read s
parseAsLocation s 
    |"at" `isPrefixOf` s = makeAtLoc s
    |"between" `isPrefixOf` s = makeBetweenLoc s
    |otherwise  = makeFromLoc s 
location s = (head (splitIs s) , parseAsLocation (last(splitIs s)))
makeLocationMap = M.fromList . map location
keysWithX m = filter (isInfixOf "X") $ M.keys m