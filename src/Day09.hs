module Day09 (ex09a, day09a) where

import Common
import qualified Data.Map as M
import Data.List(foldl')

data Tile = F |S|L|J|V|H|U|O deriving (Eq)

instance Show Tile where 
    show F = "F"
    show S = "7"
    show L = "L"
    show J = "J"
    show V = "|"
    show H = "-"
    show U = "."
    show O = "#"

day09a :: IO ()
day09a = solve09a "input/day09.txt"

ex09a :: IO ()
ex09a = solve09a "input/example09.txt"

solve09a :: FilePath -> IO ()
solve09a file = do
    input <- readFile file
    let m =  M.map fromChar $ M.fromList $addCoordinates $ lines input
    print $ M.foldlWithKey calcCost 0 $ updateMap m

fromChar 'F' = F 
fromChar '7' = S  
fromChar 'L' = L 
fromChar 'J' = J
fromChar '|' = V 
fromChar '-' = H
fromChar '.' = U
fromChar '#' = O

connectsRight F = True
connectsRight L = True
connectsRight H = True
connectsRight _ = False

connectsLeft S = True
connectsLeft J = True
connectsLeft H = True
connectsLeft _ = False

connectsTop V = True
connectsTop L = True
connectsTop J = True
connectsTop _ = False

connectsBottom V = True
connectsBottom F = True
connectsBottom S = True
connectsBottom _ = False

connectsBottomMaybe Nothing = Just False
connectsBottomMaybe (Just U) = Nothing
connectsBottomMaybe (Just x) = Just (connectsBottom x)

connectsTopMaybe Nothing = Just False
connectsTopMaybe (Just U) = Nothing
connectsTopMaybe (Just x) = Just (connectsTop x)

connectsLeftMaybe Nothing = Just False
connectsLeftMaybe (Just U) = Nothing
connectsLeftMaybe (Just x) = Just (connectsLeft x)

connectsRightMaybe Nothing = Just False
connectsRightMaybe (Just U) = Nothing
connectsRightMaybe (Just x) = Just (connectsRight x)

printTime F = 5
printTime S = 7
printTime L = 11
printTime J = 13
printTime V = 2
printTime H = 3
printTime _ = 0

-- connections are tested clockwise starting left
connector [Just True, Just True, _, _] = J
connector [_, _, Just False, Just False] = J
connector [_, Just False, _, Just False] = H
connector [Just True, _, Just True, _] = H
connector [Just True, _, _, Just True] = S
connector [_, Just False, Just False, _] = S
connector [Just False, _, _, Just False] = L
connector [_, Just True, Just True, _] = L
connector [_, Just True, _, Just True]= V
connector [Just False, _, Just False, _]= V
connector [_, _, Just True, Just True] = F
connector [Just False, Just False, _, _] = F
connector _ = U

neighbours (x,y) = [(x-1,y),(x, y-1), (x+1, y), (x,y+1)]

testConnects = zipWith ($) [connectsRightMaybe, connectsBottomMaybe, connectsLeftMaybe, connectsTopMaybe]

filterUnknown = M.filter (==U)

updateMap m = go 0 m
    where go lenPrev mp 
            |(((M.size . filterUnknown) mp) == lenPrev )= mp
            |otherwise = go ((M.size . filterUnknown) mp) newmp
                where 
                    newmp = foldl' insertConnector mp unknownLocs
                    unknownLocs = (M.keys . filterUnknown) mp
                    findConnector = connector . testConnects .map (flip (M.lookup) mp) . neighbours
                    insertConnector m' k = M.insert k (findConnector k) m'

calcCost c (x,y) tile = c + (1 + (1000 * (x-1)) + (y-1)) * printTime tile