{-# LANGUAGE FlexibleContexts #-}
module Day06 (ex06a, day06a) where
import qualified Data.Map as M
import Data.List.Split
import Data.List(nub)
import qualified Data.Set as S

day06a :: IO ()
day06a = solve06a "input/day06.txt"

ex06a :: IO ()
ex06a = solve06a "input/example06.txt"

-- day06b :: IO ()
-- day06b = solve06b "input/day06.txt"

-- ex06b :: IO ()
-- ex06b = solve06b "input/example06b.txt"

solve06a :: FilePath -> IO ()
solve06a file = do
  input <- readFile file
  let m = makeUndirectional $ parse2map $lines input

  print $ shortestPathsFromMap m
  print $ findCenter m

list2tuple [] = ([],S.empty)
list2tuple xs = (head xs, S.fromList(splitOn "," (last xs)))

parse2tuple l =  list2tuple $ splitOn "-" l
parse2map  = M.fromList .  map parse2tuple
insertIfMissing k m connection = case M.lookup connection m of
    Nothing -> M.insert connection (S.singleton k) m
    Just s -> M.insert connection (S.insert k s) m
insertAll k connections m = S.foldl' (insertIfMissing  k)m connections

makeUndirectional m = M.foldrWithKey insertAll m m



interiorExterior  = M.partition ((==) 4 . S.size) 

shortestPath2Edge interiormap edgemap shortest k
    |M.member k edgemap = shortest
    |otherwise = minimum 
        $ S.map (shortestPath2Edge interiormap edgemap (shortest + 1)) (M.findWithDefault S.empty k interiormap)

equalFromEdge' m k = S.size paths == 1
    where paths = S.map ( flip (M.findWithDefault 0) shortestPathMap) neighbours
                    
          neighbours = M.findWithDefault S.empty k m
          shortestPathMap = shortestPathsFromMap m

-- equalFromEdge interiormap edgemap k = S.size paths == 1
--     where paths = S.map (shortestPath2Edge interiormap edgemap 1) 
--                     (M.findWithDefault S.empty k interiormap)

findCenter m = go m (M.keys interiormap) 
    where (interiormap, edgemap) = interiorExterior m
          go m (x:xs)
            |equalFromEdge' m x = x
            |otherwise = go m xs


-- shortestPaths2Edge m seen paths node =
--     case M.lookup node paths of 
--         Just x -> paths
--         Nothing -> let 
--                         nextnodes = S.difference neighbours seen
--                         neighbours = M.findWithDefault S.empty node m
--                         newpaths = S.foldl' (shortestPaths2Edge m (S.insert node seen)) paths nextnodes
--                         newinsert = if S.null nextnodes then 1+ M.1 + (S.findMin 
--                                     $ S.map (flip (M.findWithDefault 100000 ) newpaths) 
--                                     nextnodes)
--                     in M.insert node newinsert newpaths
shortestPathsFromMap m = shortestPaths m paths todo 1
    where (_,edgemap) = interiorExterior m
          paths = M.empty
          todo = S.fromList $ M.keys edgemap
shortestPaths m paths todo n 
    |S.null todo = paths
    |otherwise = shortestPaths m newpaths newtodo (n+1)
        where newpaths = S.foldl (\mp x -> M.insert x n mp) paths todo
              newtodo = S.difference 
                (S.unions $ S.map (\x-> M.findWithDefault S.empty x m) todo) 
                (S.fromList $ M.keys paths)
-- allShortestPaths2Edge :: M.Map String (S.Set String) -> M.Map String Int
-- allShortestPaths2Edge m = 
--     let 
--         (interiormap, edgemap) = interiorExterior m
--     in M.foldrWithKey (\n v mp -> shortestPaths2Edge m S.empty mp n ) (M.map (const 1)edgemap) interiormap