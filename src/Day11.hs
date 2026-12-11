module Day11 (ex11a, day11a, ex11b, day11b) where

import Data.List (foldl')
import Data.List.Split (splitOn)
import qualified Data.Set as S

data Condition = Less | Greater deriving (Show, Eq)

data AST
  = If Condition Int AST
  | Add Int
  | Sub Int
  deriving (Show, Eq)

day11a :: IO ()
day11a = solve11a "input/day11.txt"

ex11a :: IO ()
ex11a = solve11a "input/example11.txt"

day11b :: IO ()
day11b = solve11b "input/day11.txt"

ex11b :: IO ()
ex11b = solve11b "input/example11.txt"

solve11a :: FilePath -> IO ()
solve11a file = do
  input <- readFile file
  let inst = lines input
  let assigned = map (last . splitOn (" = ")) inst
  let asts = map parseInstruction assigned
  let res = foldl' eval 2026 asts
  print res

solve11b :: FilePath -> IO ()
solve11b file = do
  input <- readFile file
  let inst = lines input
  let assigned = map (last . splitOn (" = ")) inst
  let asts = map parseInstruction assigned
  let backwards = reverse asts
  let res = foldl' evalBackwards' (S.singleton 2026) backwards
  print $ length res

parseCondition s = if head s == '<' then Less else Greater

parseCalc s =
  if length addls == 2
    then Add ((read . last) addls)
    else Sub ((read . head) subls)
  where
    addls = splitOn (" + ") s
    subls = splitOn (" - ") s

parseIf s =
  if length ifls == 2
    then Just $ If (parseCondition (last ifls)) ((read . drop 1 . last) ifls) ((parseCalc . head) ifls)
    else Nothing
  where
    ifls = splitOn (" if acc ") s

parseInstruction s = case parseIf s of
  Nothing -> parseCalc s
  Just x -> x

eval acc (Add x) = acc + x
eval acc (Sub x) = x - acc
eval acc (If Less x b) = if acc < x then eval acc b else acc
eval acc (If Greater x b) = if acc > x then eval acc b else acc

evalBackwards acc (Add x) = S.singleton (acc - x)
evalBackwards acc (Sub x) = S.singleton (x - acc)
evalBackwards acc (If Less x b) =
  let s1 =
        if S.findMin (evalBackwards acc b) < x
          then evalBackwards acc b
          else S.empty
      s2 =
        if acc >= x
          then S.singleton acc
          else S.empty
   in S.union s1 s2
evalBackwards acc (If Greater x b) =
  let s1 =
        if S.findMin (evalBackwards acc b) > x
          then evalBackwards acc b
          else S.empty
      s2 =
        if acc <= x
          then S.singleton acc
          else S.empty
   in S.union s1 s2


evalBackwards' accSet (Add x) = S.map (\acc -> acc - x) accSet
evalBackwards' accSet (Sub x) = S.map (\acc -> x - acc) accSet
evalBackwards' accSet (If Less x (Add y)) = let s1 =  S.filter (\acc -> acc >= x ) accSet
                                                s2 = S.filter(< x) $S.map  (\acc -> acc - y)  accSet
                                            in S.union s1 s2
evalBackwards' accSet (If Less x (Sub y)) = let s1 =  S.filter (\acc -> acc >= x ) accSet
                                                s2 = S.filter(< x) $S.map  (\acc -> y - acc) accSet
                                            in S.union s1 s2
evalBackwards' accSet (If Greater x (Add y)) = let s1 =  S.filter (\acc -> acc <= x ) accSet
                                                   s2 = S.filter (>x) $ S.map  (\acc -> acc - y) accSet
                                            in S.union s1 s2
evalBackwards' accSet (If Greater x (Sub y)) = let s1 =  S.filter (\acc -> acc <= x ) accSet
                                                   s2 = S.filter (>x) $ S.map (\acc -> y - acc)  accSet
                                            in S.union s1 s2
evalBackwardsSet set inst = S.unions $ S.map ((flip evalBackwards) inst) set