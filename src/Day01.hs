module Day01 (ex01a, day01a, ex01b, day01b) where

import Data.List
import Data.Ord

day01a = solve01a "input/day01.txt"
ex01a = solve01a "input/example01.txt"
day01b = solve01b "input/day01.txt"
ex01b = solve01b "input/example01.txt"
day01 filepath = do
    input<-readFile filepath
    let inputlns = lines input
    let ids = map readInt inputlns
    let sorted = sort ids
    let grouped = group sorted
    let lengthsorted = sortBy (comparing length) grouped
    return lengthsorted
    
solve01a filepath = solve reverse filepath
solve01b filepath = solve id filepath
solve f filepath = fmap (product . map head . take 3 . f ) (day01 filepath) 


readInt :: String -> Int
readInt = read