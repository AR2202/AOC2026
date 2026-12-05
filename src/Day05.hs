module Day05 (replaceAll, toOct, press, Button(..), pressAll, press3, inp, allNumbers) where

import qualified Data.Set as S

data Button = Number Int | Mult Int | Div Int  |Replace Int Int | Oct | Bksp deriving (Show, Read, Eq)

press number (Number i) = 10 * number + i
press number (Mult i) = number * i
press number (Div i) = number `div` i
press number (Replace i j) = replaceAll number i j
press number Oct = toOct number
press number Bksp = number `div` 10

pressIfSmall number button =let pressed = press number button in if pressed >= 10000 then number else pressed
replaceAll a i j
    |a `div` 10 == 0 = replace a i j
    |otherwise = replace (a `mod` 10) i j + 10 * replaceAll (a `div` 10) i j

replace a i j = if a == i then j else a

toOct a 
    |a<8 = a
    |otherwise = a `mod` 8 + 10* toOct (a `div` 8) 

pressAll buttons a = foldl (\y x -> S.insert(press a x) y) S.empty  buttons
pressAll' buttons a = foldl (\y x -> S.insert(pressIfSmall a x) y) S.empty  buttons
pressInf buttons = iterate  ( S.unions . S.map (pressAll buttons)) (S.singleton 0)
press3 buttons = pressInf buttons !!3

inp = [Number 4, Mult 9, Number 6, Div 2, Replace 1 9, Mult 7, Replace 0 9, Oct, Bksp]

allNumbers buttons = go S.empty (S.singleton 0)
    where 
        go seen todo
         |todo == S.empty = seen
         |otherwise = go  (S.union next seen) (S.difference next seen)
            where next = ( S.unions . S.map (pressAll' buttons))  todo 