module Day08 (ex08a, day08a, atPos, findLetter, findPw) where

day08a :: IO ()
day08a = solve08a "input/day08.txt"

ex08a :: IO ()
ex08a = solve08a "input/example08.txt"

solve08a :: FilePath -> IO ()
solve08a file = do
  input <- readFile file
  let inpData = map (drop 2 . dropWhile (/= ':')) $ lines input
  let startStr = head inpData
  let startPos = read $ inpData !! 1
  let len = read $ last inpData
  let extended = extendString startStr 1 (startPos + len - 1 - length startStr)
  let pw = take len $ drop (startPos - 1) extended
  print pw
  -- part 2
  print $ findPw (startPos + 100000000000000) len startStr

extendString :: [a] -> Int -> Int -> [a]
extendString current step remLen =
  if remLen <= 0
    then current
    else extendString (current ++ reverse ((take step . drop (step - 1)) current)) (step + 1) (remLen - step)

atPos :: Int -> String -> Int
atPos x s =
  let a = x - length s
      n = floor (0.5 * sqrt (fromIntegral (8 * a + 1)) - 0.5)
      rem = a - ((n * (n + 1)) `div` 2)
   in if rem == 0 then n else 2 * (n + 1) - rem

findLetter :: Int -> [Char] -> Char
findLetter x s = if x <= length s then s !! (x - 1) else findLetter (atPos x s) s

findPw :: (Eq t, Num t) => Int -> t -> [Char] -> [Char]
findPw x 0 s = []
findPw x len s = findLetter x s : findPw (x + 1) (len - 1) s