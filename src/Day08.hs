module Day08 (ex08a, day08a) where


day08a :: IO ()
day08a = solve08a "input/day08.txt"

ex08a :: IO ()
ex08a = solve08a "input/example08.txt"

solve08a :: FilePath -> IO ()
solve08a file = do
  input <- readFile file
  let inpData = map (drop 2 . dropWhile (/=':')) $ lines input
  let startStr = head inpData
  let startPos = read $ inpData !! 1
  let len = read $ last inpData
  let extended = extendString startStr 1 (startPos + len - 1 - length startStr)
  let pw = take len $ drop (startPos - 1) extended
  print  pw


extendString current step remLen = if remLen <= 0 
    then current
    else extendString (current ++ reverse ((take step . drop (step-1)) current))  (step + 1) (remLen - step)