solve :: Integer -> Integer
solve limit = go 2 7 1 0
  where
    go uPrev uCurr sign acc
      | p > limit = acc
      | otherwise = go uCurr uNext (-sign) (acc + p)
      where
        p = 2 * uCurr + 2 * sign
        uNext = 4 * uCurr - uPrev

main :: IO ()
main = do
    let limit = 1000000000
    print $ solve limit