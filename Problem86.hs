isSquare :: Int -> Bool
isSquare n = root * root == n
  where 
    root = round (sqrt (fromIntegral n :: Double))

solutionsForC :: Int -> Int
solutionsForC c = sum [ pairs k c | k <- [2 .. 2*c], isSquare (c*c + k*k) ]
  where
    pairs k c_val
      | k <= c_val = k `div` 2
      | otherwise  = (k `div` 2) - (k - c_val) + 1

solve :: Int -> Int
solve target = go 1 0
  where
    go c acc
      | newAcc > target = c
      | otherwise       = go (c + 1) newAcc
      where 
        newAcc = acc + solutionsForC c

main :: IO ()
main = do
    let target = 1000000
    let result = solve target
    putStrLn $ "Наименьшее значение M: " ++ show result