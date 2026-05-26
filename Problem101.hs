
u :: Integer -> Integer
u n = sum [(-1)^i * n^i | i <- [0..10]]

choose :: Integer -> Integer -> Integer
choose n k
  | k < 0 || k > n = 0
  | k == 0         = 1
  | k * 2 > n      = choose n (n - k)
  | otherwise      = product [n - k + 1 .. n] `div` product [1 .. k]


fit :: Integer -> [Integer] -> Integer
fit k ys = sum [ sign i * choose k (i - 1) * (ys !! fromIntegral (i - 1)) | i <- [1..k] ]
  where
    sign i = if even (k - i) then 1 else -1

main :: IO ()
main = do
    let sequenceY = [u n | n <- [1..10]]
    
    let sumOfFITs = sum [fit k sequenceY | k <- [1..10]]
    
    putStrLn $ "Сумма FIT для BOP: " ++ show sumOfFITs