solve :: Int -> Int
solve n = 3 * n * n + 2 * sum insideGrid
  where
    insideGrid = [ min (x * g `div` y) ((n - y) * g `div` x) 
                 | x <- [1..n]
                 , y <- [1..n]
                 , let g = gcd x y
                 ]

main :: IO ()
main = print (solve 50)