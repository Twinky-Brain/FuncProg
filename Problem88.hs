import qualified Data.IntMap.Strict as M
import Data.List (nub)


limit :: Int
limit = 12000


maxN :: Int
maxN = limit * 2




generate :: Int -> Int -> Int -> Int -> [(Int, Int)]
generate p s c start = current ++ concat nexts
  where
    k = p - s + c
    
 
    current = if c > 1 && k <= limit then [(k, p)] else []
    

    nexts = [ generate (p * i) (s + i) (c + 1) i
            | i <- [start .. maxN `div` p] ]

main :: IO ()
main = do


    let minNs = M.fromListWith min (generate 1 0 0 2)
        

    let uniqueMinNs = nub [minNs M.! k | k <- [2..limit]]
        
    print (sum uniqueMinNs)