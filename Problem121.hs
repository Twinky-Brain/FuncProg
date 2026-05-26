
multiplyPoly :: [Integer] -> Integer -> [Integer]
multiplyPoly coeffs i = zipWith (+) shifted scaled
  where
    shifted = 0 : coeffs                   
    scaled  = map (* i) coeffs ++ [0]      


solve :: Int -> Integer
solve turns = 
    let 
        
        finalCoeffs = foldl multiplyPoly [1] [1 .. fromIntegral turns]
        
        
        denominator = sum finalCoeffs
        
        
        
        winningNumerator = sum $ drop (turns `div` 2 + 1) finalCoeffs
        
    in 
        denominator `div` winningNumerator

main :: IO ()
main = do
    let turns = 15
    print $ solve turns