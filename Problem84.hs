import System.Random
import Data.List (sortOn, group, sort)
import Data.Ord (Down(..))

data GameState = GameState
  { pos     :: Int
  , doubles :: Int
  } deriving (Show)

drawCC :: Int -> Int -> Int
drawCC current card
  | card == 1 = 0
  | card == 2 = 10
  | otherwise = current

drawCH :: Int -> Int -> Int -> Int
drawCH current card nextCC_card
  | card == 1 = 0
  | card == 2 = 10
  | card == 3 = 11
  | card == 4 = 24
  | card == 5 = 39
  | card == 6 = 5
  | card == 7 || card == 8 = nextR current
  | card == 9 = nextU current
  | card == 10 = 
      let back3 = (current - 3 + 40) `mod` 40
      in if back3 == 33 then drawCC back3 nextCC_card else back3
  | otherwise = current

nextR :: Int -> Int
nextR p
  | p == 7  = 15
  | p == 22 = 25
  | p == 36 = 5
  | otherwise = 5

nextU :: Int -> Int
nextU p
  | p == 7 || p == 36 = 12
  | p == 22 = 28
  | otherwise = 12

simulate :: Int -> [Int] -> GameState -> [Int]
simulate 0 _ _ = []
simulate n (d1:d2:cc:ch:rest) st
  | newDoubles == 3 = 10 : simulate (n - 1) rest (GameState 10 0)
  | finalPos == 30  = 10 : simulate (n - 1) rest (GameState 10 newDoubles)
  | otherwise       = finalPos : simulate (n - 1) rest (GameState finalPos newDoubles)
  where
    isDouble = d1 == d2
    newDoubles = if isDouble then doubles st + 1 else 0
    nextPos = (pos st + d1 + d2) `mod` 40
    finalPos = case nextPos of
      p | p `elem` [2, 17, 33] -> drawCC p cc
      p | p `elem` [7, 22, 36] -> drawCH p ch cc
      p -> p
simulate _ _ _ = []

main :: IO ()
main = do
  gen <- newStdGen
  let dice   = randomRs (1, 4) gen   :: [Int]
  let cards  = randomRs (1, 16) gen  :: [Int]
  
  let rngStream = concat [ [d1, d2, c1, c2] | ((d1, d2), (c1, c2)) <- zip (pairs dice) (pairs cards) ]
        where pairs (x:y:xs) = (x,y) : pairs xs; pairs _ = []

  let history = simulate 1000000 rngStream (GameState 0 0)
  
  let freq = map (\x -> (head x, length x)) . group . sort $ history
  let top3 = take 3 $ sortOn (Down . snd) freq
  
  putStrLn $ "Наибольшие попадания (Поле, Количество попаданий): " ++ show (top3 :: [(Int, Int)])
  
  let modalString = concatMap (pad . fst) top3
      pad n = if n < 10 then "0" ++ show n else show n
      
  putStrLn $ "Шестизначная модальная строка: " ++ modalString