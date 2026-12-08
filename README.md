safeHead :: [a] -> Maybe a
safeHead []    = Nothing
safeHead (x:_) = Just x

safeDiv :: (Eq a, Fractional a) => a -> a -> Maybe a
safeDiv _ 0 = Nothing
safeDiv x y = Just (x / y)

mkMultiplier :: Num a => a -> (a -> a)h
mkMultiplier k = \x -> k * x

applyTwice :: (a -> a) -> a -> a
applyTwice f x = f (f x)

myMap :: (a -> b) -> [a] -> [b]
myMap _ []     = []
myMap f (x:xs) = f x : myMap f xs

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter _ [] = []
myFilter p (x:xs)
  | p x       = x : myFilter p xs
  | otherwise = myFilter p xs

avg :: (Fractional a) => [a] -> Maybe a
avg [] = Nothing
avg xs = Just (sum xs / fromIntegral (length xs))

processList :: [Int] -> [Int]
processList = take 3 . map (^ (2 :: Int)) . filter odd

findIndex :: Eq a => a -> [a] -> Maybe Int
findIndex x = go 0
  where
    go _ []     = Nothing
    go i (y:ys)
      | x == y    = Just i
      | otherwise = go (i + 1) ys

applyAll :: [a -> a] -> a -> a
applyAll fs x = foldl (\acc f -> f acc) x fs

binarySearch :: Ord a => [a] -> a -> Maybe Int
binarySearch xs target = go 0 (length xs - 1)
  where
    go lo hi
      | lo > hi   = Nothing
      | otherwise =
          let mid = (lo + hi) `div` 2
              v   = xs !! mid
          in case compare target v of
               EQ -> Just mid
               LT -> go lo (mid - 1)
               GT -> go (mid + 1) hi

quickSort :: Ord a => [a] -> [a]
quickSort []     = []
quickSort (p:xs) = quickSort smaller ++ [p] ++ quickSort larger
  where
    smaller = filter (< p) xs
    larger  = filter (>= p) xs

type Peg  = String
type Move = (Peg, Peg)

hanoi :: Int -> Peg -> Peg -> Peg -> [Move]
hanoi 0 _ _ _ = []
hanoi n from to tmp =
  hanoi (n - 1) from tmp to ++ [(from, to)] ++ hanoi (n - 1) tmp to from

main :: IO ()
main = do
  putStrLn "Завдання 1"
  print (safeHead [10, 20, 30 :: Int])
  print (safeHead ([] :: [Int]))

  putStrLn "Завдання 2"
  print (safeDiv 10 2 :: Maybe Double)
  print (safeDiv 7 0 :: Maybe Double)

  putStrLn "Завдання 3"
  let double = mkMultiplier 2
      triple = mkMultiplier 3
  print (double 5 :: Int)
  print (triple 4 :: Int)

  putStrLn "Завдання 4"
  print (applyTwice (+ 1) (3 :: Int))
  print (applyTwice (* 2) (4 :: Int))

  putStrLn "Завдання 5"
  print (myMap (* 2) [1, 2, 3 :: Int])
  print (myMap show [1, 2, 3 :: Int])

  putStrLn "Завдання 6"
  print (myFilter even [1 .. 10 :: Int])
  print (myFilter (> 3) [1, 2, 3, 4, 5 :: Int])

  putStrLn "Завдання 7"
  print (avg [1, 2, 3, 4 :: Double])
  print (avg ([] :: [Double]))

  putStrLn "Завдання 8"
  print (processList [1 .. 10])
  print (processList [2, 4, 6])

  putStrLn "Завдання 9"
  print (findIndex 3 [1, 2, 3, 4 :: Int])
  print (findIndex 9 [1, 2, 3 :: Int])

  putStrLn "Завдання 10"
  print (applyAll [(* 2), (+ 1), (^ (2 :: Int))] (3 :: Int))
  print (applyAll [negate, abs] (-5 :: Int))

  putStrLn "Завдання 11"
  print (binarySearch [1, 3, 5, 7, 9 :: Int] 5)
  print (binarySearch [1, 3, 5, 7, 9 :: Int] 4)
  print (binarySearch ([] :: [Int]) 10)

  putStrLn "Завдання 12"
  print (quickSort [3, 1, 4, 1, 5, 9, 2 :: Int])
  print (quickSort ([] :: [Int]))
  print (quickSort [1 :: Int])

  putStrLn "Завдання 13"
  print (hanoi 2 "A" "C" "B")
  print (hanoi 3 "L" "R" "M")
