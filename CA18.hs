doubleAndIncrement :: [Int] -> [Int]
doubleAndIncrement nums = map (\x -> x * 2 + 1) nums
    -- Uses map with an anonymous function to double each number and increment by 1.

composeTransform :: [Int] -> [Int]
composeTransform = reverseTR . filter (>=0) . map (*2)

    -- Uses function composition to define a pipeline: reverse the list, remove negatives, and then double each number.

sumPositives :: [Int] -> Int
sumPositives nums = sum $ filter (\x -> x > 0) nums 

    -- Uses filter with an anonymous function to keep only positives, then sums them using $.

factorial :: Int -> Int
factorial n = fact n 1
  where
    fact 0 val = val
    fact n val = fact (n - 1) (val * n)
    
    -- Implements tail-recursive factorial.

lengthTR :: [a] -> Int
lengthTR arr = size arr
  where
   size [] = 0
   size (x:xs) = 1 + size xs
   
  -- Tail-recursive list length.

reverseTR :: [a] -> [a]
reverseTR arr = reverse arr []
  where
    reverse [] result = result
    reverse (x:xs) result = reverse xs (x:result)

    -- Tail-recursive list reversal.


main :: IO ()

main = do

    let nums = [3, -2, 5, 0, -7, 8]

    putStrLn $ "Original list: " ++ show nums

    putStrLn $ "Double and increment: " ++ show (doubleAndIncrement nums)

    putStrLn $ "Compose transform: " ++ show (composeTransform nums)

    putStrLn $ "Sum of positives: " ++ show (sumPositives nums)

    putStrLn $ "Factorial of 5: " ++ show (factorial 5)

    putStrLn $ "Length of list: " ++ show (lengthTR nums)

    putStrLn $ "Reversed list: " ++ show (reverseTR nums)