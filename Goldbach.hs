esPrimo :: Int -> Bool
esPrimo n
    | n < 2     = False
    | otherwise = null [x | x <- [2..floor(sqrt(fromIntegral n))], n `mod` x == 0]

parejaGoldbach :: Int -> (Int, Int)
parejaGoldbach n = head [(p, n - p) | p <- [2..n], esPrimo p, esPrimo (n - p)]

rangoGoldbach :: Int -> Int -> IO ()
rangoGoldbach a b = mapM_ (putStrLn . mostrar) [n | n <- [a..b], even n, n > 2]
  where
    mostrar n = let (p1, p2) = parejaGoldbach n 
                in show n ++ " = " ++ show p1 ++ " + " ++ show p2
