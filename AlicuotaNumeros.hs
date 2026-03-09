analizarNumero :: Int -> IO ()
analizarNumero n = putStrLn $ "El numero " ++ show n ++ " es " ++ clasificar n
  where
    divisores = [x | x <- [1..n-1], n `mod` x == 0]
    suma = sum divisores
    clasificar x
        | suma == x = "PERFECTO (Suma: " ++ show suma ++ ")"
        | suma > x  = "ABUNDANTE (Suma: " ++ show suma ++ ")"
        | otherwise = "DEFICIENTE (Suma: " ++ show suma ++ ")"