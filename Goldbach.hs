esPrimo :: Int -> Bool
esPrimo n
  | n < 2 = False
  | n == 2 = True
  | even n = False
  | otherwise = null [x | x <- [3,5 .. limite], n `mod` x == 0]
  where
    limite = floor (sqrt (fromIntegral n :: Double))

goldbach :: Int -> Maybe (Int, Int)
goldbach n
  | n <= 2 || odd n = Nothing
  | otherwise = buscar [2 .. n `div` 2]
  where
    buscar [] = Nothing
    buscar (p : ps)
      | esPrimo p && esPrimo (n - p) = Just (p, n - p)
      | otherwise = buscar ps

paresEnRango :: Int -> Int -> [Int]
paresEnRango a b = [n | n <- [min a b .. max a b], n > 2, even n]

mostrarResultado :: Int -> IO ()
mostrarResultado n =
  case goldbach n of
    Just (p, q) -> putStrLn (show n ++ " = " ++ show p ++ " + " ++ show q)
    Nothing -> putStrLn ("No se encontró descomposición para " ++ show n)

main :: IO ()
main = do
  putStrLn "Comprobación de la conjetura de Goldbach en un rango"
  putStr "Ingrese el límite inferior: "
  infStr <- getLine
  putStr "Ingrese el límite superior: "
  supStr <- getLine

  let inferior = read infStr :: Int
      superior = read supStr :: Int
      pares = paresEnRango inferior superior

  if null pares
    then putStrLn "No hay números pares mayores que 2 en el rango dado."
    else do
      putStrLn "Resultados:"
      mapM_ mostrarResultado pares
