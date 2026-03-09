divisoresPropios :: Integer -> [Integer]
divisoresPropios n = [x | x <- [1..(n-1)], n `mod` x == 0]

sumaDivisoresPropios :: Integer -> Integer
sumaDivisoresPropios n = sum (divisoresPropios n)

clasificarNumero :: Integer -> String
clasificarNumero n
    | n <= 0    = "Error: El número debe ser positivo"
    | suma == n = "Perfecto"
    | suma > n  = "Abundante"
    | suma < n  = "Deficiente"
    where suma = sumaDivisoresPropios n

main :: IO ()
main = do
    putStrLn "=== Clasificador de Números ==="
    putStrLn "Determina si un número es abundante, deficiente o perfecto"
    putStrLn ""
    putStr "Ingrese un número entero positivo: "
    input <- getLine
    let numero = read input :: Integer
    let clasificacion = clasificarNumero numero
    let suma = sumaDivisoresPropios numero
    let divisores = divisoresPropios numero
    
    putStrLn ""
    putStrLn $ "Número: " ++ show numero
    putStrLn $ "Divisores propios: " ++ show divisores
    putStrLn $ "Suma de divisores: " ++ show suma
    putStrLn $ "Clasificación: " ++ clasificacion
    putStrLn ""
    
    putStrLn "Algunos ejemplos:"
    putStrLn $ "6 es " ++ clasificarNumero 6 ++ " (1+2+3 = 6)"
    putStrLn $ "12 es " ++ clasificarNumero 12 ++ " (1+2+3+4+6 = 16)"
    putStrLn $ "8 es " ++ clasificarNumero 8 ++ " (1+2+4 = 7)"
