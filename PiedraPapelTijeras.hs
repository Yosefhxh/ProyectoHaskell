quienGana :: Int -> Int -> String
quienGana j1 j2
    | j1 == j2          = "Empate"
    | j1 == 1 && j2 == 3 = "Gana Jugador 1 (Piedra rompe Tijeras)"
    | j1 == 2 && j2 == 1 = "Gana Jugador 1 (Papel envuelve Piedra)"
    | j1 == 3 && j2 == 2 = "Gana Jugador 1 (Tijeras cortan Papel)"
    | otherwise          = "Gana Jugador 2"

jugar :: Int -> Int -> IO ()
jugar a b = putStrLn $ "Jugador 1 elige: " ++ show a ++ ", Jugador 2 elige: " ++ show b ++ " -> " ++ resultado
  where
    resultado
        | a == b          = "¡ES UN EMPATE!"
        | (a==1 && b==3) || (a==2 && b==1) || (a==3 && b==2) = "¡GANA EL JUGADOR 1!"
        | otherwise       = "¡GANA EL JUGADOR 2!"