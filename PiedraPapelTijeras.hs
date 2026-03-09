-- Programa de Piedra, Papel o Tijeras
-- 1 = Piedra, 2 = Papel, 3 = Tijeras
-- Determina el ganador entre dos jugadores

-- Tipo de dato para representar las opciones
data Jugada = Piedra | Papel | Tijeras deriving (Eq, Show)

-- Convertir número a jugada
numeroAJugada :: Int -> Maybe Jugada
numeroAJugada 1 = Just Piedra
numeroAJugada 2 = Just Papel
numeroAJugada 3 = Just Tijeras
numeroAJugada _ = Nothing

-- Convertir jugada a nombre
nombreJugada :: Jugada -> String
nombreJugada Piedra = "Piedra"
nombreJugada Papel = "Papel"
nombreJugada Tijeras = "Tijeras"

-- Determinar el ganador
determinarGanador :: Jugada -> Jugada -> String
determinarGanador j1 j2
    | j1 == j2 = "Empate"
    | gana j1 j2 = "Jugador 1 gana"
    | otherwise = "Jugador 2 gana"
    where
        gana Piedra Tijeras = True
        gana Tijeras Papel = True
        gana Papel Piedra = True
        gana _ _ = False

-- Función para mostrar el resultado detallado
mostrarResultado :: Int -> Int -> String
mostrarResultado n1 n2 =
    case (numeroAJugada n1, numeroAJugada n2) of
        (Nothing, _) -> "Error: El Jugador 1 debe ingresar 1 (Piedra), 2 (Papel) o 3 (Tijeras)"
        (_, Nothing) -> "Error: El Jugador 2 debe ingresar 1 (Piedra), 2 (Papel) o 3 (Tijeras)"
        (Just j1, Just j2) ->
            let resultado = determinarGanador j1 j2
                nombre1 = nombreJugada j1
                nombre2 = nombreJugada j2
            in "Jugador 1: " ++ nombre1 ++ " (" ++ show n1 ++ ")\n" ++
               "Jugador 2: " ++ nombre2 ++ " (" ++ show n2 ++ ")\n" ++
               "Resultado: " ++ resultado

-- Función principal
main :: IO ()
main = do
    putStrLn "=== Piedra, Papel o Tijeras ==="
    putStrLn "1 = Piedra"
    putStrLn "2 = Papel"
    putStrLn "3 = Tijeras"
    putStrLn ""
    
    putStr "Jugador 1, ingrese su jugada (1-3): "
    input1 <- getLine
    let jugador1 = read input1 :: Int
    
    putStr "Jugador 2, ingrese su jugada (1-3): "
    input2 <- getLine
    let jugador2 = read input2 :: Int
    
    putStrLn ""
    putStrLn "--- Resultado ---"
    putStrLn $ mostrarResultado jugador1 jugador2
    putStrLn ""
    
    -- Mostrar ejemplos de reglas
    putStrLn "Reglas del juego:"
    putStrLn "• Piedra vence Tijeras"
    putStrLn "• Tijeras vence Papel"
    putStrLn "• Papel vence Piedra"
