import Data.Char (toLower, isLetter)
import Data.List (nub, findIndex)

esVocal :: Char -> Bool
esVocal c = toLower c `elem` "aeiouáéíóúü"

normalizarCaracter :: Char -> Char
normalizarCaracter 'á' = 'a'
normalizarCaracter 'é' = 'e'
normalizarCaracter 'í' = 'i'
normalizarCaracter 'ó' = 'o'
normalizarCaracter 'ú' = 'u'
normalizarCaracter 'ü' = 'u'
normalizarCaracter c = toLower c

normalizar :: String -> String
normalizar = map normalizarCaracter

ultimaPalabra :: String -> String
ultimaPalabra verso = 
    let palabras = words verso
    in if null palabras then "" else last palabras

terminacion :: String -> String
terminacion palabra = 
    let limpia = filter isLetter palabra
        norm = normalizar limpia
    in if length norm >= 3 then drop (length norm - 3) norm else norm

soloVocales :: String -> String
soloVocales = filter esVocal . normalizar

rimaConsonante :: String -> String -> Bool
rimaConsonante p1 p2 = 
    terminacion p1 == terminacion p2 && p1 /= p2

rimaAsonante :: String -> String -> Bool
rimaAsonante p1 p2 = 
    let v1 = soloVocales (terminacion p1)
        v2 = soloVocales (terminacion p2)
    in v1 == v2 && not (null v1) && p1 /= p2

asignarEsquema :: [String] -> String
asignarEsquema versos = 
    let palabras = map ultimaPalabra versos
        esquema = asignarLetras palabras []
    in esquema
    where
        asignarLetras [] _ = ""
        asignarLetras (p:ps) asignados =
            case encontrarRima p asignados of
                Just letra -> letra : asignarLetras ps asignados
                Nothing -> 
                    let nuevaLetra = ['A'..'Z'] !! length asignados
                    in nuevaLetra : asignarLetras ps (asignados ++ [(p, nuevaLetra)])
        
        encontrarRima _ [] = Nothing
        encontrarRima palabra ((p, letra):rest)
            | rimaConsonante palabra p = Just letra
            | otherwise = encontrarRima palabra rest

identificarPatron :: String -> String
identificarPatron esquema
    | esquema == "AABB" = "Pareado (AABB) - rima consonante"
    | esquema == "ABAB" = "Cruzada (ABAB) - rima consonante"
    | esquema == "ABBA" = "Abrazada (ABBA) - rima consonante"
    | esquema == "AAAA" = "Monorrima (AAAA) - todos los versos riman"
    | all (== head esquema) esquema = "Monorrima - todos los versos riman"
    | length (nub esquema) == length esquema = "Verso libre - sin rima"
    | otherwise = "Rima " ++ esquema

analizarRima :: [String] -> String
analizarRima versos
    | null versos = "No hay versos para analizar"
    | length versos < 2 = "Se necesitan al menos 2 versos para analizar rima"
    | otherwise = 
        let esquema = asignarEsquema versos
            patron = identificarPatron esquema
            palabrasFinales = map ultimaPalabra versos
            tipoRima = determinarTipoRima palabrasFinales
        in "Esquema de rima: " ++ esquema ++ "\n" ++
           "Patrón: " ++ patron ++ "\n" ++
           "Tipo de rima: " ++ tipoRima ++ "\n" ++
           "Palabras finales: " ++ unwords palabrasFinales

determinarTipoRima :: [String] -> String
determinarTipoRima palabras
    | hayRimaConsonante palabras = "Consonante (riman vocales y consonantes)"
    | hayRimaAsonante palabras = "Asonante (riman solo vocales)"
    | otherwise = "Libre (sin rima detectada)"
    where
        hayRimaConsonante (p:ps) = any (rimaConsonante p) ps || hayRimaConsonante ps
        hayRimaConsonante [] = False
        
        hayRimaAsonante (p:ps) = any (rimaAsonante p) ps || hayRimaAsonante ps
        hayRimaAsonante [] = False

main :: IO ()
main = do
    putStrLn "=== Analizador de Rimas en Canciones ==="
    putStrLn ""
    putStrLn "Ingrese los versos de la canción (uno por línea)"
    putStrLn "Escriba 'FIN' cuando termine:"
    putStrLn ""
    
    versos <- leerVersos []
    
    if null versos then
        putStrLn "No se ingresaron versos."
    else do
        putStrLn ""
        putStrLn "=== Análisis de Rima ==="
        putStrLn $ analizarRima versos
        putStrLn ""
        mostrarEjemplos

leerVersos :: [String] -> IO [String]
leerVersos acumulados = do
    linea <- getLine
    if map toLower (filter (not . flip elem " \t") linea) == "fin"
        then return acumulados
        else if null linea
            then leerVersos acumulados
            else leerVersos (acumulados ++ [linea])

mostrarEjemplos :: IO ()
mostrarEjemplos = do
    putStrLn "=== Ejemplos de patrones de rima ==="
    putStrLn ""
    putStrLn "Ejemplo 1 - Rima Consonante (ABAB):"
    let ejemplo1 = ["En el silencio de la noche clara",
                    "brilla la luna con fulgor eterno",
                    "y una estrella solitaria",
                    "ilumina el cielo tierno"]
    putStrLn $ unlines ejemplo1
    putStrLn $ analizarRima ejemplo1
    putStrLn ""
    
    putStrLn "Ejemplo 2 - Rima Pareada (AABB):"
    let ejemplo2 = ["El amor es como el viento",
                    "que llega en cualquier momento",
                    "trae alegría y emoción",
                    "y llena todo el corazón"]
    putStrLn $ unlines ejemplo2
    putStrLn $ analizarRima ejemplo2
