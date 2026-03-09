import Data.Char (isAlpha, toLower)
import Data.List (findIndex, intercalate)

data TipoRima
  = Continua
  | Gemela
  | Abrazada
  | Alternada
  | Encadenada
  | EncadenadaEscalera
  | Eco
  | Desconocida
  deriving (Eq)

instance Show TipoRima where
  show Continua = "Continua"
  show Gemela = "Gemela"
  show Abrazada = "Abrazada"
  show Alternada = "Alternada"
  show Encadenada = "Encadenada"
  show EncadenadaEscalera = "Encadenada en escalera"
  show Eco = "Eco"
  show Desconocida = "Desconocida"

normalizar :: Char -> Char
normalizar c =
  case toLower c of
    'a' -> 'a'
    'e' -> 'e'
    'i' -> 'i'
    'o' -> 'o'
    'u' -> 'u'
    'á' -> 'a'
    'é' -> 'e'
    'í' -> 'i'
    'ó' -> 'o'
    'ú' -> 'u'
    'ü' -> 'u'
    x -> x

limpiarPalabra :: String -> String
limpiarPalabra = map normalizar . filter isLetraValida
  where
    isLetraValida c = isAlpha c || c == 'ñ' || c == 'Ñ'

ultimaPalabra :: String -> String
ultimaPalabra verso =
  case reverse (words verso) of
    [] -> ""
    (w : _) -> limpiarPalabra w

soloVocales :: String -> String
soloVocales s = [c | c <- s, c `elem` "aeiou"]

tomarUltimos :: Int -> String -> String
tomarUltimos n s
  | length s <= n = s
  | otherwise = drop (length s - n) s

-- Clave asonante: ultimas 2 vocales de la ultima palabra.
claveAsonante :: String -> String
claveAsonante w =
  let v = soloVocales w
   in case reverse v of
        [] -> ""
        (x : []) -> [x, x]
        (x : y : _) -> [y, x]

type ClaveRima = String

claveRima :: String -> ClaveRima
claveRima = ultimaPalabra

riman :: ClaveRima -> ClaveRima -> Bool
riman w1 w2 = consonante3 || consonante2Aguda || asonante
  where
    c3a = tomarUltimos 3 w1
    c3b = tomarUltimos 3 w2
    c2a = tomarUltimos 2 w1
    c2b = tomarUltimos 2 w2
    a1 = claveAsonante w1
    a2 = claveAsonante w2
    consonante3 = length w1 >= 3 && length w2 >= 3 && c3a == c3b
    consonante2Aguda = terminaConConsonante w1 && terminaConConsonante w2 && c2a == c2b
    asonante = a1 /= "" && a1 == a2

terminaConConsonante :: String -> Bool
terminaConConsonante [] = False
terminaConConsonante w =
  let c = last w
   in c `notElem` "aeiou"

asignarLetras :: [ClaveRima] -> String
asignarLetras claves = go claves []
  where
    letras = ['A' .. 'Z']

    go [] _ = []
    go (k : ks) vistos =
      case findIndex (riman k) vistos of
        Just i -> (letras !! i) : go ks vistos
        Nothing ->
          let nuevos = vistos ++ [k]
           in (letras !! length vistos) : go ks nuevos

generarEsquema :: [String] -> String
generarEsquema versos = asignarLetras (map claveRima versos)

esContinua :: String -> Bool
esContinua s = length s >= 2 && all (== head s) s

esGemela :: String -> Bool
esGemela s =
  let n = length s
      pares = [i | i <- [0,2 .. n - 2]]
   in n >= 4
        && even n
        && all (\i -> s !! i == s !! (i + 1)) pares
        && all (\i -> i == 0 || s !! i /= s !! (i - 2)) pares

esAbrazada :: String -> Bool
esAbrazada s = length s == 4 && s == "ABBA"

esAlternada :: String -> Bool
esAlternada s =
  let n = length s
   in n >= 4
        && even n
        && length (quitarDuplicados s) == 2
        && and [s !! i == s !! (i `mod` 2) | i <- [0 .. n - 1]]

-- Encadenada clasica: ABA BCB CDC ...
esEncadenada :: String -> Bool
esEncadenada s =
  let n = length s
      bloques = n `div` 3
      bloque j = (s !! (3 * j), s !! (3 * j + 1), s !! (3 * j + 2))
      bloqueValido j =
        let (a, b, c) = bloque j
         in a == c && a /= b
      enlaceValido j
        | j >= bloques - 1 = True
        | otherwise =
            let (_, b, _) = bloque j
                (a2, _, _) = bloque (j + 1)
             in a2 == b
   in n >= 6
        && n `mod` 3 == 0
        && and [bloqueValido j | j <- [0 .. bloques - 1]]
        && and [enlaceValido j | j <- [0 .. bloques - 1]]
        && length (quitarDuplicados s) >= 3

-- Encadenada en escalera: AAB BCC CDD ...
esEncadenadaEscalera :: String -> Bool
esEncadenadaEscalera s =
  let n = length s
      bloques = n `div` 3
      bloque j = (s !! (3 * j), s !! (3 * j + 1), s !! (3 * j + 2))
      bloqueValido j =
        let (a, b, c) = bloque j
         in a == b && c /= a
      enlaceValido j
        | j >= bloques - 1 = True
        | otherwise =
            let (_, _, c) = bloque j
                (a2, b2, _) = bloque (j + 1)
             in a2 == c && b2 == c
   in n >= 6
        && n `mod` 3 == 0
        && and [bloqueValido j | j <- [0 .. bloques - 1]]
        && and [enlaceValido j | j <- [0 .. bloques - 1]]

-- Eco: dos versos consecutivos terminan exactamente con la misma palabra.
esEco :: [String] -> Bool
esEco versos =
  let finales = map ultimaPalabra versos
   in any id (zipWith (==) finales (drop 1 finales))

determinarTipo :: [String] -> String -> TipoRima
determinarTipo versos esquema
  | esEco versos = Eco
  | esAbrazada esquema = Abrazada
  | esAlternada esquema = Alternada
  | esEncadenadaEscalera esquema = EncadenadaEscalera
  | esEncadenada esquema = Encadenada
  | esGemela esquema = Gemela
  | esContinua esquema = Continua
  | otherwise = Desconocida

quitarDuplicados :: String -> String
quitarDuplicados = foldl insertarSiNoEsta []
  where
    insertarSiNoEsta acc x = if x `elem` acc then acc else acc ++ [x]

analizarParrafo :: [String] -> IO ()
analizarParrafo versos = do
  let esquema = generarEsquema versos
      tipo = determinarTipo versos esquema
      finales = map ultimaPalabra versos
  putStrLn "Versos analizados:"
  putStrLn (intercalate "\n" (map ("- " ++) versos))
  putStrLn ("Palabras finales: " ++ show finales)
  putStrLn ("Esquema detectado: " ++ esquema)
  putStrLn ("Tipo de rima: " ++ show tipo)

leerVersos :: IO [String]
leerVersos = do
  putStrLn "Escribe cada verso y presiona Enter."
  putStrLn "Cuando termines, envia una linea vacia."
  go []
  where
    go acc = do
      linea <- getLine
      if null linea
        then return (reverse acc)
        else go (linea : acc)

main :: IO ()
main = do
  versos <- leerVersos
  if length versos < 2
    then putStrLn "Necesitas al menos 2 versos para analizar la rima."
    else analizarParrafo versos
