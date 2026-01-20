import System.IO
import Data.Char
import Data.List
import Text.Read (readMaybe)
import Data.Maybe (isJust, fromJust)

-- ========================
-- CONSTANTES
-- ========================

longitudFija :: Int
longitudFija = 20

caracterRelleno :: Char
caracterRelleno = '_'

-- ========================
-- Tipos de datos
-- ========================

data Fila = Fila {
    texto :: String,
    numero1 :: Double,
    numero2 :: Double
} deriving Show

data Estadisticas = Estadisticas {
    suma :: Double,
    promedio :: Double,
    desviacion :: Double,
    mediana :: Double,
    minimo :: Double,
    maximo :: Double
} deriving Show

-- ========================
-- FP1: Estadísticas numéricas
-- ========================

calcularEstadisticas :: [Double] -> Estadisticas
calcularEstadisticas xs =
    let n = fromIntegral (length xs)
        total = foldl (\acc x -> acc + x) 0 xs
        media = total / n
        varianza = foldl (\acc x -> acc + (x - media)^2) 0 xs / n
        desv = sqrt varianza
        ordenados = sort xs
        med =
            if odd (length xs)
            then ordenados !! (length xs `div` 2)
            else let i = length xs `div` 2
                 in (ordenados !! (i-1) + ordenados !! i) / 2
    in Estadisticas total media desv med (minimum xs) (maximum xs)

-- ========================
-- FP2: Transformación de texto
-- ========================

transformarTexto :: String -> Int -> Char -> String
transformarTexto txt l pad =
    let mayusculas = map toUpper txt
        limpio = unwords (words mayusculas)
        longitud = length limpio
    in if longitud > l
       then take l limpio
       else limpio ++ replicate (l - longitud) pad

-- ========================
-- Validación
-- ========================

textoValido :: String -> Bool
textoValido t = not (null (words t))

parsearFila :: [String] -> Maybe Fila
parsearFila columnas =
    let t = columnas !! 2
        n1 = readMaybe (columnas !! 4) :: Maybe Double
        n2 = readMaybe (columnas !! 5) :: Maybe Double
    in case (n1, n2) of
        (Just a, Just b) | textoValido t -> Just (Fila t a b)
        _ -> Nothing

-- ========================
-- Main
-- ========================

main :: IO ()
main = do
    contenido <- readFile "smartwatches_dataset.csv"
    let filasTexto = lines contenido
        totalFilas = length filasTexto

        filasParseadas = map (parsearFila . separarPorComas) filasTexto
        filasValidas = map fromJust (filter isJust filasParseadas)
        filasDescartadas = totalFilas - length filasValidas

        listaNum1 = map (\f -> numero1 f) filasValidas
        listaNum2 = map (\f -> numero2 f) filasValidas

        estadisticas1 = calcularEstadisticas listaNum1
        estadisticas2 = calcularEstadisticas listaNum2

        textosTransformados =
            map (\f -> transformarTexto (texto f) longitudFija caracterRelleno) filasValidas

        ejemplos = take 3 (zip (map texto filasValidas) textosTransformados)

    writeFile "results.txt"
        (formatearResultados totalFilas (length filasValidas) filasDescartadas
                              estadisticas1 estadisticas2 ejemplos)

-- ========================
-- Utilidades
-- ========================

separarPorComas :: String -> [String]
separarPorComas =
    foldr (\c acc ->
        if c == ',' then "" : acc else (c : head acc) : tail acc) [""]

formatearResultados :: Int -> Int -> Int
                    -> Estadisticas -> Estadisticas
                    -> [(String, String)] -> String
formatearResultados total validas descartadas est1 est2 ejemplos =
    unlines $
    [ "TOTAL FILAS: " ++ show total
    , "FILAS VALIDAS: " ++ show validas
    , "FILAS DESCARTADAS: " ++ show descartadas
    , ""
    , "NUM1 -> " ++ show est1
    , "NUM2 -> " ++ show est2
    , ""
    , "L = " ++ show longitudFija
    , "PAD_CHAR = " ++ show caracterRelleno
    , ""
    , "EJEMPLOS TEXTO:"
    ] ++ map (\(o,t) -> o ++ " -> " ++ t) ejemplos

