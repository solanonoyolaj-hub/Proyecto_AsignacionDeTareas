module Main where

import Data.List (nub)
import Text.Read (readMaybe)

-- ============================================================
-- 1. TIPOS
-- ============================================================
type Persona = String
type Tarea   = String
type Asignacion = [(Tarea, Persona)]
type Regla = Asignacion -> Bool

data Config = Config
    { numPersonas :: Int
    , numTareas   :: Int
    , reglas      :: [ReglaConfig]
    }

-- AQUI ESTABA EL ERROR: Faltaba la definicion de ReglaConfig
data ReglaConfig
    = NadieDosTareas
    | TodasCubiertas
    | Prohibido Int Int
    | SoloPara Int [Int]
    | MinimoTareas Int Int
    | MaximoTareas Int Int

-- ============================================================
-- 2. GENERACION DE NOMBRES Y REGLAS
-- ============================================================
generarPersonas :: Int -> [Persona]
generarPersonas n = ["Persona " ++ show i | i <- [1..n]]

generarTareas :: Int -> [Tarea]
generarTareas n = ["Tarea " ++ show i | i <- [1..n]]

nombrePersona :: Int -> Persona
nombrePersona i = "Persona " ++ show i

nombreTarea :: Int -> Tarea
nombreTarea i = "Tarea " ++ show i

nadieHaceDosTareas :: Regla
nadieHaceDosTareas as =
    let ps = map snd as
    in length ps == length (nub ps)

todasLasTareasCubiertas :: Regla
todasLasTareasCubiertas as =
    let ts = map fst as
    in length ts == length (nub ts)

personaNoHaceTarea :: Persona -> Tarea -> Regla
personaNoHaceTarea p t as = not (elem (t, p) as)

tareaSoloPara :: Tarea -> [Persona] -> Regla
tareaSoloPara t permitidos as =
    case lookup t as of
        Nothing -> True
        Just p  -> elem p permitidos

personaMinimoTareas :: Persona -> Int -> Regla
personaMinimoTareas p n as =
    length (filter (\(_, q) -> q == p) as) >= n

personaMaximoTareas :: Persona -> Int -> Regla
personaMaximoTareas p n as =
    length (filter (\(_, q) -> q == p) as) <= n

interpretar :: ReglaConfig -> Regla
interpretar NadieDosTareas     = nadieHaceDosTareas
interpretar TodasCubiertas     = todasLasTareasCubiertas
interpretar (Prohibido p t)    = personaNoHaceTarea (nombrePersona p) (nombreTarea t)
interpretar (SoloPara t ps)    = tareaSoloPara (nombreTarea t) (map nombrePersona ps)
interpretar (MinimoTareas p n) = personaMinimoTareas (nombrePersona p) n
interpretar (MaximoTareas p n) = personaMaximoTareas (nombrePersona p) n

-- ============================================================
-- 3. MOTOR DE BUSQUEDA
-- ============================================================
todasLasAsignaciones :: [Persona] -> [Tarea] -> [Asignacion]
todasLasAsignaciones ps ts =
    sequence [ [ (t, p) | p <- ps ] | t <- ts ]

resolver :: Config -> [Asignacion]
resolver cfg =
    let ps = generarPersonas (numPersonas cfg)
        ts = generarTareas   (numTareas cfg)
        rs = map interpretar (reglas cfg)
    in filter (\as -> all ($ as) rs) (todasLasAsignaciones ps ts)

-- ============================================================
-- 4. PARSEO DE DATOS ENVIADOS POR PYTHON
-- ============================================================
splitPorPuntoYComa :: String -> [String]
splitPorPuntoYComa "" = [""]
splitPorPuntoYComa s =
    let (antes, resto) = break (== ';') s
    in case resto of
        []     -> [antes]
        (_:xs) -> antes : splitPorPuntoYComa xs

splitPorComa :: String -> [String]
splitPorComa "" = [""]
splitPorComa s =
    let (antes, resto) = break (== ',') s
    in case resto of
        []     -> [antes]
        (_:xs) -> antes : splitPorComa xs

-- Convierte un String como "Prohibido,1,2" a su tipo de dato ReglaConfig
parsearRegla :: String -> ReglaConfig
parsearRegla str =
    let partes = splitPorComa str
    in case partes of
        ("Prohibido":p:t:_)    -> Prohibido (read p) (read t)
        ("SoloPara":t:ps)      -> SoloPara (read t) (map read ps)
        ("MinimoTareas":p:n:_) -> MinimoTareas (read p) (read n)
        ("MaximoTareas":p:n:_) -> MaximoTareas (read p) (read n)
        _                      -> NadieDosTareas -- Regla por defecto si falla

-- ============================================================
-- 5. MAIN (El punto de entrada que usa Python)
-- ============================================================
main :: IO ()
main = do
    -- Python enviara una linea como: "3;3;Prohibido,1,2"
    entrada <- getLine
    let partes = splitPorPuntoYComa entrada
    
    case partes of
        (npStr : ntStr : reglasStrs) -> do
            let np = read npStr :: Int
                nt = read ntStr :: Int
                -- Filtramos strings vacios para que no fallen las reglas
                reglasExtra = map parsearRegla (filter (not . null) reglasStrs)
                
                cfg = Config np nt ([NadieDosTareas, TodasCubiertas] ++ reglasExtra)
                sols = resolver cfg
            
            case sols of
                [] -> putStrLn "NO_SOLUCION"
                (primeraSol:_) -> do
                    -- Imprime el resultado separado por '|' para que Python lo lea
                    -- Ejemplo: Tarea 1:Persona 2|Tarea 2:Persona 1|
                    let resultado = concatMap (\(t, p) -> t ++ ":" ++ p ++ "|") primeraSol
                    putStrLn ("SOLUCION:" ++ resultado)
        _ -> putStrLn "ERROR_ENTRADA"