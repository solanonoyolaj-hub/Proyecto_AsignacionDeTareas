-- ============================================================
-- MOTOR GENERICO DE ASIGNACION DE TAREAS
-- Interfaz de usuario para consola (Prototipo final)
-- ============================================================

module Main where

import Data.List (nub)
import Text.Read (readMaybe)
import Control.Monad (when)
import Data.Char (toLower)
import System.Process (callCommand)
import System.IO
import Control.Exception (catch, IOException)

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
    } deriving (Show)

data ReglaConfig
    = NadieDosTareas
    | TodasCubiertas
    | Prohibido Int Int
    | SoloPara Int [Int]
    | MinimoTareas Int Int
    | MaximoTareas Int Int
    deriving (Show)

-- ============================================================
-- 2. UTILIDADES DE INTERFAZ (UI)
-- ============================================================

-- Limpia la pantalla de la consola de forma segura
limpiarPantalla :: IO ()
limpiarPantalla = do
    _ <- (callCommand "cls" >> return True) `catch` (\e -> const (return False) (e :: IOException))
    return ()

-- Imprime una linea separadora
linea :: IO ()
linea = putStrLn "--------------------------------------------------"

-- Pausa hasta que el usuario presione Enter
pausar :: IO ()
pausar = do
    putStrLn "\n(Presiona Enter para continuar...)"
    _ <- getLine
    return ()

-- ============================================================
-- 3. GENERACION DE NOMBRES
-- ============================================================

generarPersonas :: Int -> [Persona]
generarPersonas n = ["Persona " ++ show i | i <- [1..n]]

generarTareas :: Int -> [Tarea]
generarTareas n = ["Tarea " ++ show i | i <- [1..n]]

nombrePersona :: Int -> Persona
nombrePersona i = "Persona " ++ show i

nombreTarea :: Int -> Tarea
nombreTarea i = "Tarea " ++ show i

-- ============================================================
-- 4. REGLAS Y MOTOR
-- ============================================================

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
-- 5. VISUALIZACION DE RESULTADOS
-- ============================================================

mostrarAsignacion :: Asignacion -> IO ()
mostrarAsignacion as = do
    putStrLn "  +------------------------------+"
    mapM_ (\(t, p) -> putStrLn ("  | " ++ pad t ++ " -> " ++ pad p ++ " |")) as
    putStrLn "  +------------------------------+"
  where
    pad s = s ++ replicate (max 0 (14 - length s)) ' '

-- ============================================================
-- 6. ENTRADA INTERACTIVA
-- ============================================================

leerInt :: String -> IO Int
leerInt prompt = do
    putStr prompt
    hFlush stdout -- Asegura que el prompt se muestre antes de leer
    linea <- getLine
    case readMaybe linea :: Maybe Int of
        Just n  -> return n
        Nothing -> do
            putStrLn "  [ERROR] Ingresa un numero entero valido."
            leerInt prompt

leerListaInt :: String -> IO [Int]
leerListaInt prompt = do
    putStr prompt
    hFlush stdout
    linea <- getLine
    let partes = splitPorComa linea
    case traverse (readMaybe . filter (/= ' ')) partes :: Maybe [Int] of
        Just ns -> return ns
        Nothing -> do
            putStrLn "  [ERROR] Ingresa numeros separados por comas (ej: 1,3,5)."
            leerListaInt prompt

splitPorComa :: String -> [String]
splitPorComa "" = [""]
splitPorComa s =
    let (antes, resto) = break (== ',') s
    in case resto of
        []     -> [antes]
        (_:xs) -> antes : splitPorComa xs

-- ============================================================
-- 7. MENU PRINCIPAL Y FLUJO
-- ============================================================

menuReglas :: Int -> Int -> IO [ReglaConfig]
menuReglas np nt = do
    linea
    putStrLn "  CONFIGURACION DE REGLAS ADICIONALES"
    linea
    putStrLn "  1. Prohibir que una persona haga cierta tarea"
    putStrLn "  2. Restringir una tarea a ciertas personas"
    putStrLn "  3. Exigir un minimo de tareas a una persona"
    putStrLn "  4. Limitar un maximo de tareas a una persona"
    putStrLn "  0. Terminar de agregar reglas y RESOLVER"
    linea
    opcion <- leerInt "  Selecciona una opcion: "
    case opcion of
        0 -> return []
        1 -> do
            putStrLn "\n  -- Prohibir tarea --"
            p <- leerInt ("  Que persona? (1-" ++ show np ++ "): ")
            t <- leerInt ("  Que tarea?   (1-" ++ show nt ++ "): ")
            if p < 1 || p > np || t < 1 || t > nt
                then do
                    putStrLn "  [ERROR] Indices fuera de rango. Intenta de nuevo."
                    menuReglas np nt
                else do
                    resto <- menuReglas np nt
                    return (Prohibido p t : resto)
        2 -> do
            putStrLn "\n  -- Restringir tarea --"
            t <- leerInt ("  Que tarea quieres restringir? (1-" ++ show nt ++ "): ")
            ps <- leerListaInt ("  A que personas se les permite? (ej: 1,3): ")
            if t < 1 || t > nt || null ps || any (\x -> x < 1 || x > np) ps
                then do
                    putStrLn "  [ERROR] Indices fuera de rango o lista vacia."
                    menuReglas np nt
                else do
                    resto <- menuReglas np nt
                    return (SoloPara t ps : resto)
        3 -> do
            putStrLn "\n  -- Minimo de tareas --"
            p <- leerInt ("  Que persona? (1-" ++ show np ++ "): ")
            n <- leerInt "  Cuantas tareas como minimo debe tener? "
            if p < 1 || p > np
                then do
                    putStrLn "  [ERROR] Persona fuera de rango."
                    menuReglas np nt
                else do
                    resto <- menuReglas np nt
                    return (MinimoTareas p n : resto)
        4 -> do
            putStrLn "\n  -- Maximo de tareas --"
            p <- leerInt ("  Que persona? (1-" ++ show np ++ "): ")
            n <- leerInt "  Cuantas tareas como maximo puede tener? "
            if p < 1 || p > np
                then do
                    putStrLn "  [ERROR] Persona fuera de rango."
                    menuReglas np nt
                else do
                    resto <- menuReglas np nt
                    return (MaximoTareas p n : resto)
        _ -> do
            putStrLn "  [ERROR] Opcion no valida."
            menuReglas np nt

ejecutarInteractivo :: IO ()
ejecutarInteractivo = do
    limpiarPantalla
    putStrLn "=================================================="
    putStrLn "      SISTEMA DE ASIGNACION DE TAREAS             "
    putStrLn "=================================================="
    putStrLn " Bienvenido. Este asistente te ayudara a asignar"
    putStrLn " tareas a un grupo de personas de forma equitativa."
    linea
    np <- leerInt "  Cuantas personas hay en el grupo? "
    nt <- leerInt "  Cuantas tareas hay que repartir? "

    when (np <= 0 || nt <= 0) $ do
        putStrLn "\n  [ERROR] Los numeros deben ser mayores a cero."
        pausar
        ejecutarInteractivo
        return ()

    putStrLn ("\n  Personas registradas: " ++ show (generarPersonas np))
    putStrLn ("  Tareas registradas:   " ++ show (generarTareas nt))
    pausar

    limpiarPantalla
    putStrLn "=================================================="
    putStrLn "  REGLAS OBLIGATORIAS DEL SISTEMA"
    putStrLn "=================================================="
    putStrLn "  [*] Nadie puede hacer dos tareas a la vez."
    putStrLn "  [*] Todas las tareas deben quedar asignadas."
    putStrLn "\n  Ahora, define reglas adicionales (opcional)."

    extras <- menuReglas np nt

    -- CORRECCION: 'cfg' se define antes de ser utilizada
    let cfg = Config
            { numPersonas = np
            , numTareas   = nt
            , reglas      = [NadieDosTareas, TodasCubiertas] ++ extras
            }

    limpiarPantalla
    putStrLn "=================================================="
    putStrLn "  PROCESANDO ASIGNACION..."
    putStrLn "=================================================="
    putStrLn ("  Reglas aplicadas: " ++ show (map mostrarRegla (reglas cfg)))
    
    -- Resolviendo
    let sols = resolver cfg
    
    putStrLn ("\n  Analisis completado. Se encontraron " ++ show (length sols) ++ " soluciones validas.")
    
    case sols of
        [] -> putStrLn "\n  [X] No existe asignacion valida con esas reglas.\n      Intenta quitar o flexibilizar alguna regla."
        (primeraSol:_) -> do
            putStrLn "\n  SUGERENCIA DE ASIGNACION (La mejor opcion):"
            mostrarAsignacion primeraSol
            
    pausar
  where
    -- Funcion auxiliar para que las reglas se impriman de forma legible
    mostrarRegla NadieDosTareas     = "Nadie hace dos tareas"
    mostrarRegla TodasCubiertas     = "Todas cubiertas"
    mostrarRegla (Prohibido p t)    = "Persona " ++ show p ++ " NO hace Tarea " ++ show t
    mostrarRegla (SoloPara t ps)    = "Tarea " ++ show t ++ " solo para Personas " ++ show ps
    mostrarRegla (MinimoTareas p n) = "Persona " ++ show p ++ " minimo " ++ show n ++ " tareas"
    mostrarRegla (MaximoTareas p n) = "Persona " ++ show p ++ " maximo " ++ show n ++ " tareas"

-- ============================================================
-- 8. MAIN
-- ============================================================

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    ejecutarInteractivo
    putStrLn "\n  Deseas resolver otro problema? (s/n)"
    resp <- getLine
    if map toLower resp == "s"
        then main
        else do
            limpiarPantalla
            putStrLn "Haz salido del Sistema de Asignacion de Tareas. Hasta luego crack"