data Tarea = Tarea {
    seRealizaExterior::Bool,
    personasAsignadas::[Persona],
    tiempo::Int,
    descripcion::String,
    estaTerminada::Bool
}

rcp::Tarea
rcp = Tarea {
    seRealizaExterior = False,
    personasAsignadas = [],
    tiempo            = 120,
    descripcion       = "Curso de RCP",
    estaTerminada     = False
}


data Persona = Persona {
    nombre::String,
    criterio::Criterio
}

cualquierTarea :: Criterio
cualquierTarea = const True


tardaMenosQue :: Int -> Criterio
tardaMenosQue minutos tarea = tiempo tarea < minutos

masDe3PersonasEn :: Bool -> Criterio
masDe3PersonasEn exterior tarea =
  (not . null . drop 3 . personasAsignadas) tarea && seRealizaExterior tarea == exterior

  juan, ana, pedro :: Persona
juan  = Persona "Juan" cualquierTarea
ana   = Persona "Ana" (tardaMenosQue 60)
pedro = Persona "Pedro" (grupalEn True)

personas :: [Persona]
personas = [juan, ana, pedro]


descripcionesNoQueridas :: [Tarea] -> [String]
descripcionesNoQueridas =
  map descripcionTarea
  . filter (\tarea -> any (not . flip leGusta tarea) (personasAsignadas tarea))

  type Proceso = Tarea -> Tarea

agilizador :: Proceso
agilizador tarea = tarea { tiempo = div (tiempo tarea) 2 }

foreverAlone :: Persona -> Proceso
foreverAlone personaX tarea =
  tarea { personasAsignadas = take 1 (personasAsignadas tarea ++ [personaX]) }

terminator :: Int -> Proceso
terminator limite tarea
  | not (estaTerminada tarea) && tiempo tarea < limite = tarea { estaTerminada = True }
  | otherwise = tarea


-- Punto 5: Mejoras

mejorar :: [Proceso] -> Tarea -> Tarea
mejorar procesos tarea = foldl (flip ($)) tarea procesos

mejora :: Proceso
mejora = mejorar [agilizador, foreverAlone juan, terminator 30]



-------------------------------------------------
-- Punto 6: Lista infinita
-------------------------------------------------
-- Depende, gracias a la evaluación diferida (lazy evaluation).
-- * Si hay alguien que no quiere la tarea: any corta al encontrarlo
--   y devuelve True, sin recorrer el resto. Se puede resolver.
-- * Si a todos les gusta: any sigue buscando para siempre y no
--   termina, así que no se puede resolver.