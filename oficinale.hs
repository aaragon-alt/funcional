-- Officinales

-------------------------------------------------
-- Punto 1: Tareas
-------------------------------------------------

data Tarea = Tarea {
  esExterior  :: Bool,
  personas    :: [Persona],
  tiempo      :: Int,       -- en minutos
  descripcion :: String,
  pendiente   :: Bool       -- False = terminada
}

cursoRCP :: Tarea
cursoRCP = Tarea {
  esExterior  = False,
  personas    = [],
  tiempo      = 120,
  descripcion = "Curso de RCP",
  pendiente   = True
}

-------------------------------------------------
-- Punto 2: Personas
-------------------------------------------------

type Criterio = Tarea -> Bool

data Persona = Persona {
  nombre  :: String,
  leGusta :: Criterio
}

cualquierTarea :: Criterio
cualquierTarea = const True

tardaMenosQue :: Int -> Criterio
tardaMenosQue minutos = (< minutos) . tiempo

grupalEn :: Bool -> Criterio    -- True = exterior, False = oficina
grupalEn lugar tarea =
  (not . null . drop 3 . personas) tarea && esExterior tarea == lugar

juan, ana, pedro :: Persona
juan  = Persona "Juan" cualquierTarea
ana   = Persona "Ana" (tardaMenosQue 60)
pedro = Persona "Pedro" (grupalEn True)

listaPersonas :: [Persona]
listaPersonas = [juan, ana, pedro]

-------------------------------------------------
-- Punto 3: Lo que la gente (no) quiere
-------------------------------------------------

descripcionesNoQueridas :: [Tarea] -> [String]
descripcionesNoQueridas =
  map descripcion
  . filter (\tarea -> any (not . flip leGusta tarea) (personas tarea))

-------------------------------------------------
-- Punto 4: Procesos
-------------------------------------------------

type Proceso = Tarea -> Tarea

agilizador :: Proceso
agilizador tarea = tarea { tiempo = div (tiempo tarea) 2 }

foreverAlone :: Persona -> Proceso
foreverAlone personaX tarea =
  tarea { personas = take 1 (personas tarea ++ [personaX]) }

terminator :: Int -> Proceso
terminator limite tarea =
  tarea { pendiente = pendiente tarea && tiempo tarea >= limite }

-------------------------------------------------
-- Punto 5: Mejoras
-------------------------------------------------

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
--   termina. Se muestran las descripciones anteriores y ahí se cuelga.