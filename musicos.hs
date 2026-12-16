type Instrumento = String
data Musico = Musico {
    nombre::String,
    gradoExperiencia::Int,
    instrumentoFavorito::Instrumento ,
    historialDeActuaciones::[Actuacion]
}deriving (Show, Eq)

data Fecha = Fecha {
  dia  :: Int,
  mes  :: Int,
  anio :: Int
} deriving (Show, Eq)


data Actuacion = Actuacion {
    fecha::Fecha,
    cantidadPublico::Int

}deriving (Show, Eq)


--pto 1
tuvoActuacionMasivaDe5000 :: Musico -> Bool
tuvoActuacionMasivaDe5000 = any ((> 5000) . publico) . historial

cantidadActuacionesEn :: Int -> Musico -> Int
cantidadActuacionesEn unAnio =
  length . filter ((== unAnio) . anio . fecha) . historial


--pto 2
-- Músicos - 2025 - Parcial Funcional

-------------------------------------------------
-- Modelado
-------------------------------------------------

type Instrumento = String

data Fecha = Fecha {
  dia  :: Int,
  mes  :: Int,
  anio :: Int
} deriving (Show, Eq)

data Actuacion = Actuacion {
  fecha   :: Fecha,
  publico :: Int
} deriving (Show, Eq)

data Musico = Musico {
  nombre              :: String,
  gradoExperiencia    :: Int,          -- de 1 a 10
  instrumentoFavorito :: Instrumento,
  historial           :: [Actuacion]
} deriving (Show, Eq)

-------------------------------------------------
-- Punto 1: Informer
-------------------------------------------------

-- a) ¿tuvo alguna actuación con más de 5.000 asistentes?
tuvoActuacionMultitudinaria :: Musico -> Bool
tuvoActuacionMultitudinaria = any ((> 5000) . publico) . historial

-- b) cantidad de actuaciones en un año en particular
cantidadActuacionesEn :: Int -> Musico -> Int
cantidadActuacionesEn unAnio =
  length . filter ((== unAnio) . anio . fecha) . historial

-------------------------------------------------
-- Punto 2: Radioactivity
-------------------------------------------------

type Actividad = Musico -> Musico

-- Piezas reutilizables

modificarExperiencia :: (Int -> Int) -> Actividad
modificarExperiencia f musico =
  musico { gradoExperiencia = min 10 (max 1 (f (gradoExperiencia musico))) }

sumarExperiencia :: Int -> Actividad
sumarExperiencia cantidad = modificarExperiencia (+ cantidad)

esInstrumentoExigente :: Instrumento -> Bool
esInstrumentoExigente = flip elem ["oboe", "fagot", "cello"]

sumarSiEsExigente :: Instrumento -> Actividad
sumarSiEsExigente instrumento
  | esInstrumentoExigente instrumento = sumarExperiencia 1
  | otherwise                         = id

cambiarInstrumento :: Instrumento -> Actividad
cambiarInstrumento instrumento musico =
  musico { instrumentoFavorito = instrumento }

agregarActuacion :: Actuacion -> Actividad
agregarActuacion actuacion musico =
  musico { historial = historial musico ++ [actuacion] }

-- Actividades

tocar :: Instrumento -> Actividad
tocar instrumento =
  sumarSiEsExigente instrumento . cambiarInstrumento instrumento

cantar :: Actividad
cantar musico = musico { nombre = "Lalala" ++ nombre musico }

hacerPresentacion :: Fecha -> Int -> Actividad
hacerPresentacion unaFecha unPublico musico =
  ( sumarExperiencia 1
  . sumarSiEsExigente (instrumentoFavorito musico)
  . agregarActuacion (Actuacion unaFecha unPublico) ) musico

pensar :: Actividad
pensar = id

-------------------------------------------------
-- Indicar cómo hacer que el músico...
-------------------------------------------------

musicoInicial :: Musico
musicoInicial = Musico "Pepe" 5 "piano" []   -- nombre de ejemplo

resultado :: Musico
resultado = foldl (flip ($)) musicoInicial
  [ tocar "fagot"
  , cantar
  , hacerPresentacion (Fecha 2 8 2026) 300
  , pensar ]

-- En la consola:
--   resultado
--   -> nombre "LalalaPepe", experiencia 8, instrumento "fagot",
--      una actuación del 2/8/2026 con 300 personas


--3
experienciaGanada :: [Actividad] -> Musico -> Int
experienciaGanada actividades musico =
  gradoExperiencia (foldl (flip ($)) musico actividades) - gradoExperiencia musico


--4
presentacionesCorrectas :: Musico -> Bool
presentacionesCorrectas = publicosCorrectos . map publico . historial

publicosCorrectos :: [Int] -> Bool
publicosCorrectos []         = True
publicosCorrectos [x]        = odd x
publicosCorrectos (x:y:resto) = odd x && even y && publicosCorrectos resto
