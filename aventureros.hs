data Aventurero = Aventurero{
    nombre :: String,
    carga :: Int,
    salud :: Int,
    coraje:: Bool,
    criterio:: Criterio

}

type Criterio = Aventurero -> Bool
conformista :: Criterio
conformista = const True
valiente :: Criterio
valiente aventurero = coraje aventurero || salud aventurero > 50
lightPacker :: Int -> Criterio
lightPacker umbral = (< umbral) . carga

agustina :: Aventurero
agustina = Aventurero "Agustina" 6 50 False valiente

hayNombreLargo :: [Aventurero] -> Bool
hayNombreLargo = any ((> 5) . length . nombre)

cargaTotalPar :: [Aventurero] -> Int
cargaTotalPar = sum . filter even . map carga

type Encuentro = Aventurero -> Aventurero

modificarCarga :: (Int -> Int) -> Encuentro
modificarCarga f aventurero =
  aventurero { carga = max 0 (f (carga aventurero)) }

modificarSalud :: (Int -> Int) -> Encuentro
modificarSalud f aventurero =
  aventurero { salud = min 100 (max 0 (f (salud aventurero))) }

aumentarSalud :: Int -> Encuentro
aumentarSalud porcentaje =
  modificarSalud (\s -> s + s * porcentaje `div` 100)

-- Todo encuentro aplica su efecto y descarga 1 kilo
conPersonaje :: Encuentro -> Encuentro
conPersonaje efecto = modificarCarga (subtract 1) . efecto

curandero, inspirador, embaucador :: Encuentro

curandero = conPersonaje (aumentarSalud 20 . modificarCarga (`div` 2))

inspirador = conPersonaje (aumentarSalud 10 . darCoraje True)

embaucador = conPersonaje
  ( cambiarCriterio (lightPacker 10)
  . modificarSalud (`div` 2)
  . modificarCarga (+ 10)
  . darCoraje False )

darCoraje :: Bool -> Encuentro
darCoraje valor aventurero = aventurero { coraje = valor }

cambiarCriterio :: Criterio -> Encuentro
cambiarCriterio nuevo aventurero = aventurero { criterio = nuevo }

encuentrosQueEnfrenta :: Aventurero -> [Encuentro] -> [Encuentro]
encuentrosQueEnfrenta _ [] = []
encuentrosQueEnfrenta aventurero (e:es)
  | criterio aventurero (e aventurero) =
      e : encuentrosQueEnfrenta (e aventurero) es
  | otherwise = []

-- En la consola (las funciones no se muestran, por eso length):
--   length (encuentrosQueEnfrenta agustina
--            [curandero, inspirador, embaucador, curandero])   -> 2