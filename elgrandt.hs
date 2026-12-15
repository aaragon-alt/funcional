type Partido = (Int, Int)
-- (minutosJugados, golesConvertidos)

data Jugador = Jugador {
  nombre    :: String,
  velocidad :: Double,
  habilidad :: Double,
  puesto    :: String,
  partidos  :: [Partido]
} deriving (Show, Eq)

nombresConMinutos :: Int -> [Jugador] -> [String]
nombresConMinutos minutos = map nombre . filter (all ((>= minutos) . fst) . partidos)

empiezaCon :: Char -> Jugador -> Bool
empiezaCon letra = (== letra) . head . nombre

hayJugadorQueEmpieza :: Char -> [Jugador] -> Bool
hayJugadorQueEmpieza letra = any (empiezaCon letra)

type Tecnico = Jugador -> Jugador

bielsa :: Tecnico
bielsa jugador = jugador {
  velocidad = velocidad jugador * 1.5,
  habilidad = habilidad jugador - 10
}

menotti :: Double -> Tecnico
menotti puntos jugador = jugador {
  nombre    = "Mr. " ++ nombre jugador,
  habilidad = habilidad jugador + puntos
}

bertolotti :: Tecnico
bertolotti = menotti 10

vanGaal :: Tecnico
vanGaal = id

esBueno :: Jugador -> Bool
esBueno jugador = habilidad jugador > velocidad jugador || puesto jugador == "volante"
esImparable :: Jugador -> Bool
esImparable = golesNoDecrecientes . map snd . partidos

golesNoDecrecientes :: [Int] -> Bool
golesNoDecrecientes []             = True
golesNoDecrecientes [_]            = True
golesNoDecrecientes (x : y : resto) = x <= y && golesNoDecrecientes (y : resto)