data Atraccion = Atraccion {
  nombre          :: String,
  alturaMinima    :: Double,
  duracion        :: Double,
  opiniones       :: [String],
  enMantenimiento :: Bool,
  reparaciones    :: [Reparacion]
} deriving (Show)

type Trabajo = Atraccion -> Atraccion

data Reparacion = Reparacion {
  dias    :: Double,
  trabajo :: Trabajo
}

type Parque = [Atraccion]

-- Punto 1

puntaje :: Atraccion -> Double
puntaje atraccion
  | duracion atraccion > 10                      = 100
  | length (take 3 (reparaciones atraccion)) < 3 = 10 * letras + 2 * cantidadOpiniones
  | otherwise                                    = 10 * alturaMinima atraccion
  where
    letras            = sum (map (const 1) (nombre atraccion))
    cantidadOpiniones = sum (map (const 1) (opiniones atraccion))

-- Punto 2

realizarTrabajo :: Trabajo -> Trabajo
realizarTrabajo unTrabajo = verificarPendientes . eliminarUltimaReparacion . unTrabajo

eliminarUltimaReparacion :: Atraccion -> Atraccion
eliminarUltimaReparacion atraccion = atraccion { reparaciones = init (reparaciones atraccion) }

verificarPendientes :: Atraccion -> Atraccion
verificarPendientes atraccion = atraccion { enMantenimiento = not (null (reparaciones atraccion)) }

-- Trabajos "crudos" (sin el efecto común), para poder reutilizarlos

ajustarTornilleria :: Double -> Atraccion -> Atraccion
ajustarTornilleria tornillos atraccion = atraccion { duracion = min 10 (duracion atraccion + tornillos) }

engrasar :: Double -> Atraccion -> Atraccion
engrasar gramos atraccion = atraccion {
  alturaMinima = alturaMinima atraccion + 0.1 * gramos,
  opiniones    = "para valientes" : opiniones atraccion
}

quedarseConDosOpiniones :: Atraccion -> Atraccion
quedarseConDosOpiniones atraccion = atraccion { opiniones = take 2 (opiniones atraccion) }

-- Trabajos finales

ajusteDeTornilleria :: Double -> Trabajo
ajusteDeTornilleria = realizarTrabajo . ajustarTornilleria

engrase :: Double -> Trabajo
engrase = realizarTrabajo . engrasar

mantenimientoElectrico :: Trabajo
mantenimientoElectrico = realizarTrabajo quedarseConDosOpiniones

mantenimientoBasico :: Trabajo
mantenimientoBasico = realizarTrabajo (engrasar 10 . ajustarTornilleria 8)

-- Punto 3 (sin auxiliares ni recursividad)

meDaMiedito :: Atraccion -> Bool
meDaMiedito = any ((> 4) . dias) . reparaciones

cerramos :: Atraccion -> Bool
cerramos = (== 7) . sum . map dias . reparaciones

disneyNoEsistis :: Parque -> Bool
disneyNoEsistis = all (null . reparaciones) . filter ((> 5) . length . nombre)

-- Punto 4 (solo recursividad)

reparacionesPeolas :: Atraccion -> Bool
reparacionesPeolas atraccion = mejoraCadaVez atraccion (reparaciones atraccion)

mejoraCadaVez :: Atraccion -> [Reparacion] -> Bool
mejoraCadaVez _ [] = True
mejoraCadaVez atraccion (reparacion : resto) =
  puntaje despues > puntaje atraccion && mejoraCadaVez despues resto
  where despues = trabajo reparacion atraccion

-- Punto 5 (sin recursividad)

realizarReparaciones :: Atraccion -> Atraccion
realizarReparaciones atraccion = foldl (flip ($)) atraccion (map trabajo (reparaciones atraccion))

-- Ejemplos para la consola

montaniaRusa :: Atraccion
montaniaRusa = Atraccion {
  nombre          = "Montaña Rusa",
  alturaMinima    = 120,
  duracion        = 3,
  opiniones       = ["veloz", "entretenida", "un embole"],
  enMantenimiento = True,
  reparaciones    = [
    Reparacion 2 (ajusteDeTornilleria 4),
    Reparacion 3 (engrase 5),
    Reparacion 1 mantenimientoElectrico,
    Reparacion 2 mantenimientoBasico
  ]
}

-- > realizarReparaciones montaniaRusa
-- > ajusteDeTornilleria 4 montaniaRusa
-- > engrase 5 montaniaRusa
-- > mantenimientoElectrico montaniaRusa
-- > mantenimientoBasico montaniaRusa
-- > reparacionesPeolas montaniaRusa