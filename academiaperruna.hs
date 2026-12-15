type Criterio = Perro -> Bool

data Juguete = Juguete {
  color :: String,
  rechina :: Bool
} deriving (Show, Eq)

data Perro = Perro {
  nombre :: String,
  estamina :: Number,
  juguete :: Juguete,
  criterio :: Criterio
}

sultan :: Perro
sultan = Perro {
  nombre = "Sultán",
  estamina = 25,
  juguete = Juguete "azul" False,
  criterio = rechina . juguete
}
recibirJuguete :: Juguete -> Perro -> Perro
recibirJuguete nuevo = cambiarEstamina (+3) . flip jugueteNuevo nuevo


puedenJugarJuntos :: Perro -> Perro -> Bool
puedenJugarJuntos unPerro otroPerro = leGusta unPerro otroPerro && leGusta otroPerro unPerro

leGusta :: Perro -> Perro -> Bool
leGusta perro otroPerro = criterio perro otroPerro


volverseMasExigente :: Criterio -> Perro -> Perro
volverseMasExigente nuevoCriterio perro = perro { criterio = cumpleAmbos (criterio perro) nuevoCriterio }

cumpleAmbos :: Criterio -> Criterio -> Criterio
cumpleAmbos unCriterio otroCriterio otroPerro = unCriterio otroPerro && otroCriterio otroPerro


sultanExigente :: Perro
sultanExigente = volverseMasExigente ((> 10) . estamina) sultan


type Tarea = Perro -> Perro

realizarRutina :: [Tarea] -> Perro -> Perro
realizarRutina tareas perro = foldl (flip ($)) perro tareas


esMuyExigente rutina perro =
  2 * estaminaGastada > estamina perro
  where
    estaminaGastada = estamina perro - estamina (realizarRutina rutina perro)

   rutinaDeSultanEsMuyExigente :: Bool
rutinaDeSultanEsMuyExigente = esMuyExigente [comer, correr 10, saltar] sultan

elegirNuevoJuguete :: [Juguete] -> (Juguete -> Juguete -> Bool) -> Tarea
elegirNuevoJuguete juguetes esMejor perro =
  recibirPrimero (filter (esMejor (juguete perro)) juguetes) perro

recibirPrimero :: [Juguete] -> Tarea
recibirPrimero []        perro = perro
recibirPrimero (x : _)   perro = recibirJuguete x perro


(map nombre . take 5 . filter (puedenJugarJuntos sultan)) perrosDeAcademia


--Sí, es posible, gracias a la evaluación diferida. filter no recorre toda la lista de una vez, sino que va entregando elementos a medida que se los piden. take 5 solo necesita los primeros 5 que cumplan, así que cuando los obtiene deja de pedir y el resto de la lista infinita nunca se evalúa. Por eso la consulta converge.