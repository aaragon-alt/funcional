```haskell
-- Harry Potter y el Examen de Funcional

-------------------------------------------------
-- 1. Modelado
-------------------------------------------------
-- Uso data para Mago porque los campos tienen nombre y no dependen de la posición.
-- Un Hechizo es una función, porque transforma a un mago.

data Mago = Mago {
  nombre   :: String,
  edad     :: Int,
  salud    :: Int,
  hechizos :: [Hechizo]
}

type Hechizo = Mago -> Mago

modificarSalud :: (Int -> Int) -> Mago -> Mago
modificarSalud f mago = mago { salud = f (salud mago) }

curar :: Int -> Hechizo
curar cantidad = modificarSalud (+ cantidad)

lanzarRayo :: Hechizo
lanzarRayo mago
  | salud mago > 10 = modificarSalud (subtract 10) mago
  | otherwise       = modificarSalud (`div` 2) mago

amnesia :: Int -> Hechizo
amnesia n mago = mago { hechizos = drop n (hechizos mago) }

confundir :: Hechizo
confundir mago = head (hechizos mago) mago

-------------------------------------------------
-- 2. Funciones
-------------------------------------------------

poder :: Mago -> Int
poder mago = salud mago + edad mago * length (hechizos mago)

daño :: Hechizo -> Mago -> Int
daño hechizo mago = salud mago - salud (hechizo mago)

diferenciaDePoder :: Mago -> Mago -> Int
diferenciaDePoder mago1 mago2 = abs (poder mago1 - poder mago2)

-------------------------------------------------
-- 3. Academia
-------------------------------------------------

data Academia = Academia {
  magos :: [Mago],
  examenDeIngreso :: Mago -> Bool
}

-- a
hayRincenwindSinHechizos :: Academia -> Bool
hayRincenwindSinHechizos = any esElBuscado . magos
  where esElBuscado mago = nombre mago == "Rincenwind" && null (hechizos mago)

-- b
viejosSonÑoños :: Academia -> Bool
viejosSonÑoños = all esÑoño . filter ((> 50) . edad) . magos
  where esÑoño mago = length (hechizos mago) > salud mago

-- c
cantidadQueNoPasaria :: Academia -> Int
cantidadQueNoPasaria academia =
  length . filter (not . examenDeIngreso academia) $ magos academia

-- d
sumaEdadSabios :: Academia -> Int
sumaEdadSabios = sum . map edad . filter ((> 10) . length . hechizos) . magos

-------------------------------------------------
-- 4. maximoSegun
-------------------------------------------------

maximoSegun criterio valor comparables =
  foldl1 (mayorSegun $ criterio valor) comparables

mayorSegun evaluador comparable1 comparable2
  | evaluador comparable1 >= evaluador comparable2 = comparable1
  | otherwise = comparable2

-- i
mejorHechizoContra :: Mago -> Mago -> Hechizo
mejorHechizoContra objetivo atacante =
  maximoSegun (flip daño) objetivo (hechizos atacante)

-- ii
mejorOponente :: Mago -> Academia -> Mago
mejorOponente mago academia =
  maximoSegun diferenciaDePoder mago (magos academia)

-------------------------------------------------
-- 5. noPuedeGanarle
-------------------------------------------------

noPuedeGanarle :: Mago -> Mago -> Bool
noPuedeGanarle primero segundo =
  salud primero == salud (foldl (flip ($)) primero (hechizos segundo))
```