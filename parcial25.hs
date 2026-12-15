plataGastada productos visitante = (sum . map costo . filter ((< 0.1 * plata visitante) . costo)) productos
type Invento = Persona -> Persona

parqueDeDiversiones :: Number -> Invento
parqueDeDiversiones monto persona = gastarPlata monto persona

fantasticoFineastico :: Invento
fantasticoFineastico = parqueDeDiversiones 10

disni :: Invento
disni = parqueDeDiversiones 1000

nobleinador :: Invento
nobleinador persona = agregarAlNombre "Sir " persona

maquinaDeTiempo :: Number -> Invento
maquinaDeTiempo años persona = crecer años persona

inventos :: [Invento]
inventos = [fantasticoFineastico, disni, nobleinador, maquinaDeTiempo 5]

fldsmdfr :: Invento
fldsmdfr persona
  | nombre persona == "Flint" = ganarPlata 100 persona
  | edad persona >= 18        = agregarAlNombre "Loco" persona
  | otherwise                 = crecer 1 persona


  efectividad :: (Agente -> Int) -> [Agente] -> Int
efectividad criterio agentes = (sum . map criterio) agentes

efectividadCiudad :: [Agente] -> Int
efectividadCiudad agentes = 3 * efectividad (length . habilidades) agentes

efectividadSelva :: [Agente] -> Int
efectividadSelva agentes = efectividad ((2+) . length . nombre) agentes

efectividadInternet :: [Agente] -> Int
efectividadInternet agentes = 2 * efectividad (edad . dueño) agentes

veranear aventuras = foldl (flip ($)) candase aventuras


--Consulta	¿Converge?
--a)	No termina de mostrarse (lista infinita). Con foldl, diverge sin devolver nada
--b)	Sí, take limita los elementos
--c)	Sí si hay alguien feliz, si no diverge
--d)	Lista infinita, no termina de mostrarse. Se puede consumir con take


--Caso	¿Se puede?	Parámetro que falla
--a	No	x (es lista, tiene que ser tupla)
--b	Sí	
--c	No	x (lista con tipos mezclados)
--d	Sí	
--e	Sí	
--f	No	h (devuelve una función, no comparable)