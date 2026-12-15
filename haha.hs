data Usuario = Usuario {
    username :: String,
    contrasenia :: String,
    edad :: Int,
    seguidos :: [String],
    activo :: Bool
} deriving (Show, Eq)

miguel = Usuario "Miguel" "hola123" 21 ["Juana", "Jose"] True
jose   = Usuario "Jose" "chau456" 30 ["Miguel"] False
juana  = Usuario "Juana" "qwerty" 25 ["Miguel", "Jose"] True


puntaje :: Usuario -> Number
puntaje usuario = puntajePorNombre (username usuario) + puntajePorSeguidos (seguidos usuario)

puntajePorNombre :: String -> Number
puntajePorNombre "" = -3
puntajePorNombre ('M':_) = 5
puntajePorNombre _ = 0

puntajePorSeguidos :: [String] -> Number
puntajePorSeguidos seguidos
  | null seguidos = -2
  | length seguidos > 2 = 10
  | otherwise = 0


  esRedituable :: Usuario -> Bool
esRedituable usuario = esMiguelJoven usuario || esJMayor usuario

esMiguelJoven :: Usuario -> Bool
esMiguelJoven usuario = username usuario == "Miguel" && edad usuario `elem` [21, 22]

esJMayor :: Usuario -> Bool
esJMayor usuario = head (username usuario) == 'J' && edad usuario > 26


todosLosUsuarios :: [Usuario]
todosLosUsuarios = [miguel, jose, juana]

tieneRedActiva :: Usuario -> Bool
tieneRedActiva usuario = activo usuario && all (activo . encontrarUsuario) (seguidos usuario)

encontrarUsuario :: String -> Usuario
encontrarUsuario nombre = head (filter ((== nombre) . username) todosLosUsuarios)


seguidosDe :: [Usuario] -> Usuario -> [Usuario]
seguidosDe usuarios usuario = filter ((`elem` seguidos usuario) . username) usuarios

tieneRedActiva :: [Usuario] -> Usuario -> Bool
tieneRedActiva usuarios usuario = all activo (usuario : seguidosDe usuarios usuario)


elMasSeguidor :: [Usuario] -> Usuario
elMasSeguidor usuarios = foldl1 elQueTieneMasSeguidos usuarios

elQueTieneMasSeguidos :: Usuario -> Usuario -> Usuario
elQueTieneMasSeguidos elMejor usuario
  | cantidadSeguidos usuario > cantidadSeguidos elMejor = usuario
  | otherwise = elMejor


-- El tipo de f es (Ord a, Num r, Ord r) => a -> a -> (a -> r) -> [(a, r, z)] -> r. 
-- Se puede usar con los casos c y d. En a falla c, porque even devuelve Bool y se necesita un número. En b falla la lista, porque x tiene que ser del tipo de a (String). En e falla c, porque (+) devuelve una función, y además la lista de z mezcla tipos. En f la lista tiene dos elementos y el pattern matching solo acepta una lista de un elemento. 