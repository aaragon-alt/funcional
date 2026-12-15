data Usuario = Usuario{
    nick::String,
    indiceFelicidad::Int,
    librosQueAdquirio:: [Libro],
    libroQueLeyo:: [Libro]
}

data Libro = Libro {
    titulo::String,
    autor::Autor,
    cantidadPaginas::Int,
    afecta::Efecto
}

harryPotter :: Libro
harryPotter = Libro "Harry Potter" "Jk Rowling" 800
(\usuario -> usuario { indiceFelicidad = indiceFelicidad usuario + 10 })


agus :: Usuario
agus = Usuario "Agus" 50 [harryPotter] [principito]


data Humor = Dramatica | Absurda | Satirica | Otra

comedia :: Humor -> Efecto
comedia Dramatica = id
comedia Absurda   = modificarFelicidad (+ 5)
comedia Satirica  = modificarFelicidad (* 2)
comedia Otra      = modificarFelicidad (+ 10)

modificarFelicidad :: (Int -> Int) -> Efecto
modificarFelicidad f usuario =
  usuario { indiceFelicidad = f (indiceFelicidad usuario) }

cienciaFiccion :: Efecto
cienciaFiccion usuario = usuario { nick = reverse (nick usuario) }

terror :: Efecto
terror usuario = usuario { librosAdquiridos = [] }

leerLibro :: Libro -> Usuario -> Usuario
leerLibro libro = afecta libro . agregarALeidos libro

agregarALeidos :: Libro -> Usuario -> Usuario
agregarALeidos libro usuario =
  usuario { librosLeidos = libro : librosLeidos usuario }

  mismoLibro :: Libro -> Libro -> Bool
mismoLibro libro1 libro2 =
  titulo libro1 == titulo libro2 && autor libro1 == autor libro2

leyoLibro :: Libro -> Usuario -> Bool
leyoLibro libro = any (mismoLibro libro) . librosLeidos

ponerseAlDia :: Usuario -> Usuario
ponerseAlDia usuario =
  foldl (flip leerLibro) usuario (filter (not . flip leyoLibro usuario) (librosAdquiridos usuario))

 esFanatico :: Autor -> Usuario -> Bool
esFanatico unAutor = all ((== unAutor) . autor) . librosLeidos 


data TipoLibro = Cuento | NovelaCorta | Novela deriving (Eq, Show)

tipoDeLibro :: Libro -> TipoLibro
tipoDeLibro libro
  | paginas libro < 100  = Cuento
  | paginas libro <= 200 = NovelaCorta
  | otherwise            = Novela


  titulosAdquiridosDeTipo :: TipoLibro -> Usuario -> [String]
titulosAdquiridosDeTipo tipo =
  map titulo . filter ((== tipo) . tipoDeLibro) . librosAdquiridos