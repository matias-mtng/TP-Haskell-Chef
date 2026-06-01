
type Ingrediente = String
type Gramos = Int
type Componente = (Ingrediente, Gramos)
type Truco = Plato -> Plato


data Plato = UnPlato {
    dificultad :: Int,
    componentes :: [Componente]
} deriving (Show, Eq)

data Participante = UnParticipante {
    nombre :: String,
    trucos :: [Truco],
    especialidad :: Plato
} 


-- Parte A
ingrediente :: Componente -> Ingrediente
ingrediente = fst

peso :: Componente -> Gramos
peso = snd

agregarComponente :: Componente -> Plato -> Plato
agregarComponente unComponente unPlato = unPlato {
    componentes = unComponente : componentes unPlato
}


endulzar :: Gramos -> Truco
endulzar gramosAzucar unPlato = agregarComponente ("azucar", gramosAzucar) unPlato

salar :: Gramos -> Truco
salar gramosSal unPlato = agregarComponente ("sal", gramosSal) unPlato

darSabor :: Gramos -> Gramos -> Truco
darSabor gramosSal gramosAzucar = salar gramosSal . endulzar gramosAzucar

duplicarPorcion :: Truco
duplicarPorcion unPlato = unPlato {
    componentes = map duplicarComponente (componentes unPlato)
}

duplicarComponente :: Componente -> Componente
duplicarComponente (unIngrediente, unosGramos) = (unIngrediente, unosGramos * 2)


simplificar :: Truco
simplificar unPlato
    | esComplejo unPlato = unPlato { 
        dificultad = 5, 
        componentes = filter pesoMayorA10 (componentes unPlato) 
      }
    | otherwise = unPlato


pesoMayorA10 :: Componente -> Bool
pesoMayorA10 unComponente = peso unComponente >= 10

esVegano :: Plato -> Bool
esVegano unPlato = not (any esProductoAnimal (componentes unPlato))

esProductoAnimal :: Componente -> Bool
esProductoAnimal unComponente = ingrediente unComponente `elem` ["carne", "huevos", "alimentos lácteos"]

esSinTacc :: Plato -> Bool
esSinTacc unPlato = not (tieneIngrediente "harina" unPlato)

tieneIngrediente :: Ingrediente -> Plato -> Bool
tieneIngrediente unIngrediente unPlato = any ((== unIngrediente) . ingrediente) (componentes unPlato)

esComplejo :: Plato -> Bool
esComplejo unPlato = cantidadDeComponentes unPlato > 5 && dificultad unPlato > 7

cantidadDeComponentes :: Plato -> Int
cantidadDeComponentes = length . componentes

noAptoHipertension :: Plato -> Bool
noAptoHipertension unPlato = gramosDe "sal" unPlato > 2

gramosDe :: Ingrediente -> Plato -> Gramos
gramosDe unIngrediente unPlato = 
    sum . map peso . filter ((== unIngrediente) . ingrediente) $ componentes unPlato


-- Parte B
platoHipertensoYComplejo :: Plato
platoHipertensoYComplejo = UnPlato {
    dificultad = 9, 
    componentes = [
        ("sal", 5),
        ("fideos", 200), 
        ("queso", 50), 
        ("crema", 30), 
        ("pimienta", 2), 
        ("nuez moscada", 1) 
    ]
}

pepeRonccino :: Participante
pepeRonccino = UnParticipante {
    nombre = "Pepe Ronccino",
    trucos = [darSabor 2 5, simplificar, duplicarPorcion],
    especialidad = platoHipertensoYComplejo
}

cocinar :: Participante -> Plato
cocinar unParticipante = foldl aplicarTruco (especialidad unParticipante) (trucos unParticipante)

aplicarTruco :: Plato -> Truco -> Plato
aplicarTruco unPlato unTruco = unTruco unPlato

esMejorQue :: Plato -> Plato -> Bool
esMejorQue plato1 plato2 = 
    dificultad plato1 > dificultad plato2 && pesoTotal plato1 < pesoTotal plato2

pesoTotal :: Plato -> Gramos
pesoTotal unPlato = sum (map peso (componentes unPlato))


participanteEstrella :: [Participante] -> Participante
participanteEstrella [unicoParticipante] = unicoParticipante 
participanteEstrella (unParticipante : otrosParticipantes)   
    | cocinar unParticipante `esMejorQue` cocinar mejorDeLosOtros = unParticipante
    | otherwise = mejorDeLosOtros
    where mejorDeLosOtros = participanteEstrella otrosParticipantes