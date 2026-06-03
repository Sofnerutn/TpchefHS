import Text.Show.Functions()
import Data.List (isSuffixOf)

type Truco = Plato -> Plato --cuando una función va a modificar un elto y nada más la hacemos con type
--es básicamente un alias

type Ingrediente = (String , Int) --tupla de 2 eltos

data Plato = UnPlato {
    dificultad :: Int ,
    componentes :: [Ingrediente]
} deriving Show --para poder mostrarlo

data Participante = UnParticipante {
    nombrePart :: String ,
    trucosPart :: [Truco] ,
    especialidad :: Plato
} deriving Show

endulzar :: Int -> Plato -> Plato
endulzar unaCant unPlato =
  unPlato { componentes = ("Azucar", unaCant) : componentes unPlato } -- para llegar a componentes la idea es componentes unPlato
  -- y "unPlato {componentes = ...}" es el mismo plato cambiando sus componentes
-- el corchete es definición
salar :: Int -> Plato -> Plato
salar unaCant unPlato =
    unPlato {componentes = ("Sal", unaCant) : componentes unPlato}

darSabor :: Int -> Int -> Plato -> Plato
darSabor cantSal cantAzucar =
    salar cantSal . endulzar cantAzucar --salar cantSal queda a la espera de un plato que es
    --el que le pasa endulzar cantAzucar y a la derecha de todo app parcial, no hace falta pasar el plato.

duplicarIngrediente :: Ingrediente -> Ingrediente
duplicarIngrediente (nombre , cantidad) = --con pattern matching ataco solo el sdo elto
    (nombre , cantidad * 2) --para que me devuelva un type Ingrediente con los 2 valores

duplicarPorcion :: Plato -> Plato
duplicarPorcion unPlato =
    unPlato {componentes = map duplicarIngrediente . componentes $ unPlato}
    --para acceder a componentes hago lo mismo que venía haciendo. y despues map recorre la lista con
    --duplicarIngrediente y .componentes hago composicion con el $ es lo mismo que 
    --(map duplicarIgrediente.componentes) unPlato

esComplejo :: Plato -> Bool
esComplejo unPlato =
    ((>5).length.componentes $ unPlato) &&
    ((>7).dificultad $ unPlato)

simplificar :: Plato -> Plato
simplificar unPlato
    | esComplejo unPlato = unPlato {
        dificultad = 5,
        componentes = filter ((>=10) . snd ).componentes $ unPlato
      }
        --filter elimina los eltos de cierta lista a través de cierta condicion, hay que pasarle los dos
        --((>=10).snd) es la condición y .componentes $ unPlato vendría a estar siendo la lista
    |otherwise = unPlato


esVegano :: Plato -> Bool
esVegano unPlato =
    (not . elem "Carne" . map fst . componentes $ unPlato) &&
    (not . elem "Huevo" . map fst . componentes $ unPlato) &&
    (not . elem "Leche" . map fst . componentes $ unPlato) &&
    (not . elem "Queso" . map fst . componentes $ unPlato) &&
    (not . elem "Crema" . map fst . componentes $ unPlato)
--elem elto lista así es como funciona. Después lo que hago es pasarle el primer elemento de cada tupla
--entro al plato, componentes, map fst me da solo los primeros eltos (nombres) y esa es la lista que le llega a elem. y niego el valor de vdd
--con not . 

esSinTacc :: Plato -> Bool
esSinTacc unPlato =
    not . elem "Harina" . map fst . componentes $ unPlato --composición

tieneMasDe2grSal :: Ingrediente -> Bool
tieneMasDe2grSal (nombre , cantidad) = --pattern matching?
    nombre == "Sal" && cantidad > 2

noAptoHipertension :: Plato -> Bool
noAptoHipertension unPlato =
 any tieneMasDe2grSal.componentes $ unPlato --uso any

pepe :: Participante
pepe = UnParticipante {
    nombrePart = "Pepe Ronccino" ,
    especialidad = platoPepe ,
    trucosPart = [darSabor 5 2 , simplificar , duplicarPorcion] --definimos a pepe
}

platoPepe :: Plato --definimos el plato de pepe
platoPepe = UnPlato {
    dificultad = 8 ,
    componentes = [("Sal" , 3) , ("Azucar" , 5) , ("Barbacoa" , 10) , ("Pimienta" , 2) , ("Curry" , 1) , ("Huevo" , 1)]
}

aplicarTruco :: Plato -> Truco -> Plato
aplicarTruco unPlato unTruco =
  unTruco unPlato

cocinar :: Participante -> Plato
cocinar unParticipante = --foldl -> funcion acumulador lista y lee la lista de izq a derecha
  foldl aplicarTruco (especialidad unParticipante) (trucosPart unParticipante)

pesoTotal :: Plato -> Int
pesoTotal = foldl (+) 0 . map snd . componentes --no hace falta pasarle unPlato porque la funcion ya lo espera.

esMejorQue :: Plato -> Plato -> Bool
esMejorQue plato1 plato2 =
    (dificultad plato1 > dificultad plato2) && (pesoTotal plato1 < pesoTotal plato2)

esMejorParticipanteQue :: Participante -> Participante -> Bool
esMejorParticipanteQue participante1 participante2 = esMejorQue (cocinar participante1) (cocinar participante2)

mejorParticipante :: Participante -> Participante -> Participante
mejorParticipante partGanador partNuevo 
    | esMejorParticipanteQue partNuevo partGanador = partNuevo
    | otherwise = partGanador

participanteEstrella :: [Participante] -> Participante
participanteEstrella participantes =
    foldl mejorParticipante (head participantes) (tail participantes) --foldl funcion=mejorParticipante, acumulador=head, lista=tail.

armarComponente :: Int -> Componente
armarComponente n = ("Ingrediente" ++show n, n)

platinum :: Plato
platinum = unPlato {
    dificultad = 10 ,
    componentes = map armarComponente [1..]
}
