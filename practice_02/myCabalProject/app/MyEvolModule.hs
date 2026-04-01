-------------------------------------
-- Практические задание 2. Часть 1 --
-------------------------------------
module MyEvolModule where

data MyEvolution = LUCA 
                | Cyanobacteria 
                | Trilobite 
                | Ichthyostega 
                | Dimetrodon 
                | Archaeopteryx 
                | Morganucodon 
                | Purgatorius 
                | Australopithecine
                | Humans 

instance Show MyEvolution where
    show LUCA = "Last Universal Common Ancestor"
    show Cyanobacteria = "Synechococcus"
    show Trilobite = "Paradoxides"
    show Ichthyostega = "Ichthyostega"
    show Dimetrodon = "Dimetrodon"
    show Archaeopteryx = "Archaeopteryx"
    show Morganucodon = "Morganucodon"
    show Purgatorius = "Purgatorius"
    show Australopithecine = "Australopithecus Afarensis"
    show Humans = "Homo Sapiens"
    

instance Read MyEvolution where
    readsPrec _ str = case str of
        'L':'a':'s':'t':' ':'U':'n':'i':'v':'e':'r':'s':'a':'l':' ':'C':'o':'m':'m':'o':'n':' ':'A':'n':'c':'e':'s':'t':'o':'r':rest -> [(LUCA, rest)]
        'S':'y':'n':'e':'c':'h':'o':'c':'o':'c':'c':'u':'s':rest -> [(Cyanobacteria, rest)]
        'P':'a':'r':'a':'d':'o':'x':'i':'d':'e':'s':rest -> [(Trilobite, rest)]
        'I':'c':'h':'t':'h':'y':'o':'s':'t':'e':'g':'a':rest -> [(Ichthyostega, rest)]
        'D':'i':'m':'e':'t':'r':'o':'d':'o':'n':rest -> [(Dimetrodon, rest)]
        'A':'r':'c':'h':'a':'e':'o':'p':'t':'e':'r':'y':'x':rest -> [(Archaeopteryx, rest)]
        'M':'o':'r':'g':'a':'n':'u':'c':'o':'d':'o':'n':rest -> [(Morganucodon, rest)]
        'P':'u':'r':'g':'a':'t':'o':'r':'i':'u':'s':rest -> [(Purgatorius, rest)]
        'A':'u':'s':'t':'r':'a':'l':'o':'p':'i':'t':'h':'e':'c':'u':'s':' ':'A':'f':'a':'r':'e':'n':'s':'i':'s':rest -> [(Australopithecine, rest)]
        'H':'o':'m':'o':' ':'S':'a':'p':'i':'e':'n':'s':rest -> [(Humans, rest)]

instance Eq MyEvolution where
    (==) LUCA LUCA = True
    (==) Cyanobacteria Cyanobacteria = True
    (==) Trilobite Trilobite = True
    (==) Ichthyostega Ichthyostega = True
    (==) Dimetrodon Dimetrodon = True
    (==) Archaeopteryx Archaeopteryx = True
    (==) Morganucodon Morganucodon = True
    (==) Purgatorius Purgatorius = True
    (==) Australopithecine Australopithecine = True
    (==) Humans Humans = True
    (==) _ _ = False
    (/=) x y = not (x == y)

instance Ord MyEvolution where
    compare Trilobite Trilobite = EQ
    compare Trilobite _ = GT
    compare _ Trilobite = LT
    compare Purgatorius Purgatorius = EQ
    compare Purgatorius _ = GT
    compare _ Purgatorius = LT
    compare Morganucodon Morganucodon = EQ
    compare Morganucodon _ = GT
    compare _ Morganucodon = LT
    compare LUCA LUCA = EQ
    compare LUCA _ = GT
    compare _ LUCA = LT 
    compare Ichthyostega Ichthyostega = EQ
    compare Ichthyostega _ = GT
    compare _ Ichthyostega = LT 
    compare Humans Humans = EQ
    compare Humans _ = GT
    compare _ Humans = LT 
    compare Dimetrodon Dimetrodon = EQ
    compare Dimetrodon _ = GT
    compare _ Dimetrodon = LT 
    compare Cyanobacteria Cyanobacteria = EQ
    compare Cyanobacteria _ = GT
    compare _ Cyanobacteria = LT 
    compare Australopithecine Australopithecine = EQ
    compare Australopithecine _ = GT
    compare _ Australopithecine = LT 
    compare Archaeopteryx Archaeopteryx = EQ
    compare Archaeopteryx _ = GT
    compare _ Archaeopteryx = LT 
    compare _ _ = undefined 

instance Enum MyEvolution where
    toEnum 0 = Archaeopteryx
    toEnum 1 = Australopithecine
    toEnum 2 = Cyanobacteria
    toEnum 3 = Dimetrodon
    toEnum 4 = Humans
    toEnum 5 = Ichthyostega
    toEnum 6 = LUCA
    toEnum 7 = Morganucodon
    toEnum 8 = Purgatorius
    toEnum 9 = Trilobite
    fromEnum Archaeopteryx = 0
    fromEnum Australopithecine = 1
    fromEnum Cyanobacteria = 2
    fromEnum Dimetrodon = 3
    fromEnum Humans = 4
    fromEnum Ichthyostega = 5
    fromEnum LUCA = 6
    fromEnum Morganucodon = 7
    fromEnum Purgatorius = 8
    fromEnum Trilobite = 9

instance Bounded MyEvolution where
    minBound = Archaeopteryx
    maxBound = Trilobite

    

data MyEvolution' = LUCA'
                | Cyanobacteria' 
                | Trilobite' 
                | Ichthyostega'
                | Dimetrodon' 
                | Archaeopteryx' 
                | Morganucodon' 
                | Purgatorius' 
                | Australopithecine'
                | Humans'
                deriving (Show, Read, Eq, Ord, Enum, Bounded)