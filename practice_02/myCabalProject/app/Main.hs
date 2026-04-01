module Main where

import MyEvolModule (MyEvolution(..))
import Data.List (sort)

main :: IO ()
main = putStrLn $ show $ sort ([LUCA, Cyanobacteria, Trilobite, Ichthyostega, Dimetrodon, Archaeopteryx, Morganucodon, Purgatorius, Australopithecine, Humans])