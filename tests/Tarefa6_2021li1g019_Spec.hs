module Tarefa6_2021li1g019_Spec where

import Test.HUnit

import LI12122
import Tarefa2_2021li1g019
import Tarefa4_2021li1g019
import Tarefa6_2021li1g019
import Fixtures

testsT6 =
    test
        [ "Tarefa6 - mapa m1e4" ~: Just [Trepar,AndarEsquerda,AndarEsquerda,AndarEsquerda,AndarEsquerda] ~=? resolve m1e4 5
         ,"Tarefa6 - mapa impossivel" ~: Nothing ~=? resolve m1e3 6
         ,"Tarefa6 - mapa m1e1" ~: Just [AndarEsquerda,Trepar,AndarEsquerda,AndarEsquerda,AndarEsquerda,AndarEsquerda] ~=? resolve m1e1 6
         ,"Tarefa6 - mapa m1e2" ~: Just [AndarEsquerda,AndarEsquerda] ~=? resolve m1e2 2 
     ] 