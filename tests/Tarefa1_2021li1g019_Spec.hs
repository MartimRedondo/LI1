module Tarefa1_2021li1g019_Spec where

import Test.HUnit
import LI12122
import Tarefa1_2021li1g019
import Fixtures

-- Tarefa 1
testsT1 =
  test
    [ "Tarefa 1 - Teste Valida Mapa m1r" ~: True ~=? validaPotencialMapa m1
    , "Tarefa 1 - Teste Valida Mapa vazio" ~: False ~=? validaPotencialMapa [] 
    , "Tarefa 1 - Teste Valida Mapa com 2 portas" ~: False ~=? validaPotencialMapa [(Porta, (0,0)), (Porta, (1,0))] 
    , "Tarefa 1 - Teste Valida Mapa com 2 portas, mas com espaço vazio e chão ao longo do mapa" ~: False ~=? validaPotencialMapa [(Porta, (0,0)), (Porta, (1,0)), (Bloco, (3,0)),(Bloco,  (0,1)), (Bloco, (1,1)), (Bloco,(2,1)), (Bloco, (3,1))]
    , "Tarefa 1 - Teste Valida Mapa com 2 blocos na mesma posição" ~: False ~=? validaPotencialMapa [(Porta, (0,0)), (Bloco, (2,0)), (Bloco, (2,0))] 
    , "Tarefa 1 - Teste Valida Mapa sem espaços vazios " ~: False ~=? validaPotencialMapa [(Porta, (0,0)), (Bloco,(1,0)), (Bloco, (0,1)), (Bloco, (1,1))]
    , "Tarefa 1 - Teste Valida Mapa com 1 espaço vazio " ~: True  ~=? validaPotencialMapa [(Porta, (0,0)), (Bloco,(0,1)), (Bloco, (1,1))]
    , "Tarefa 1 - Teste Valida Mapa com chão ao longo do mapa " ~: True ~=? validaPotencialMapa [(Porta, (0,0)), (Bloco,(0,1)), (Bloco, (1,1))]
    , "Tarefa 1 - Teste Valida mapa com caixa voadora" ~: False ~=? validaPotencialMapa m2
    ]

m2 :: [(Peca, Coordenadas)]
m2 =
  [ (Porta, (0, 3)),
    (Bloco, (0, 4)),
    (Bloco, (1, 4)),
    (Bloco, (2, 4)),
    (Caixa, (3, 1)),
    (Bloco, (3, 4)),
    (Bloco, (4, 4)),
    (Caixa, (4, 3)),
    (Bloco, (5, 4)),
    (Bloco, (6, 4)),
    (Bloco, (6, 3)),
    (Bloco, (6, 2)),
    (Bloco, (6, 1))
    ]