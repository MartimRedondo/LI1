{- |
Module      : Tarefa1_2021li1g019
Description : Validação de um potencial mapa
Copyright   : Rodrigo Castro <a100694@alunos.uminho.pt>;
            : Martim Redondo <a100664@alunos.uminho.pt>;

Módulo para a realização da Tarefa 1 do projeto de LI1 em 2021/22.
-}
module Tarefa1_2021li1g019 where

import Tarefa2_2021li1g019
import LI12122
import Data.List
import Data.Function

-- | A função principal, validaPotencialMapa, junta as 5 funções auxiliares, se todas derem True, o mapa é valido.
validaPotencialMapa :: [(Peca, Coordenadas)] -> Bool
validaPotencialMapa pecas | null pecas = False
                          | otherwise = a && b && c && d && e
            where a = verificaNaoTemCoordenadaRepetidas pecas 
                  b = umaPorta pecas 
                  c = nHCV pecas 
                  d = peloMenosumlugar pecas 
                  e = chao pecas


--1
-- | verificaNaoTemCoordenadaRepetidas- função recursiva que quando encontra uma coordenada repetida devolve false, e se chegar a uma lista com um so membro devolve true.


verificaNaoTemCoordenadaRepetidas :: [(Peca, Coordenadas)] -> Bool
verificaNaoTemCoordenadaRepetidas [x] = True
verificaNaoTemCoordenadaRepetidas ((x,u):t) | u `elem` (map snd t) = False
                                            | otherwise = verificaNaoTemCoordenadaRepetidas t 


--2
-- | Se a função "acum" de uma lista de Peças e as suas respetivas coordenadas for diferente de 1, ou seja, há mais ou menos do que 1 porta na lista, ela devolve False, em caso contrário devolve True.
umaPorta :: [(Peca, Coordenadas)] -> Bool
umaPorta l = if acum l /= 1 then False
             else True

-- | Conta quantas vezes "Porta"  se repete numa lista de peças e as suas respetivas coordenadas         
acum :: [(Peca, Coordenadas)] -> Int
acum [] = 0
acum ((x,y):t) | x == Porta = 1 + acum t
               | otherwise = acum t


--3
-- | Utiliza a função naoHaCaixasVoadoras a começar na posição (0,0), de modo a verificar todo o mapa.

nHCV :: [(Peca, Coordenadas)] -> Bool
nHCV l = naoHaCaixasVoadoras l (0,0)

-- | Verifica se uma caixa é suportada por um bloco, se for suportada por outra caixa, esta coluna de caixas tem que estar suportada por um bloco, senão devolve False.
naoHaCaixasVoadoras :: [(Peca, Coordenadas)] -> Coordenadas -> Bool
naoHaCaixasVoadoras k (y,ys) | ys > maxpecaX k = True
                             | y  > maxpecaY k = naoHaCaixasVoadoras k (0,ys+1) 
                             | (Caixa, (y,ys)) `elem` k = naoHaCaixasVoadoras k (y+1,ys) && ( ( (Bloco, (y,ys+1)) `elem` k ) || ( (Caixa, (y,ys+1)) `elem` k))
                             | otherwise = naoHaCaixasVoadoras k (y+1,ys)
 

--4
-- | Calcula o numero de Peças, incluindo o vazio, que um mapa possui. Depois faz a subtração entre a length da lista e o numero de peças, verificando então se existe,pelo menos, um espaço vazio ou não

peloMenosumlugar :: [(Peca, Coordenadas)] -> Bool
peloMenosumlugar l | Vazio `elem` b = True
                   | otherwise = if length l - k == 0 then False
                                  else True
            where k = ((maxpecaY l) +1) * ((maxpecaX l) +1) 
                  b = sopecas l
-- | Transforma uma lista de peças e as suas respetivas coordenadas, numa lista só de peças
sopecas :: [(Peca, Coordenadas)] -> [Peca]
sopecas [] = []
sopecas ((peca, (y,x)):t) = peca : sopecas t 


--5 
-- | ...

chao :: [(Peca, Coordenadas)] -> Bool
chao cc@((h,(x,y)):t) = test1 (blocoL (coluna1 cc)) cc

coluna1 :: [(Peca, Coordenadas)] -> [(Peca, Coordenadas)] 
coluna1 [] = []
coluna1 (pc@(h,(x,y)):t) | x == 0 && h == Bloco = pc : coluna1 t
                      | otherwise = coluna1 t

blocoL :: [(Peca, Coordenadas)] -> (Peca, Coordenadas)
blocoL cc@((h,(x,y)):t) | y == maxpecaX cc = (h,(x,y))
                        | otherwise = blocoL t

up :: (Peca, Coordenadas) -> [(Peca, Coordenadas)] -> Bool
up (a,(x,y)) cc@((h,(x1,y1)):t) = (Bloco,(x,y-1)) `elem` cc 
                               

up1 :: (Peca, Coordenadas) -> [(Peca, Coordenadas)] -> Bool
up1 (a,(x,y)) cc@((h,(x1,y1)):t) = (Bloco,(x+1,y-1)) `elem` cc 
                                       

down1 :: (Peca, Coordenadas) -> [(Peca, Coordenadas)] -> Bool
down1 (a,(x,y)) cc@((h,(x1,y1)):t) = (Bloco,(x+1,y+1)) `elem` cc 
                                        
down2 :: (Peca, Coordenadas) -> [(Peca, Coordenadas)] -> Bool
down2 (a,(x,y)) cc@((h,(x1,y1)):t) = (Bloco,(x,y+1)) `elem` cc
                                

lado :: (Peca, Coordenadas) -> [(Peca, Coordenadas)] -> Bool
lado (a,(x,y)) cc@((h,(x1,y1)):t) = (Bloco,(x+1,y)) `elem` cc
                                 
test1 :: (Peca, Coordenadas) -> [(Peca, Coordenadas)] -> Bool
test1 (a,(x,y)) cc@((h,(x1,y1)):t)      | x == maxpecaY cc = True
                                        | lado (a,(x,y)) cc = test2 (a,(x+1,y)) cc
                                        | up1 (a,(x,y)) cc = test2 (a,(x+1,y-1)) cc
                                        | down1 (a,(x,y)) cc = test2 (a,(x+1,y+1)) cc
                                        | otherwise = False

test2 :: (Peca, Coordenadas) -> [(Peca, Coordenadas)] -> Bool
test2 pc@(a,(x,y)) cc@((h,(x1,y1)):t)   | x == maxpecaY cc = True
                                        | lado pc cc = test2 (a,(x+1,y)) cc
                                        | up1 pc cc = test2 (a,(x+1,y-1)) cc
                                        | down1 pc cc = test2 (a,(x+1,y+1)) cc
                                        | up pc cc =  test2 (a,(x,y-1)) cc
                                        | down2 pc cc = test3 (a,(x,y+1)) cc
                                        | otherwise = False 

test3 :: (Peca, Coordenadas) -> [(Peca, Coordenadas)] -> Bool
test3 pc@(a,(x,y)) cc@((b,(x1,y1)):t) | down2 pc cc = test3 (a,(x,y+1)) cc
                                      | otherwise = test3 pc cc


