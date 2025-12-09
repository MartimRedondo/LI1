{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{- |
Module      : Tarefa2_2021li1g019
Description : Construção/Desconstrução do mapa
Copyright   : Rodrigo Castro <a100694@alunos.uminho.pt>;
            : Martim Redondo <a100664@alunos.uminho.pt>;

Módulo para a realização da Tarefa 2 do projeto de LI1 em 2021/22.
-}
module Tarefa2_2021li1g019 where

import LI12122

-- | Função principal, transforma uma lista de peças e as suas respetivas coordenadas num 'Mapa', se a lista for vazia, retorna vazio, em outros casos utiliza a função auxiliar constroiFo a começar na posição (0,0)
constroiMapa :: [(Peca, Coordenadas)] -> Mapa
constroiMapa lista  | null lista = []
                    | otherwise  = constroiFo lista (0,0)

-- | Função recursiva que utiliza a constroiFA, se l, o numero de linhas, for maior que maxpecaX, que é o maximo de colunas de uma lista, devolve vazio, começando sempre na 1º coluna.
constroiFo :: [(Peca, Coordenadas)] -> Coordenadas -> Mapa
constroiFo lista (k,l) | l > maximum' (filt2 lista) = []
                       | otherwise = constroiFA lista (k,l) : constroiFo lista (k,l+1)


-- | Vai verificando posição a posição de uma linha, construindo assim uma linha, começa numa coordenada previamente dada.
constroiFA :: [(Peca, Coordenadas)] -> Coordenadas -> [Peca]
constroiFA lista (k,l) | elem (Vazio, (k,l)) lista && k <=    maximum' (filt1 lista) = Vazio : constroiFA lista (k+1,l)
                       | elem (Porta, (k,l)) lista && k <=    maximum' (filt1 lista) = Porta : constroiFA lista (k+1,l)
                       | elem (Caixa, (k,l)) lista && k <=    maximum' (filt1 lista) = Caixa : constroiFA lista (k+1,l)
                       | elem (Bloco, (k,l)) lista && k <=    maximum' (filt1 lista) = Bloco : constroiFA lista (k+1,l)
                       | notElem (Vazio, (k,l)) lista && k <= maximum' (filt1 lista) = Vazio : constroiFA lista (k+1,l)
                       | notElem (Porta, (k,l)) lista && k <= maximum' (filt1 lista) = Vazio : constroiFA lista (k+1,l)
                       | notElem (Caixa, (k,l)) lista && k <= maximum' (filt1 lista) = Vazio : constroiFA lista (k+1,l)
                       | notElem (Bloco, (k,l)) lista && k <= maximum' (filt1 lista) = Vazio : constroiFA lista (k+1,l)
                       | otherwise = []


filt1 :: [(Peca, Coordenadas )] -> [Int]
filt1 = map (fst . snd)

filt2 :: [(Peca, Coordenadas )] -> [Int]
filt2 = map (snd . snd)

maximum' :: Ord a => [a] -> a
maximum' = foldr1 (\x y ->if x >= y then x else y)



maximum'' :: Ord a => [a] -> a
maximum'' [x]       = x
maximum'' (x:x':xs) = maximum' ((if x >= x' then x else x'):xs)





-- | Calcula o numero de colunas que a lista possui -1, uma vez que a posição que a contagem das colunas e linhas começam no 0.

maxpecaY :: [(Peca, Coordenadas)] -> Int
maxpecaY [] = 0
maxpecaY lista = maximum' (filt1 lista)


-- | Calcula o numero de linhas que a lista possui -1, uma vez que a posição que a contagem das colunas e linhas começam no 0.

maxpecaX :: [(Peca, Coordenadas)] -> Int
maxpecaX [] = 0
maxpecaX lista = maximum' (filt2 lista)


-- | Função principal, desconstroi um 'Mapa' para uma lista de peças e as suas respetivas coordenadas. Utiliza a função rr a começar na posição (0,0).

desconstroiMapa :: Mapa -> [(Peca, Coordenadas)]
desconstroiMapa [] = []
desconstroiMapa (h:t) = inv (rr (h:t) 0 0)

-- | A função rr, é recursiva utilizando a desconstroiLinha, formando assim todas as linhas de um mapa.
rr :: Mapa -> Int -> Int -> [(Peca, Coordenadas)]
rr [] _ _    = []

rr (h:t) x y = desconstroiLinha h x y ++ rr t (x+1) y

-- | Desconstroi uma unica linha.
desconstroiLinha :: [Peca] -> Int -> Int -> [(Peca, Coordenadas)]
desconstroiLinha [] _ _ = []
desconstroiLinha (h:t) x y = case h of Vazio -> desconstroiLinha t x (y+1)
                                       Bloco -> (Bloco,(x,y)) : desconstroiLinha t x (y+1)
                                       Porta -> (Porta,(x,y)) : desconstroiLinha t x (y+1)
                                       Caixa -> (Caixa,(x,y)) : desconstroiLinha t x (y+1)

-- | Inverte as coordenadas numa lista de (Peca, Coordenadas).
inv :: [(Peca, Coordenadas)] -> [(Peca, Coordenadas)]
inv [] = []
inv ((k,(x,y)):t) = (k,(y,x)) : inv t

maxpecaX1 :: [(Peca, Coordenadas)] -> Int
maxpecaX1 lista = snd $ snd $ last lista

maxpecaY1 :: [(Peca, Coordenadas)] -> Int
maxpecaY1 lista = fst $ snd $ last lista