{- |ca
Module      : Tarefa3_2021li1g019
Description : Representação textual do jogo
Copyright   : Rodrigo Castro <a100694@alunos.uminho.pt>;
            : Martim Redondo <a100664@alunos.uminho.pt>;

Módulo para a realização da Tarefa 3 do projeto de LI1 em 2021/22.
-}
module Tarefa3_2021li1g019 where

import LI12122
import Tarefa2_2021li1g019

instance Show Jogo where
    show jogo = funcJogo jogo

-- | Esta função é responsável pelo show e concatena todas as outra funções

funcJogo :: Jogo -> String
funcJogo (Jogo mapa jogador) = acumula2 mapa jogador

-- | Esta primeira pega numa linha que é um conjunto de conjunto de Pecas e transforma em String com ajuda da funcLinha

funcMapa :: Mapa -> String
funcMapa [] = ""
funcMapa (x:xs) | null xs = funcLinha x ++ funcMapa xs 
               | otherwise = funcLinha x ++ "\n" ++ funcMapa xs

-- | A funcLinha recebe um conjunto de Pecas correspondente a uma linha e transforma em String membro a membro com a ajuda da funcPeca

funcLinha :: [Peca] -> String
funcLinha [] = ""
funcLinha (x:xs) = funcPeca x : funcLinha xs

-- | A funcPeca finalmente dá a atribuição correta de cada peca no mapa

funcPeca :: Peca -> Char
funcPeca p = case p of
                Bloco -> 'X'
                Porta -> 'P'
                Caixa -> 'C'
                Vazio -> ' '
 
-- | Nesta função temos a comparação ente o acumulador e a posição do jogador, quando forem iguais o jogador fica nesse local, pois assim posicionamos o jogador enquanto processamos as várias pecas do mapa

jogador :: Int -> Int -> String -> Jogador -> String
jogador x y (h:t) j@(Jogador (x1,y1) _ _) | h == '\n' = h : jogador 0 (y + 1) t j
                                          | x == x1 && y == y1 = funcJogador j : t
                                          | otherwise = h : jogador (x + 1) y t j

-- | Esta função é o acumulador que recebe o vários resultados e processos da funcMapa para assim por o jogador no mapa ao mesmo tempo que o mapa se forma

acumula1 mapa jogar = jogador 0 0 (funcMapa mapa) jogar

-- | Esta função é semelhante a funcPeca só que nos dá a real apresentação que o jogador vai ter no mapa

funcJogador :: Jogador -> Char
funcJogador (Jogador coordenadas direcao bool) = case direcao of
                                                Este -> '>'
                                                Oeste -> '<'

-- | Esta função é a principal e verifica se o jgoador carrega ou não uma caixa consigo através de uma auxiliar e de um acumulador

caixote :: String -> Jogador -> String
caixote mapa (Jogador (x,y) d b) | b = auxCaixote 0 0 mapa (x, y - 1)
                                 | otherwise = mapa

-- | Este acumulador dá os vários posicionamentos do boneco no mapa para assim se verificar se tem a caixa na cabeça ou não nas funções caixote e auxCaixote

acumula2 mapa jogador = caixote (acumula1 mapa jogador) jogador

-- | Esta função é de extrema importância pois é ele que dá a representação gráfica da caixa em cima do jogador, se estiver, pois esta caixa "desaparece" do jogo

auxCaixote :: Int -> Int -> String -> Coordenadas -> String
auxCaixote x y m@(h:t) (x1,y1)  | h == '\n' = h : auxCaixote 0 (y + 1) t (x1,y1)
                                | x == x1 && y == y1 = funcPeca Caixa : t
                                | otherwise = h : auxCaixote (x + 1) y t (x1,y1)