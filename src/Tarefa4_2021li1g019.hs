{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{- |
Module      : Tarefa4_2021li1g019
Description : Movimentação do personagem
Copyright   : Rodrigo Castro <a100694@alunos.uminho.pt>;
            : Martim Redondo <a100664@alunos.uminho.pt>;

Módulo para a realização da Tarefa 4 do projeto de LI1 em 2021/22.
-}
module Tarefa4_2021li1g019 where


import LI12122
import Tarefa2_2021li1g019
import Tarefa3_2021li1g019

moveJogador :: Jogo -> Movimento -> Jogo
moveJogador (Jogo mapa (Jogador (y,x) d f)) movimento | movimento == AndarEsquerda = moveJogador1 (Jogo mapa (Jogador (y,x) d f)) movimento
                                                      | movimento == AndarDireita  = moveJogador1 (Jogo mapa (Jogador (y,x) d f)) movimento
                                                      | movimento == Trepar        = moveJogador2 (Jogo mapa (Jogador (y,x) d f)) movimento
                                                      | otherwise =                  moveJogador3 (Jogo mapa (Jogador (y,x) d f)) movimento
-- | Mostra as várias situações em que o boneco se move tanto para a esquerda

moveJogador1 :: Jogo -> Movimento -> Jogo


moveJogador1 (Jogo mapa (Jogador (y,x) direcao False)) AndarEsquerda | (Vazio, (y-1,x)) `elem` mapaVaz && (Bloco, (y-1,x+1)) `elem` mapaVaz                                 = Jogo mapa (Jogador (y-1,x) Oeste False)
                                                                     | (Vazio, (y-1,x)) `elem` mapaVaz && (Caixa, (y-1,x+1)) `elem` mapaVaz                                 = Jogo mapa (Jogador (y-1,x) Oeste False)
                                                                     | (Vazio, (y-1,x)) `elem` mapaVaz && (Vazio, (y-1,x+1)) `elem` mapaVaz && length hcd == 1              = Jogo mapa (Jogador pcd  Oeste False)
                                                                     | (Porta, (y-1,x)) `elem` mapaVaz                                                                      = Jogo mapa (Jogador (y-1,x) Oeste False)
                                                                     | otherwise = Jogo mapa (Jogador (y,x) Oeste False)
            where mapaVaz = desconstroiMapaComVazio mapa
                  hcd = haChao (desconstroiMapa mapa ) (y-1,x)
                  pcd = paresParaCoor (haChao (desconstroiMapa mapa) (y-1,x))



moveJogador1 (Jogo mapa (Jogador (y,x) direcao True)) AndarEsquerda | (Vazio, (y-1,x)) `elem` mapaVaz && (Vazio, (y-1,x-1)) `elem` mapaVaz && (Bloco, (y-1,x+1)) `elem` mapaVaz                        = Jogo mapa (Jogador (y-1,x) Oeste True)
                                                                    | (Vazio, (y-1,x)) `elem` mapaVaz && (Vazio, (y-1,x-1)) `elem` mapaVaz && (Caixa, (y-1,x+1)) `elem` mapaVaz                        = Jogo mapa (Jogador (y-1,x) Oeste True)
                                                                    | (Vazio, (y-1,x)) `elem` mapaVaz && (Vazio, (y-1,x+1)) `elem` mapaVaz && (Vazio, (y-1,x-1)) `elem` mapaVaz && length hcd == 1     = Jogo mapa (Jogador pcd  Oeste True)
                                                                    | (Porta, (y-1,x)) `elem` mapaVaz && (Vazio, (y-1,x+1)) `elem` mapaVaz                                                             = Jogo mapa (Jogador (y-1,x) Oeste True)
                                                                    | otherwise = Jogo mapa (Jogador (y,x) Oeste True)
            where mapaVaz = desconstroiMapaComVazio mapa
                  hcd = haChao (desconstroiMapa mapa ) (y-1,x)
                  pcd = paresParaCoor (haChao (desconstroiMapa mapa) (y-1,x))

-- |Mostra as várias situações em que o boneco se move tanto para a direita

moveJogador1 (Jogo mapa (Jogador (y,x) direcao False)) AndarDireita  | (Vazio, (y+1,x)) `elem` mapaVaz && (Bloco, (y+1,x+1)) `elem` mapaVaz                                 = Jogo mapa (Jogador (y+1,x) Este False)
                                                                     | (Vazio, (y+1,x)) `elem` mapaVaz && (Caixa, (y+1,x+1)) `elem` mapaVaz                                 = Jogo mapa (Jogador (y+1,x) Este False)
                                                                     | (Vazio, (y+1,x)) `elem` mapaVaz && (Vazio, (y+1,x+1)) `elem` mapaVaz && length hcd == 1              = Jogo mapa (Jogador pcd  Este False)
                                                                     | (Porta, (y+1,x)) `elem` mapaVaz                                                                      = Jogo mapa (Jogador (y+1,x) Este False)
                                                                     | otherwise = Jogo mapa (Jogador (y,x) Este False)
            where mapaVaz = desconstroiMapaComVazio mapa
                  hcd = haChao (desconstroiMapa mapa ) (y+1,x)
                  pcd = paresParaCoor (haChao (desconstroiMapa mapa) (y+1,x))


moveJogador1 (Jogo mapa (Jogador (y,x) direcao True)) AndarDireita  | (Vazio, (y+1,x)) `elem` mapaVaz && (Vazio, (y+1,x-1)) `elem` mapaVaz && (Bloco, (y+1,x+1)) `elem`mapaVaz                         = Jogo mapa (Jogador (y+1,x) Este True)
                                                                    | (Vazio, (y+1,x)) `elem` mapaVaz && (Vazio, (y+1,x-1)) `elem` mapaVaz && (Caixa, (y+1,x+1)) `elem`mapaVaz                         = Jogo mapa (Jogador (y+1,x) Este True)
                                                                    | (Vazio, (y+1,x)) `elem` mapaVaz && (Vazio, (y+1,x+1)) `elem` mapaVaz && (Vazio, (y+1,x-1)) `elem` mapaVaz && length hcd == 1     = Jogo mapa (Jogador pcd  Este True)
                                                                    | (Porta, (y+1,x)) `elem` mapaVaz && (Vazio, (y+1,x+1)) `elem` mapaVaz                                                             = Jogo mapa (Jogador (y+1,x) Este True)
                                                                    | otherwise = Jogo mapa (Jogador (y,x) Este True)
            where mapaVaz = desconstroiMapaComVazio mapa
                  hcd = haChao (desconstroiMapa mapa ) (y+1,x)
                  pcd = paresParaCoor (haChao (desconstroiMapa mapa) (y+1,x))

-- | As situações em que pode trepar

moveJogador2 :: Jogo -> Movimento -> Jogo


moveJogador2 (Jogo mapa (Jogador (y,x) Oeste False)) Trepar | (Bloco, (y-1,x)) `elem` mapaVaz && (Vazio, (y-1, x-1)) `elem` mapaVaz && (Vazio, (y, x-1)) `elem` mapaVaz = Jogo mapa (Jogador (y-1,x-1)  Oeste False)
                                                            | (Caixa, (y-1,x)) `elem` mapaVaz && (Vazio, (y-1, x-1)) `elem` mapaVaz && (Vazio, (y, x-1)) `elem` mapaVaz = Jogo mapa (Jogador (y-1,x-1)  Oeste False)
                                                            | (Bloco, (y-1,x)) `elem` mapaVaz && (Porta, (y-1, x-1)) `elem` mapaVaz && (Vazio, (y, x-1)) `elem` mapaVaz = Jogo mapa (Jogador (y-1,x-1)  Oeste False)
                                                            | (Caixa, (y-1,x)) `elem` mapaVaz && (Porta, (y-1, x-1)) `elem` mapaVaz && (Vazio, (y, x-1)) `elem` mapaVaz = Jogo mapa (Jogador (y-1,x-1)  Oeste False)
                                                            |  otherwise = Jogo mapa (Jogador (y,x) Oeste False)
           where  mapaVaz = desconstroiMapaComVazio mapa
                 
moveJogador2 (Jogo mapa (Jogador (y,x) Oeste True)) Trepar | (Bloco, (y-1,x)) `elem` mapaVaz && (Vazio, (y-1, x-1)) `elem` mapaVaz && (Vazio, (y-1, x-2)) `elem` mapaVaz && (Vazio, (y, x-2)) `elem` mapaVaz = Jogo mapa (Jogador (y-1,x-1)  Oeste True)
                                                           | (Caixa, (y-1,x)) `elem` mapaVaz && (Vazio, (y-1, x-1)) `elem` mapaVaz && (Vazio, (y-1, x-2)) `elem` mapaVaz && (Vazio, (y, x-2)) `elem` mapaVaz = Jogo mapa (Jogador (y-1,x-1)  Oeste True)
                                                           | (Bloco, (y-1,x)) `elem` mapaVaz && (Porta, (y-1, x-1)) `elem` mapaVaz && (Vazio, (y-1, x-2)) `elem` mapaVaz && (Vazio, (y, x-2)) `elem` mapaVaz = Jogo mapa (Jogador (y-1,x-1)  Oeste True)
                                                           | (Caixa, (y-1,x)) `elem` mapaVaz && (Porta, (y-1, x-1)) `elem` mapaVaz && (Vazio, (y-1, x-2)) `elem` mapaVaz && (Vazio, (y, x-2)) `elem` mapaVaz = Jogo mapa (Jogador (y-1,x-1)  Oeste True)
                                                           | otherwise = Jogo mapa (Jogador (y,x) Oeste True)
            where  mapaVaz = desconstroiMapaComVazio mapa

moveJogador2 (Jogo mapa (Jogador (y,x) Este False)) Trepar | (Bloco, (y+1,x)) `elem` mapaVaz && (Vazio, (y+1, x-1)) `elem` mapaVaz && (Vazio, (y, x-1)) `elem` mapaVaz = Jogo mapa (Jogador (y+1,x-1)  Este False)
                                                           | (Caixa, (y+1,x)) `elem` mapaVaz && (Vazio, (y+1, x-1)) `elem` mapaVaz && (Vazio, (y, x-1)) `elem` mapaVaz = Jogo mapa (Jogador (y+1,x-1)  Este False)
                                                           | (Bloco, (y+1,x)) `elem` mapaVaz && (Porta, (y+1, x-1)) `elem` mapaVaz && (Vazio, (y, x-1)) `elem` mapaVaz = Jogo mapa (Jogador (y+1,x-1)  Este False)
                                                           | (Caixa, (y+1,x)) `elem` mapaVaz && (Porta, (y+1, x-1)) `elem` mapaVaz && (Vazio, (y, x-1)) `elem` mapaVaz = Jogo mapa (Jogador (y+1,x-1)  Este False)
                                                           | otherwise = Jogo mapa (Jogador (y,x) Este False)
            where  mapaVaz = desconstroiMapaComVazio mapa
                                                         
moveJogador2 (Jogo mapa (Jogador (y,x) Este True)) Trepar | (Bloco, (y+1,x)) `elem` mapaVaz && (Vazio, (y+1, x-1)) `elem` mapaVaz && (Vazio, (y+1, x-2)) `elem` mapaVaz && (Vazio, (y, x-2)) `elem` mapaVaz = Jogo mapa (Jogador (y+1,x-1)  Este True)
                                                          | (Caixa, (y+1,x)) `elem` mapaVaz && (Vazio, (y+1, x-1)) `elem` mapaVaz && (Vazio, (y+1, x-2)) `elem` mapaVaz && (Vazio, (y, x-2)) `elem` mapaVaz = Jogo mapa (Jogador (y+1,x-1)  Este True)
                                                          | (Bloco, (y+1,x)) `elem` mapaVaz && (Porta, (y+1, x-1)) `elem` mapaVaz && (Vazio, (y+1, x-2)) `elem` mapaVaz && (Vazio, (y, x-2)) `elem` mapaVaz = Jogo mapa (Jogador (y+1,x-1)  Este True)
                                                          | (Caixa, (y+1,x)) `elem` mapaVaz && (Porta, (y+1, x-1)) `elem` mapaVaz && (Vazio, (y+1, x-2)) `elem` mapaVaz && (Vazio, (y, x-2)) `elem` mapaVaz = Jogo mapa (Jogador (y+1,x-1)  Este True)
                                                          | otherwise = Jogo mapa (Jogador (y,x) Este True)
            where  mapaVaz = desconstroiMapaComVazio mapa


-- | Esta função aplica o moveJogador de forma recursiva para dar o processo dos varios movimentos que o jogador faz no mapa 

correrMovimentos :: Jogo -> [Movimento] -> Jogo
correrMovimentos jogo [] = jogo 
correrMovimentos jogo (h:t) = correrMovimentos (moveJogador jogo h) t


-- | Os diversos casos possiveis para pegar na caixa PS: criamos um novo moveJogador pois estava a dar conflito com o anterior e para ser passivel de compilação decidimos fazer assim


moveJogador3 :: Jogo -> Movimento -> Jogo


moveJogador3 (Jogo mapa (Jogador (y,x) Oeste False)) InterageCaixa | (Caixa,(y-1,x)) `elem` mapaVaz && (Vazio,(y,x-1)) `elem` mapaVaz && (Vazio, (y-1,x-1)) `elem` mapaVaz = Jogo (constroiMapa1 (delete (Caixa,(y-1,x)) mapaVaz)) (Jogador (y,x) Oeste True)
                                                                   | otherwise = Jogo mapa (Jogador (y,x) Oeste False)
                              where mapaVaz = desconstroiMapaComVazio mapa


moveJogador3 (Jogo mapa (Jogador (y,x) Este False)) InterageCaixa | (Caixa,(y+1,x)) `elem` mapaVaz && (Vazio,(y,x-1)) `elem` mapaVaz && (Vazio, (y+1,x-1)) `elem` mapaVaz  = Jogo (constroiMapa1 (delete (Caixa,(y+1,x)) mapaVaz)) (Jogador (y,x) Este True)
                                                                  | otherwise = Jogo mapa (Jogador (y,x) Este False)
                              where mapaVaz = desconstroiMapaComVazio mapa

-- | Os diversos casos possiveis para largar a caixa

moveJogador3 (Jogo mapa (Jogador (y,x) Oeste True)) InterageCaixa  | (Vazio,(y-1,x)) `elem` mapaVaz && (Vazio,(y-1,x-1)) `elem` mapaVaz && (Bloco,(y-1,x+1)) `elem` mapaVaz                    = Jogo (constroiMapa1(([(Caixa,(y-1,x))] ++ mapaVaz1))) (Jogador (y,x) Oeste False)
                                                                   | (Vazio,(y-1,x)) `elem` mapaVaz && (Vazio,(y-1,x-1)) `elem` mapaVaz && (Caixa,(y-1,x+1)) `elem` mapaVaz                    = Jogo (constroiMapa1(([(Caixa,(y-1,x))] ++ mapaVaz1))) (Jogador (y,x) Oeste False)
                                                                   | (Bloco,(y-1,x)) `elem` mapaVaz && (Vazio,(y-1,x-1)) `elem` mapaVaz                                                        = Jogo (constroiMapa1([(Caixa,(y-1,x-1))] ++ mapaVaz1)) (Jogador (y,x) Oeste False)
                                                                   | (Caixa,(y-1,x)) `elem` mapaVaz && (Vazio,(y-1,x-1)) `elem` mapaVaz                                                        = Jogo (constroiMapa1([(Caixa,(y-1,x-1))] ++ mapaVaz1)) (Jogador (y,x) Oeste False)
                                                                   | (Vazio,(y-1,x)) `elem` mapaVaz && (Vazio,(y-1,x-1)) `elem` mapaVaz && (Vazio,(y-1,x+1)) `elem` mapaVaz && length hcd == 1 = Jogo (constroiMapa1(([(Caixa,(pcd))] ++ mapaVaz1))) (Jogador (y,x) Oeste False)
                                                                   | otherwise = Jogo mapa (Jogador (y,x) Oeste True)
                              where mapaVaz = desconstroiMapaComVazio mapa
                                    mapaVaz1 = desconstroiMapa mapa
                                    hcd = haChao (desconstroiMapa mapa ) (y-1,x)
                                    pcd = paresParaCoor (haChao (desconstroiMapa mapa) (y-1,x))

moveJogador3 (Jogo mapa (Jogador (y,x) Este True)) InterageCaixa    | (Vazio,(y+1,x)) `elem` mapaVaz && (Vazio,(y+1,x-1)) `elem` mapaVaz && (Bloco,(y+1,x+1)) `elem` mapaVaz                    = Jogo (constroiMapa1 (([(Caixa,(y+1,x))] ++ mapaVaz1))) (Jogador (y,x) Este False)
                                                                    | (Vazio,(y+1,x)) `elem` mapaVaz && (Vazio,(y+1,x-1)) `elem` mapaVaz && (Caixa,(y+1,x+1)) `elem` mapaVaz                    = Jogo (constroiMapa1 (([(Caixa,(y+1,x))] ++ mapaVaz1))) (Jogador (y,x) Este False)
                                                                    | (Bloco,(y+1,x)) `elem` mapaVaz && (Vazio,(y+1,x-1)) `elem` mapaVaz                                                        = Jogo (constroiMapa1(([(Caixa,(y+1,x-1))] ++ mapaVaz1))) (Jogador (y,x) Este False)
                                                                    | (Caixa,(y+1,x)) `elem` mapaVaz && (Vazio,(y+1,x-1)) `elem` mapaVaz                                                        = Jogo (constroiMapa1(([(Caixa,(y+1,x-1))] ++ mapaVaz1))) (Jogador (y,x) Este False)
                                                                    | (Vazio,(y+1,x)) `elem` mapaVaz && (Vazio,(y+1,x-1)) `elem` mapaVaz && (Vazio,(y+1,x+1)) `elem` mapaVaz && length hcd == 1 = Jogo (constroiMapa1 (([(Caixa,(pcd))] ++ mapaVaz1))) (Jogador (y,x) Este False)
                                                                    | otherwise = Jogo mapa (Jogador (y,x) Este True)
                        
                              where mapaVaz = desconstroiMapaComVazio mapa
                                    mapaVaz1 = desconstroiMapa mapa
                                    hcd = haChao (desconstroiMapa mapa ) (y+1,x)
                                    pcd = paresParaCoor (haChao (desconstroiMapa mapa) (y+1,x))



-- | Esta função retira o primeiro elemento q acontece à lsita e esse elemento vai ser obrigatoriamente a caixa por se encontrar imediatamente à frente do jogador

delete :: (Peca, Coordenadas) -> [(Peca, Coordenadas)] -> [(Peca, Coordenadas)]
delete _ [] = []
delete n (x:xs) | n == x = xs
                | otherwise = x : delete n xs



-- | Esta função verifica se há chao mesmo nao estando este na linha a baixo e na coluna atras/frente 

haChao :: [(Peca, Coordenadas)] -> Coordenadas -> [(Peca, Coordenadas)] 
haChao [] (coluna, linha0) = []
haChao k (coluna, linha0) | linha0 > maxpecaY k = []
                          | (Bloco, (coluna, linha0)) `elem` k = [(Bloco, (coluna, linha0))]
                          | (Caixa, (coluna, linha0)) `elem` k = [(Caixa, (coluna, linha0))]
                          | (Porta, (coluna, linha0)) `elem` k = [portaFunc (Porta, (coluna, linha0))] 
                          | otherwise = haChao k (coluna, linha0 + 1)

portaFunc :: (Peca, Coordenadas) -> (Peca, Coordenadas)
portaFunc (h, (x,y)) = (h, (x,y+1))

-- | Esta função é bastante relevante

paresParaCoor :: [(Peca, Coordenadas)] -> Coordenadas
paresParaCoor [(h,(x,y))] = (x,y-1)

-- | Desconstroi o mapa só que tendo em conta os Vazios, o inv é da tarefa2

desconstroiMapaComVazio :: Mapa -> [(Peca, Coordenadas)]
desconstroiMapaComVazio [] = []
desconstroiMapaComVazio (h:t) = inv (rrComVazio (h:t) 0 0)

-- | Esta função auxilia na desconstrução do mapa tal e qual como a descontroiLinhaComVazio

rrComVazio :: Mapa -> Int -> Int -> [(Peca, Coordenadas)]
rrComVazio [] _ _    = []
rrComVazio (h:t) x y = desconstroiLinhaComVazio h x y ++ rrComVazio t (x+1) y

desconstroiLinhaComVazio :: [Peca] -> Int -> Int -> [(Peca, Coordenadas)]
desconstroiLinhaComVazio [] _ _ = []
desconstroiLinhaComVazio (h:t) x y = case h of Vazio -> (Vazio,(x,y)) : desconstroiLinhaComVazio t x (y+1)
                                               Bloco -> (Bloco,(x,y)) : desconstroiLinhaComVazio t x (y+1)
                                               Porta -> (Porta,(x,y)) : desconstroiLinhaComVazio t x (y+1)
                                               Caixa -> (Caixa,(x,y)) : desconstroiLinhaComVazio t x (y+1)

mapaa :: Mapa 
mapaa =  [ [Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio]
        , [Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Porta, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        ]


-- | Função principal, transforma uma lista de peças e as suas respetivas coordenadas num 'Mapa', se a lista for vazia, retorna vazio, em outros casos utiliza a função auxiliar constroiFo a começar na posição (0,0)
constroiMapa1 :: [(Peca, Coordenadas)] -> Mapa
constroiMapa1 lista  | null lista = []
                    | otherwise  = constroiFo1 lista (0,0)

-- | Função recursiva que utiliza a constroiFA, se l, o numero de linhas, for maior que maxpecaX, que é o maximo de colunas de uma lista, devolve vazio, começando sempre na 1º coluna.
constroiFo1 :: [(Peca, Coordenadas)] -> Coordenadas -> Mapa
constroiFo1 lista (k,l) | l > maxpecaX1 lista = []
                       | otherwise = constroiFA1 lista (k,l) : constroiFo1 lista (k,l+1)


-- | Vai verificando posição a posição de uma linha, construindo assim uma linha, começa numa coordenada previamente dada.
constroiFA1 :: [(Peca, Coordenadas)] -> Coordenadas -> [Peca]
constroiFA1 lista (k,l) | elem (Vazio, (k,l)) lista && k <=    maxpecaY1 lista = Vazio : constroiFA1 lista (k+1,l)
                        | elem (Porta, (k,l)) lista && k <=    maxpecaY1 lista = Porta : constroiFA1 lista (k+1,l)
                        | elem (Caixa, (k,l)) lista && k <=    maxpecaY1 lista = Caixa : constroiFA1 lista (k+1,l)
                        | elem (Bloco, (k,l)) lista && k <=    maxpecaY1 lista = Bloco : constroiFA1 lista (k+1,l)
                        | notElem (Vazio, (k,l)) lista && k <= maxpecaY1 lista = Vazio : constroiFA1 lista (k+1,l)
                        | notElem (Porta, (k,l)) lista && k <= maxpecaY1 lista = Vazio : constroiFA1 lista (k+1,l)
                        | notElem (Caixa, (k,l)) lista && k <= maxpecaY1 lista = Vazio : constroiFA1 lista (k+1,l)
                        | notElem (Bloco, (k,l)) lista && k <= maxpecaY1 lista = Vazio : constroiFA1 lista (k+1,l)
                        | otherwise = []


vrau :: Jogo
vrau = Jogo
     
  [ [Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio],
    [Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio],
    [Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco],
    [Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco],
    [Porta, Vazio, Vazio, Vazio, Caixa, Vazio, Bloco],
    [Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
  ]
        (Jogador (6, 1) Oeste True)