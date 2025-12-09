{- |
Module      : Tarefa6_2021li1gXXX
Description : Resolução de um puzzle

Módulo para a realização da Tarefa 6 do projeto de LI1 em 2021/22.
-}
module Tarefa6_2021li1g019 where

import LI12122
import Tarefa2_2021li1g019
import Tarefa4_2021li1g019
import Data.Tree
import Data.Maybe
import Data.List
import Niveis


{- | Sem dúvida alguma este foi o maior desafio deste trabalho, pois arvores é algo não de dificil compreensão, mas de dificil aplicação, contudo
conseguimos fazer algo com alguma decencia, apesar de não ser muito eficiente. No inicio pensamos fazer de forma diferente em que a arvore seria 8 arvores 
binarias, pois a implementação da arvore binaria e mais simples, contudo não chegamos a nenhum lugar, posteriormente tentamos sem árvore, apesar de conseguirmos
fazer o gerador dos varios movimentos possiveis não conseguimos fazer a parte "mais facil" que era escolher o melhor caminho e utiliza-lo na resolve jogo
, pois a função que gerava movimentos tinha muitas funções o que nos confundiu a função principal.-}



{- | Decidimos mudar o tipo dos nodulos da arvore, para conseguirmos receber uma arvore com o type Nodulos, e assim conseguirmos obter as informações 
que queremos e depois tiramos atraves de outras funções a informação necessaria para no final obtermos a lista de movimentos mais curta para chegar a porta -}

type Nodulos = 
    (Jogo,
     Maybe Movimento,
     Bool, 
     Int 
     )
{- | Como dito em cima, esta árvore vai receber algumas funções para só dar a lista de movimentos que cheguem a porta, pois assim limitamos e não fazemos
listas infinitas, também utilizamos a profundidade, para sabermos o tamanho da lista, o jogo para nos dar as mudançar ao longo do maybe movimento, e maybe movimento
pois o movimento pode não ser util para a ação logo o uso da função movimentoF para checar se o movimento altera algo no jogo, se não alterar esse movimento
não é tido em conta. O problema desta árvore é que vai dar uma lista inconcebível de elementos. logo é de considerar que vá demorar muito a "processar" tanta
informação-}

rTree :: Nodulos -> Tree Nodulos
rTree (jogo,movimento,porta,profundidade) 
    | profundidade == 0 = Node (jogo,Nothing,porta,0) []
    | findB jogo = Node (jogo,movimento,True,profundidade) []
    | otherwise =  Node (jogo,movimento,porta,profundidade) (map rTree nodulos)
      where nodulos = [(moveJogador jogo mov2,Just mov2,(findB jogo),profundidade-1)| mov2 <- (movimentoF jogo)] :: [Nodulos]

{- | Esta função vai ser utilizada diretamente na arvore para ver se chegou a porta o boneco -}

findB :: Jogo -> Bool
findB (Jogo mapa (Jogador coor _ _)) = lookup Porta (desconstroiMapa mapa) == Just coor

{- | Esta função vai ser utilizada diretamente também na arvóre para dar os movimentos uteis e assim limitar um pouco a ramificação da arvore.
Quando digo movimentos uteis, falo de movimentos que vao mudar o estado inicial do jogo seja a direcao ou as coordenadas do jogador -} 


movimentoF :: Jogo -> [Movimento]
movimentoF jogo = filter aux [AndarEsquerda,AndarDireita,Trepar,InterageCaixa]
  where aux movimento = moveJogador jogo movimento /= jogo


{- | Esta função é a que vai extrair a lista de lista de nodulos da arvore, para assim aplicarmos a essa lista de listas auxiliares de maneira a 
retirar o menor caminho -}  

path :: Tree Nodulos -> [[Nodulos]]
path (Node r []) = [[r]]
path (Node r rz) = map (r:) (concatMap path rz)

{- | esta função foi concebida para conseguirmos transformar a lista de lista de nodulos em maybe lista de nodulos para depois aplicarmos a função seguinte-}
 
catchPath l = case (filter k l) of 
                [] -> Nothing
                _  -> Just $ head (sortOn length (filter k l))
  where k = any (\(x,y,bool,_) -> bool)


{- | Esta função finalmente consegue retirar o maybe [movimento] da arvore para poder ser aplicada no resolver jogo -}

getMovs :: Maybe [Nodulos] -> Maybe [Movimento]
getMovs Nothing = Nothing
getMovs (Just l) = Just (catMaybes  (map (\(x,movimento,y,ys) -> movimento) l))

{- | Esta é a função que junta os caminhos todos desde a árvore até a lista de maybe movimento para assim conseguirmos aplicar o robo
o inteiro dado aqui vai ser o mesmo que a profundidade da arvore, para o pc nao processar de mais, visto que se o mapa for pequeno o n vai ser pequeno 
de outra forma se o mapa for mais complicado ou maior o n vai ser maior, logo esse n terá que ser dado pelo utilizador -}

resolveJogo :: Int -> Jogo ->  Maybe [Movimento]
resolveJogo n jogo = getMovs $ catchPath $ path $ rTree (jogo,Nothing,False,n+1)
