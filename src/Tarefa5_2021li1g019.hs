{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{- |
Module      : Tarefa5_2021li1g019
Description : Aplicação Gráfica

Módulo para a realização da Tarefa 5 do projeto de LI1 em 2021/22.
-}



module Main where



import LI12122
import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game
import Graphics.Gloss.Interface.IO.Game
import Graphics.Gloss.Data.Bitmap
import Graphics.Gloss
import Graphics.Gloss.Data.Bitmap
import Data.Maybe
import Graphics.Gloss.Interface.IO.Game
import System.Exit
import Tarefa4_2021li1g019
import Tarefa3_2021li1g019
import Tarefa2_2021li1g019

{- | Antes da leitura do código e da documentação e se possível antes mesmo da compilação, gostariamos de expor o nosso trabalho dizendo que foi baseado
no clássico jogo Block Dude, contudo decidimos tentar inovar e fizemos com uma temática espacial, onde o menu nos é apresentado de maneira casual
,pois depois de compilar e jogar vemos que as palavras são como se fossem feitas "à mão", para dar um ar de jogo "caseiro", algo confortável e divertido de 
se jogar, sem muita artificialidade...apesar de ser tudo feito "artificialmente".  
-}


{- | Defenimos como World estas caracteristicas todas por motivos de facilitar o trabalho para fazer os eventos e por as imagens no mapa, uma vez que 
tudo estava na mesma variavel e assim a função só recebia uma variável, contudo só chegamos a esta conclusão depois de alguma reflexão sobre o trabalho,
porque anteriormente o World estava defenido unicamente como Menu e Jogo (No inicio começamos por não fazer o codigo com imagens, mas com polignos,
para acimilar o processo de utilização do gloss.) 
-}

type World = (Menu, Int, Texture, Imagens)

{- | Nesta parte criamos mais uma variavel que pode tomar várias valores dependendo do valor na função que seja utilizada, claro
que começou como algo simples, só que com a implementação dos níveis e de outras abas para um jogo mais complexo a variavel menu tb foi se compondo
até termos o que vemos. 
-}

data Menu
  = Controlador Opcoes
  | EscolherNivel Niveis
  | ModoJogo Jogo
  | ModoJogoZ Jogo
  | VenceuJogo1 Optionsss
  | VenceuJogo2 Optionsss
  | VenceuJogo3 Optionsss
  | VenceuJogo4 Optionsss
  | VenceuJogo5 
  | Ajuda

-- | Aqui temos os vários niveis presentes no jogo -}

data Niveis = M1 | M2 | M3 | M4 | M5 | Help

{- | Este data mostra-nos as duas opçoes que o utilizar tem depois de vencer o mapa, algo implementado para dar liberdade ao utilizador 
-}

data Optionsss
  = Proximo
  | VoltarMenu

{- | Como opções temos Jogar e Exit, pensamos em por o help aqui, contudo ficaria um menu "sobrecarregado" ,com muita coisa, entao a decisão foi
colocar o help no menu do jogar em conjunto com os niveis, tanto por motivos esteticos, como por ser algo "menos importante" comparativamente ao jogar e
ao exit  
-}

data Opcoes
  = Jogar
  | Exit

{- | Esta data foi utilizada para não nos levar a escrever sempre estas palavras ao longo do codigo por serem picture e nao IO picture o que nos auxiliava
e muito, a escrever funções que recebessem picture ou Texture que também depende de picture. Como podemos ver temos muitas imagens, pois cada nivel,
cada parte é uma imagem diferente, a nossa forma de mostrar o que estava selecionado no menu inicial foi criar duas imagens onde numa apareceria o quadrado
selecionado a branco e o outro preto e a imagem mudava conforme o evento e o mesmo se aplica aos niveis e ao boneco 
-}

data Imagens =
  Imagens
    { 
   lvl1 :: Picture
    ,lvl2  :: Picture
    ,lvl3  :: Picture
    ,lvl4  :: Picture
    ,lvl5 :: Picture
    ,help :: Picture
    ,menuHelp :: Picture
    ,jogar :: Picture
    ,exit :: Picture
    ,superE :: Picture
    ,superO :: Picture
    ,caixa :: Picture
    ,menu1 :: Picture
    ,menu2 :: Picture
    ,menu3 :: Picture
    }

{- | Como dito parcialmente acima, a criação de um variável designada Texture, faz com que o utilizar tenha liberdade para conseguir associar
uma peca a sua picture e assim contruir o mapa, o jogador, .... .
-}

type Texture = [(Peca, Picture)]


{- | utilizamos este tipo de janela pois foi a que nos pareceu mais adequada por ser um jogo facilmente lembrado por ser jogado na Game Boy ou até mesmo
no caricato Nokia de teclas e como tal ambos têm a tela relativamente pequena, daí advém a escolha feita 
-}

window :: Display
window =  InWindow "Block Dude - 019" (920, 400) (0, 0)


{- | Esta constante são os fps do jogo (frames per second), isto pq quando maiores os fps, maior a quantidade de frames (movimentos) detectados
e aplicados na tela, contudo os fps deste jogo podem ser baixos, pois o boneco não tem uma animação extravagante e o mapa está estagnado, excepto
caixas o que nos leva a rodar a poucos fps, por ser um jogo facilmente compilado 
-}

fr :: Int
fr = 25


{- | Estas duas constantes estão a ser defenidas aqui porque vão ser utilizadas em diversas funções, mas o motivo mais importante é para o utilizador
conseguir ajustar a altura e comprimento que deseja para o seu mapa, com intuito de o centrar o maximo possivel para assim ter um jogo mais "bonito"
-}

altura :: Float
altura = 50

comprimento :: Float
comprimento = -150

-- | O l não é nada mais nada menos do que o "tamano" da peça ou os Bites que ela vai ocupar no mapa, sendo esta constante, pois as pecas têm a mesma medida

l :: Float
l = 32



{- | Função draw pega em um World e devolve uma Picture, ou seja é a parte gráfica do Jogo.
A função representa graficamente de métodos diferentes consoante o World que recebe.
-}

draw :: World -> Picture
draw (VenceuJogo1 Proximo, jogo, texture, imgs)         = Pictures [menu3 imgs, Translate (-65) (58) $ Scale (0.2) (0.2) $ Color blue $ Text (show jogo)]
draw (VenceuJogo1 VoltarMenu, jogo, texture, imgs)      = Pictures [menu1 imgs, Translate (-65) (58) $ Scale (0.2) (0.2) $ Color blue $ Text (show jogo)]
draw (VenceuJogo2 Proximo, jogo, texture, imgs)         = Pictures [menu3 imgs, Translate (-65) (58) $ Scale (0.2) (0.2) $ Color blue $ Text (show jogo)]
draw (VenceuJogo2 VoltarMenu, jogo, texture, imgs)      = Pictures [menu1 imgs, Translate (-65) (58) $ Scale (0.2) (0.2) $ Color blue $ Text (show jogo)]
draw (VenceuJogo3 Proximo, jogo, texture, imgs)         = Pictures [menu3 imgs, Translate (-65) (58) $ Scale (0.2) (0.2) $ Color blue $ Text (show jogo)]
draw (VenceuJogo3 VoltarMenu, jogo, texture, imgs)      = Pictures [menu1 imgs, Translate (-65) (58) $ Scale (0.2) (0.2) $ Color blue $ Text (show jogo)]
draw (VenceuJogo4 Proximo, jogo, texture, imgs)         = Pictures [menu3 imgs, Translate (-65) (58) $ Scale (0.2) (0.2) $ Color blue $ Text (show jogo)]
draw (VenceuJogo4 VoltarMenu, jogo, texture, imgs)      = Pictures [menu1 imgs, Translate (-65) (58) $ Scale (0.2) (0.2) $ Color blue $ Text (show jogo)]
draw (VenceuJogo5, jogo, texture, imgs)         = Pictures [menu2 imgs, Translate (-65) (58) $ Scale (0.2) (0.2) $ Color blue $ Text (show jogo)]

draw (Controlador Jogar, jogo, texture, imgs)  = jogar imgs
draw (Controlador Exit, jogo, texture, imgs)   = exit imgs

draw (EscolherNivel M1, jogo, texture, imgs)   = lvl1 imgs
draw (EscolherNivel M2, jogo, texture, imgs)   = lvl2 imgs
draw (EscolherNivel M3, jogo, texture, imgs)   = lvl3 imgs 
draw (EscolherNivel M4, jogo, texture, imgs)   = lvl4 imgs
draw (EscolherNivel M5, jogo, texture, imgs)   = lvl5 imgs
draw (EscolherNivel Help, jogo, texture, imgs) = help imgs

draw (Ajuda, jogo, texture, imgs)              = menuHelp imgs
draw (ModoJogo jogo , passosdados , texture,imgs) = Pictures [Translate (-293) (133) $ Pictures  desenho, Translate (-450) (180) $ Scale (0.1) (0.1) $ Color green $ Text ((show passosdados) ++ " " ++ "Movimentos") ]

  where
    desenho = desenhaMapa ++ [desenhaJogador]
    desenhaMapa = drawMap comprimento altura mapa texture
    desenhaJogador = drawPlayer jogador imgs
    jogador = getJogador jogo
    mapa = getMapa jogo
draw (ModoJogoZ jogo@(Jogo mapa (Jogador (x,y) direcao bool)), passosdados , texture, imgs)        =  Translate (fromIntegral (x*(-32))) (fromIntegral ((y*32) - 110 )) $ Pictures  desenho
  where
    desenho = desenhaMapa ++ [desenhaJogador]
    desenhaMapa = drawMap comprimento altura mapa texture
    desenhaJogador = drawPlayer jogador imgs
    jogador = getJogador jogo
    mapa = getMapa jogo




{- | Estas funções são muito simples, mas também são de extrema importãncia, pois nos dão elementos expecificos, o que facilita o programador, pois evita
utilizar wheres e também o que deixa o codigo mais organizado para quem interpreta 
-}

getMapa :: Jogo -> Mapa
getMapa (Jogo m p) = m

getJogador :: Jogo -> Jogador
getJogador (Jogo m p) = p

{- | Esta função é a principal, onde vai pegar em todas as outras auxiliares necessárias para a contrução do mapa, 
a ideia de construir o mapa desta maneira advém de uma pesquisa intensiva na internet onde um certo informático disse que a forma mais fácil de contruir
um mapa seria fazê-lo parceladamente 
-}

drawMap :: Float -> Float -> Mapa -> Texture-> [Picture]
drawMap _ _ [] _ = []
drawMap x y (h:t) tx = drawL x y h tx ++ drawMap x (y-l) t tx

{- | Desta maneira surgiu-nos a ideia de fazer a leitura da peca e transformar em picture e coloca-la no mapa atraves
da respetiva coordenada 
-}


drawP ::  Float -> Float -> Peca -> Texture-> Picture
drawP x y peca tx = translate x y tuple
   where
      tuple = (fromJust . lookup peca) tx

{- | Depois de a peca colocada no mapa claramente tinhamos toda uma lista restante, então com este problema, fizemos uma função que pegasse na drawP
e a aplicasse recursivamente para contruir uma linha de pecas so que ja no formato picture, e aplicamos por fim o racioncioneo outra vez de fazer o drawMap
atraves da drawL de forma recursiva, para assim se contruir as lnhas todas 
-}

drawL :: Float -> Float -> [Peca] -> Texture ->  [Picture]
drawL _ _ [] _ = []
drawL x y (h:t) tx = drawP x y h tx : drawL (x+l) y t tx


{- | Agora temos que desenhar o jogador, algo que supostamente tinha tudo para ser facil, contudo ele também pode ter a caixa na cabeça o que complica as
coisas, e visto que estamos a lidar com um jogo com um temática espacial é de bom tom usar um astronauta na imagem. Quando ao código adotamos a mesma
ideia da drawMap de desenhar de forma separada cada coisa e juntar numa função em que drawPlayer é a função que vai receber todas as imagens possíveis
para as várias coisas que o player pode fazer e que estão definidas na função drawPlayerAux 
-}

drawPlayer :: Jogador -> Imagens-> Picture
drawPlayer (Jogador (x,y) direcao bool) = drawPlayerAux x y direcao bool

{- | Esta é a função mais relevante da função drawPlayer pois é esta que nos dá o desenho perfeito do jogador, comecemos por explicar a ideia, visto que o
player se torna 1 com a caixa, fizemos uma função que lesse isso mesmo, se o bool for True desenha o boneco mais a caixa em cima da cabeça, de outra forma
desenha só o jogador como podemos ver a caixa tem +28, pois desta forma ela aparece em cima do boneco, por ser o distanciamente certo para parecer que o boneco
 realmente segura a caixaz há duas imagens uma designada superE e outra superO, pois se rodassemos o boneco ele ficaria ao contrario em vez de inverter a direcao
 e como tal esse foi o metodo que arranjamos para conseguir resolver esse problema 
 -}

drawPlayerAux :: Int -> Int ->Direcao -> Bool -> Imagens -> Picture
drawPlayerAux x y Este False imgs = Translate (realX x -l) ((realY y)) ( superE imgs)
drawPlayerAux x y Este True imgs = pictures $ [Translate (realX x -l) (realY y ) (superE imgs)] ++ [Translate (realX x -l) (realY y+28) (caixa imgs)]
drawPlayerAux x y Oeste False imgs = Translate (realX x - l) ((realY y)) ( superO imgs)
drawPlayerAux x y Oeste True imgs = pictures $ [Translate (realX x -l) (realY y ) (superO imgs)] ++ [Translate (realX x - l) (realY y+28) (caixa imgs)]

{- | Estas funções parecem pouco relevantes, contudo são importantes pois nos "ajusta" o player e a caixa ao seu devido espaço mesmo quando anda, para ele
não ocupar mais do que deve ou sair de rota 
-}

realX  :: Int -> Float
realX = (+ comprimento) . (*l) . realToFrac . succ

realY  :: Int -> Float
realY = (+ altura) . (*(-l)) . realToFrac

{- | Agora temos a função que vai dar vida e funcionaliade ao jogo, pois é o que vai dar movimento ao player, interação no menu...
-}

event :: Event -> World -> World

{- | A função event faz com que, quando num certo world, se uma tecla de comando for pressionada, ela vai retornar outro world.
Isto serve para navegeção do menu, jogador, sair do jogo, reiniciar mapa, etc.
Nesta função foi implementada dois comandos para o jogar apenas virar de direção sem ter de se deslocar, achamos que seria uma boa adição jogo. Isto conta como um movimento no contador de movimentos, porém qualquer mapa pode
ser resolvido sem ajuda destes comandos. 
-}

event (EventKey (SpecialKey KeyUp) Down _ _)   (VenceuJogo1 Proximo, jogo, texture, imgs)   = (VenceuJogo1 VoltarMenu, jogo, texture, imgs)
event (EventKey (SpecialKey KeyDown) Down _ _) (VenceuJogo1 Proximo, jogo, texture, imgs)    = (VenceuJogo1 VoltarMenu, jogo, texture, imgs) 
event (EventKey (SpecialKey KeyEnter) Down _ _) (VenceuJogo1 Proximo, jogo, texture, imgs)    = (ModoJogo jogo2, 0, texture, imgs)
event (EventKey (SpecialKey KeyUp) Down _ _)   (VenceuJogo1 VoltarMenu, jogo, texture, imgs)   = (VenceuJogo1 Proximo, jogo, texture, imgs)
event (EventKey (SpecialKey KeyDown) Down _ _) (VenceuJogo1 VoltarMenu, jogo, texture, imgs)    = (VenceuJogo1 Proximo, jogo, texture, imgs) 
event (EventKey (SpecialKey KeyEnter) Down _ _) (VenceuJogo1 VoltarMenu, jogo, texture, imgs)    = (EscolherNivel M1, jogo, texture, imgs)
event (EventKey (SpecialKey KeyUp) Down _ _)   (VenceuJogo2 Proximo, jogo, texture, imgs)   = (VenceuJogo2 VoltarMenu, jogo, texture, imgs)
event (EventKey (SpecialKey KeyDown) Down _ _) (VenceuJogo2 Proximo, jogo, texture, imgs)    = (VenceuJogo2 VoltarMenu, jogo, texture, imgs) 
event (EventKey (SpecialKey KeyEnter) Down _ _) (VenceuJogo2 Proximo, jogo, texture, imgs)    = (ModoJogo jogo3, 0, texture, imgs)
event (EventKey (SpecialKey KeyUp) Down _ _)   (VenceuJogo2 VoltarMenu, jogo, texture, imgs)   = (VenceuJogo2 Proximo, jogo, texture, imgs)
event (EventKey (SpecialKey KeyDown) Down _ _) (VenceuJogo2 VoltarMenu, jogo, texture, imgs)    = (VenceuJogo2 Proximo, jogo, texture, imgs) 
event (EventKey (SpecialKey KeyEnter) Down _ _) (VenceuJogo2 VoltarMenu, jogo, texture, imgs)    = (EscolherNivel M2, jogo, texture, imgs)
event (EventKey (SpecialKey KeyUp) Down _ _)   (VenceuJogo3 Proximo, jogo, texture, imgs)   = (VenceuJogo3 VoltarMenu, jogo, texture, imgs)
event (EventKey (SpecialKey KeyDown) Down _ _) (VenceuJogo3 Proximo, jogo, texture, imgs)    = (VenceuJogo3 VoltarMenu, jogo, texture, imgs) 
event (EventKey (SpecialKey KeyEnter) Down _ _) (VenceuJogo3 Proximo, jogo, texture, imgs)    = (ModoJogo jogo4, 0, texture, imgs)
event (EventKey (SpecialKey KeyUp) Down _ _)   (VenceuJogo3 VoltarMenu, jogo, texture, imgs)   = (VenceuJogo3 Proximo, jogo, texture, imgs)
event (EventKey (SpecialKey KeyDown) Down _ _) (VenceuJogo3 VoltarMenu, jogo, texture, imgs)    = (VenceuJogo3 Proximo, jogo, texture, imgs) 
event (EventKey (SpecialKey KeyEnter) Down _ _) (VenceuJogo3 VoltarMenu, jogo, texture, imgs)    = (EscolherNivel M3, jogo, texture, imgs)
event (EventKey (SpecialKey KeyUp) Down _ _)   (VenceuJogo4 Proximo, jogo, texture, imgs)   = (VenceuJogo4 VoltarMenu, jogo, texture, imgs)
event (EventKey (SpecialKey KeyDown) Down _ _) (VenceuJogo4 Proximo, jogo, texture, imgs)    = (VenceuJogo4 VoltarMenu, jogo, texture, imgs) 
event (EventKey (SpecialKey KeyEnter) Down _ _) (VenceuJogo4 Proximo, jogo, texture, imgs)    = (ModoJogo jogo5, 0, texture, imgs)
event (EventKey (SpecialKey KeyUp) Down _ _)   (VenceuJogo4 VoltarMenu, jogo, texture, imgs)   = (VenceuJogo4 Proximo, jogo, texture, imgs)
event (EventKey (SpecialKey KeyDown) Down _ _) (VenceuJogo4 VoltarMenu, jogo, texture, imgs)    = (VenceuJogo4 Proximo, jogo, texture, imgs) 
event (EventKey (SpecialKey KeyEnter) Down _ _) (VenceuJogo4 VoltarMenu, jogo, texture, imgs)    = (EscolherNivel M4, jogo, texture, imgs)
event (EventKey (SpecialKey KeyEnter) Down _ _) (VenceuJogo5, jogo, texture, imgs)    = (EscolherNivel M5, jogo, texture, imgs)

event (EventKey (SpecialKey KeyEnter) Down _ _) (EscolherNivel M1, jogo, texture, imgs)    = (ModoJogo estadoInicial, 0, texture, imgs)
event (EventKey (SpecialKey KeyRight) Down _ _) (EscolherNivel M1, jogo, texture, imgs)   =  (EscolherNivel M2, jogo, texture, imgs)
event (EventKey (SpecialKey KeyLeft) Down _ _)  (EscolherNivel M2, jogo, texture, imgs)    = (EscolherNivel M1, jogo, texture, imgs)
event (EventKey (SpecialKey KeyRight) Down _ _) (EscolherNivel M2, jogo, texture, imgs)   = (EscolherNivel M3, jogo, texture, imgs)
event (EventKey (SpecialKey KeyEnter) Down _ _) (EscolherNivel M2, jogo, texture, imgs)    = (ModoJogo jogo2, 0, texture, imgs) 
event (EventKey (SpecialKey KeyLeft) Down _ _)  (EscolherNivel M3, jogo, texture, imgs)    = (EscolherNivel M2, jogo, texture, imgs)
event (EventKey (SpecialKey KeyRight) Down _ _) (EscolherNivel M3, jogo, texture, imgs)   = (EscolherNivel M4, jogo, texture, imgs)
event (EventKey (SpecialKey KeyEnter) Down _ _) (EscolherNivel M3, jogo, texture, imgs)    = (ModoJogo jogo3, 0, texture, imgs) 
event (EventKey (SpecialKey KeyLeft) Down _ _)  (EscolherNivel M4, jogo, texture, imgs)    = (EscolherNivel M3, jogo, texture, imgs)
event (EventKey (SpecialKey KeyRight) Down _ _) (EscolherNivel M4, jogo, texture, imgs)   = (EscolherNivel M5, jogo, texture, imgs)
event (EventKey (SpecialKey KeyEnter) Down _ _) (EscolherNivel M4, jogo, texture, imgs)    = (ModoJogo jogo4, 0, texture, imgs) 
event (EventKey (SpecialKey KeyLeft) Down _ _)  (EscolherNivel M5, jogo, texture, imgs)    = (EscolherNivel M4, jogo, texture, imgs)
event (EventKey (SpecialKey KeyRight) Down _ _) (EscolherNivel M5, jogo, texture, imgs)    = (EscolherNivel Help, jogo, texture, imgs)
event (EventKey (SpecialKey KeyEnter) Down _ _) (EscolherNivel M5, jogo, texture, imgs)    = (ModoJogo jogo5, 0, texture, imgs) 
event (EventKey (SpecialKey KeyLeft) Down _ _)  (EscolherNivel Help, jogo, texture, imgs)    = (EscolherNivel M5, jogo, texture, imgs)
event (EventKey (SpecialKey KeyEnter) Down _ _) (EscolherNivel Help, jogo, texture, imgs)    = (Ajuda, jogo, texture, imgs) 
event (EventKey (_) Down _ _) (Ajuda, jogo, texture, imgs)    = (EscolherNivel Help, jogo, texture, imgs) 


event (EventKey (SpecialKey KeyEnter) Down _ _) (Controlador Jogar, jogo,tx, img)   = (EscolherNivel M1, jogo, tx, img)
event (EventKey (SpecialKey KeyDown ) Down _ _) (Controlador Exit, jogo, tx,  img)  = (Controlador Jogar, jogo, tx,  img)
event (EventKey (SpecialKey KeyDown) Down _ _) (Controlador Jogar, jogo, tx, img)   = (Controlador Exit, jogo,tx, img)
event (EventKey (SpecialKey KeyUp) Down _ _) (Controlador Exit, jogo, tx, img)   = (Controlador Jogar, jogo,tx,  img)
event (EventKey (SpecialKey KeyEnter) Down _ _) (Controlador Exit, jogo, tx, img)   = undefined
event (EventKey (SpecialKey KeyUp) Down _ _) (Controlador Jogar, jogo, tx, img)  = (Controlador Exit, jogo,tx,  img)

event (EventKey (SpecialKey KeyDown) Down _ _) (ModoJogo x@(Jogo mapa jogador), jogo, tx, img)     = (ModoJogo $ moveJogador x InterageCaixa, jogo +1, tx, img)
event (EventKey (SpecialKey KeyUp) Down _ _) (ModoJogo x@(Jogo mapa jogador@(Jogador coord Oeste bool)), jogo, tx, img)       | findporta (desconstroiMapa mapa) == cordTreparOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                   | otherwise =  (ModoJogo $ moveJogador x Trepar       , jogo+1, tx, img)

event (EventKey (SpecialKey KeyUp) Down _ _) (ModoJogo x@(Jogo mapa jogador@(Jogador coord Este bool)), jogo, tx, img)       | findporta (desconstroiMapa mapa) == cordTreparEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                   | otherwise =  (ModoJogo $ moveJogador x Trepar       , jogo+1, tx, img)
event (EventKey (SpecialKey KeyLeft) Down _ _) (ModoJogo x@(Jogo mapa jogador@(Jogador coord direcao bool)), jogo, tx, img)     | findporta (desconstroiMapa mapa) == cordAndarOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarEsquerda)  && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarEsquerda)  && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarEsquerda)  && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarEsquerda)  && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarEsquerda)  && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                                                | otherwise = (ModoJogo $ moveJogador x AndarEsquerda, jogo+1, tx, img)
event (EventKey (SpecialKey KeyRight) Down _ _) (ModoJogo x@(Jogo mapa jogador@(Jogador coord direcao bool)), jogo, tx, img)    | findporta (desconstroiMapa mapa) == cordAndarEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarDireita)  && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarDireita)  && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarDireita)  && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarDireita)  && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarDireita)  && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                                                | otherwise = (ModoJogo $ moveJogador x AndarDireita, jogo+1, tx, img)
event (EventKey (Char 'r') Down _ _)  (ModoJogo (Jogo mapa jogador), jogo, tx, img)        | findporta (desconstroiMapa mapa) == (1,4) = (ModoJogo jogo5, 0, tx, img) 
                                                                                           | findporta (desconstroiMapa mapa) == (17,3) = (ModoJogo jogo4, 0, tx, img)  
                                                                                           | findporta (desconstroiMapa mapa) == (1,11) = (ModoJogo jogo3, 0, tx, img) 
                                                                                           | findporta (desconstroiMapa mapa) == (21,7) = (ModoJogo jogo2, 0, tx, img) 
                                                                                           | findporta (desconstroiMapa mapa) == (6,11) = (ModoJogo estadoInicial, 0, tx, img) 
                                                                                           | otherwise = (EscolherNivel M1, 0, tx, img) 
event (EventKey (Char 'a') Down _ _)  (ModoJogo (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs)  = (ModoJogo (Jogo m10 (Jogador coord Oeste bool)), jogo+1, texture, imgs)
event (EventKey (Char 'd') Down _ _)  (ModoJogo (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs)  = (ModoJogo (Jogo m10 (Jogador coord Este bool)) , jogo+1, texture, imgs)
event (EventKey (Char 'v') Down _ _)  (_, jogo,tx, img) = (Controlador Jogar, jogo,tx,  img)

-- MODOJOGOZ

event (EventKey (Char 'c') Down _ _)  (ModoJogoZ (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs) = (ModoJogo (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs)
event (EventKey (Char 'C') Down _ _)  (ModoJogoZ (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs) = (ModoJogo (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs)
event (EventKey (Char 'c') Down _ _)  (ModoJogo (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs) = (ModoJogoZ (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs)
event (EventKey (Char 'C') Down _ _)  (ModoJogo (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs) = (ModoJogoZ (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs)
event (EventKey (SpecialKey KeyLeft) Down _ _) (ModoJogoZ x@(Jogo mapa jogador@(Jogador coord direcao bool)), jogo, tx, img)     | findporta (desconstroiMapa mapa) == cordAndarOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarEsquerda)  && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarEsquerda)  && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarEsquerda)  && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarEsquerda)  && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarEsquerda)  && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                                                | otherwise = (ModoJogoZ $ moveJogador x AndarEsquerda, jogo+1, tx, img)

event (EventKey (SpecialKey KeyRight) Down _ _) (ModoJogoZ x@(Jogo mapa jogador@(Jogador coord direcao bool)), jogo, tx, img)    | findporta (desconstroiMapa mapa) == cordAndarEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == cordAndarEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarDireita)  && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarDireita)  && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarDireita)  && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarDireita)  && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                                                | findporta (desconstroiMapa mapa) == coorJogador (moveJogador x AndarDireita)  && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                                                | otherwise = (ModoJogoZ $ moveJogador x AndarDireita, jogo+1, tx, img)
event (EventKey (Char 'r') Down _ _)  (ModoJogoZ (Jogo mapa jogador), jogo, tx, img)        | findporta (desconstroiMapa mapa) == (1,4) = (ModoJogoZ jogo5, 0, tx, img) 
                                                                                            | findporta (desconstroiMapa mapa) == (17,3) = (ModoJogoZ jogo4, 0, tx, img)  
                                                                                            | findporta (desconstroiMapa mapa) == (1,11) = (ModoJogoZ jogo3, 0, tx, img) 
                                                                                            | findporta (desconstroiMapa mapa) == (21,7) = (ModoJogoZ jogo2, 0, tx, img) 
                                                                                            | findporta (desconstroiMapa mapa) == (6,11) = (ModoJogoZ estadoInicial, 0, tx, img) 
                                                                                            | otherwise = (EscolherNivel M1, 0, tx, img) 
event (EventKey (Char 'a') Down _ _)  (ModoJogoZ (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs)  = (ModoJogoZ (Jogo m10 (Jogador coord Oeste bool)), jogo+1, texture, imgs)
event (EventKey (Char 'd') Down _ _)  (ModoJogoZ (Jogo m10 (Jogador coord direcao bool)), jogo, texture, imgs)  = (ModoJogoZ (Jogo m10 (Jogador coord Este bool)) , jogo+1, texture, imgs)
event (EventKey (SpecialKey KeyDown) Down _ _) (ModoJogoZ x@(Jogo mapa jogador), jogo, tx, img)     = (ModoJogoZ $ moveJogador x InterageCaixa, jogo +1, tx, img)
event (EventKey (SpecialKey KeyUp) Down _ _) (ModoJogoZ x@(Jogo mapa jogador@(Jogador coord Oeste bool)), jogo, tx, img)       | findporta (desconstroiMapa mapa) == cordTreparOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparOste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                   | otherwise =  (ModoJogoZ $ moveJogador x Trepar       , jogo+1, tx, img)
event (EventKey (SpecialKey KeyUp) Down _ _) (ModoJogoZ x@(Jogo mapa jogador@(Jogador coord Este bool)), jogo, tx, img)       | findporta (desconstroiMapa mapa) == cordTreparEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,4) = (VenceuJogo5 , jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (17,3) = (VenceuJogo4 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (1,11) = (VenceuJogo3 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (21,7) = (VenceuJogo2 Proximo, jogo+1, tx, img)
                                                                                                   | findporta (desconstroiMapa mapa) == cordTreparEste (desconstroiMapaComVazio mapa) jogador && findporta (desconstroiMapa mapa) == (6,11) = (VenceuJogo1 Proximo, jogo+1, tx, img)
                                                                                                   | otherwise =  (ModoJogoZ $ moveJogador x Trepar       , jogo+1, tx, img)
event _ w =  w


-- | Esta função é uma auxiliar que retorna as coordenadas de um Jogador

coorJogador :: Jogo -> Coordenadas
coorJogador (Jogo mapa (Jogador coord direcao bool)) = coord

-- | Esta função parte do princípio que há sempre 1 porta num [(Peca, Coordenadas)] e quando este encontra a, devolve as coordenadas desta.

findporta :: [(Peca, Coordenadas )] -> Coordenadas
findporta ((h,(x,y)):t) | h == Porta = (x,y)
                        | otherwise  = findporta t 

-- | Esta função é uma auxiliar que retorna a direção de um Jogador
direcaoPl :: Jogador -> (Int,Int)
direcaoPl (Jogador coord direcao bool) = coord 

-- | A cordTreparOste recebe um mapa em forma de [(Peca, Coordenadas)] e um Jogador e mimica a moveJogador da tarefa4, devolvendo as coordenadas, neste caso quando o jogador está virado para Oeste e tenta trepar

cordTreparOste :: [(Peca, Coordenadas)] -> Jogador -> Coordenadas
cordTreparOste k  (Jogador (y,x) direcao bool)             | bool == False && (Vazio, (y,x-1)) `elem` k && (Vazio, (y-1,x-1)) `elem` k && (Bloco, (y-1,x)) `elem` k = (y-1,x-1)
                                                           | bool == False && (Vazio, (y,x-1)) `elem` k && (Vazio, (y-1,x-1)) `elem` k && (Caixa, (y-1,x)) `elem` k = (y-1,x-1)
                                                           | bool == False && (Vazio, (y,x-1)) `elem` k && (Porta, (y-1,x-1)) `elem` k && (Bloco, (y-1,x)) `elem` k = (y-1,x-1)
                                                           | bool == False && (Vazio, (y,x-1)) `elem` k && (Porta, (y-1,x-1)) `elem` k && (Caixa, (y-1,x)) `elem` k = (y-1,x-1)
                                                           | bool == True && (Vazio, (y,x-1)) `elem` k && (Vazio, (y-1,x-1)) `elem` k && (Bloco, (y-1,x)) `elem` k && (Vazio, (y-1,x-2)) `elem` k && (Vazio, (y,x-2)) `elem` k = (y-1,x-1)
                                                           | bool == True && (Vazio, (y,x-1)) `elem` k && (Vazio, (y-1,x-1)) `elem` k && (Caixa, (y-1,x)) `elem` k && (Vazio, (y-1,x-2)) `elem` k && (Vazio, (y,x-2)) `elem` k = (y-1,x-1)
                                                           | bool == True && (Vazio, (y,x-1)) `elem` k && (Porta, (y-1,x-1)) `elem` k && (Bloco, (y-1,x)) `elem` k && (Vazio, (y-1,x-2)) `elem` k && (Vazio, (y,x-2)) `elem` k = (y-1,x-1)
                                                           | bool == True && (Vazio, (y,x-1)) `elem` k && (Porta, (y-1,x-1)) `elem` k && (Caixa, (y-1,x)) `elem` k && (Vazio, (y-1,x-2)) `elem` k && (Vazio, (y,x-2)) `elem` k = (y-1,x-1)
                                                           | otherwise = (y,x) 

-- | A unica diferença da cordTreparEste e cordTreparOste, é que a cordTreparEste é utilizada quando o jogador está a olhar para Este
cordTreparEste :: [(Peca, Coordenadas)] -> Jogador -> Coordenadas
cordTreparEste k  (Jogador (y,x) direcao bool)             | bool == False && (Vazio, (y,x-1)) `elem` k && (Vazio, (y+1,x-1)) `elem` k && (Bloco, (y+1,x)) `elem` k = (y+1,x-1)
                                                           | bool == False && (Vazio, (y,x-1)) `elem` k && (Vazio, (y+1,x-1)) `elem` k && (Caixa, (y+1,x)) `elem` k = (y+1,x-1)
                                                           | bool == False && (Vazio, (y,x-1)) `elem` k && (Porta, (y+1,x-1)) `elem` k && (Bloco, (y+1,x)) `elem` k = (y+1,x-1)
                                                           | bool == False && (Vazio, (y,x-1)) `elem` k && (Porta, (y+1,x-1)) `elem` k && (Caixa, (y+1,x)) `elem` k = (y+1,x-1)
                                                           | bool == True && (Vazio, (y,x-1)) `elem` k && (Vazio, (y+1,x-1)) `elem` k && (Bloco, (y+1,x)) `elem` k && (Vazio, (y+1,x-2)) `elem` k && (Vazio, (y,x-2)) `elem` k = (y+1,x-1)
                                                           | bool == True && (Vazio, (y,x-1)) `elem` k && (Vazio, (y+1,x-1)) `elem` k && (Caixa, (y+1,x)) `elem` k && (Vazio, (y+1,x-2)) `elem` k && (Vazio, (y,x-2)) `elem` k = (y+1,x-1)
                                                           | bool == True && (Vazio, (y,x-1)) `elem` k && (Porta, (y+1,x-1)) `elem` k && (Bloco, (y+1,x)) `elem` k && (Vazio, (y+1,x-2)) `elem` k && (Vazio, (y,x-2)) `elem` k = (y+1,x-1)
                                                           | bool == True && (Vazio, (y,x-1)) `elem` k && (Porta, (y+1,x-1)) `elem` k && (Caixa, (y+1,x)) `elem` k && (Vazio, (y+1,x-2)) `elem` k && (Vazio, (y,x-2)) `elem` k = (y+1,x-1)
                                                           | otherwise = (y,x)                                                            

-- | cordAndarOste tem a mesma utilidade da cordTreparOste, mas em vez de Trepar é Andar.
cordAndarOste :: [(Peca, Coordenadas)] -> Jogador -> Coordenadas
cordAndarOste k  (Jogador (y,x) direcao bool)              | bool == False && (Vazio, (y-1,x)) `elem` k && (Bloco, (y-1,x+1)) `elem` k = (y-1,x)
                                                           | bool == False && (Porta, (y-1,x)) `elem` k && (Bloco, (y-1,x+1)) `elem` k = (y-1,x)
                                                           | bool == False && (Vazio, (y-1,x)) `elem` k && (Caixa, (y-1,x+1)) `elem` k = (y-1,x)  
                                                           | bool == False && (Porta, (y-1,x)) `elem` k && (Caixa, (y-1,x+1)) `elem` k = (y-1,x)
                                                           | bool == False && (Vazio, (y-1,x)) `elem` k && (Vazio, (y-1,x+1)) `elem` k = pcd
                                                           | bool == False && (Vazio, (y-1,x)) `elem` k && (Porta, (y-1,x-1)) `elem` k = (y-1,x-1)
                                                           | bool == True  && (Vazio, (y-1,x)) `elem` k && (Vazio, (y-1,x-1)) `elem` k && (Vazio, (y-1,x-1)) `elem` k = pcd
                                                           | bool == True  && (Vazio, (y-1,x)) `elem` k && (Porta, (y-1,x-1)) `elem` k && (Vazio, (y-1,x-1)) `elem` k= (y-1,x-1)
                                                           | bool == True  && (Vazio, (y-1,x)) `elem` k && (Bloco, (y-1,x+1)) `elem` k && (Vazio, (y-1,x-1)) `elem` k = (y-1,x)
                                                           | bool == True  && (Porta, (y-1,x)) `elem` k && (Bloco, (y-1,x+1)) `elem` k && (Vazio, (y-1,x-1)) `elem` k = (y-1,x)
                                                           | bool == True  && (Vazio, (y-1,x)) `elem` k && (Caixa, (y-1,x+1)) `elem` k && (Vazio, (y-1,x-1)) `elem` k = (y-1,x)
                                                           | bool == True  && (Porta, (y-1,x)) `elem` k && (Caixa, (y-1,x+1)) `elem` k && (Vazio, (y-1,x-1)) `elem` k = (y-1,x) 
                                                           | otherwise = (y,x) 
                                  where  pcd = snd $ head $ (haChaoP k (y-1,x)) 


-- | cordAndarEste tem a mesma utilidade da cordTreparEste, mas em vez de Trepar é Andar.
cordAndarEste :: [(Peca, Coordenadas)] -> Jogador -> Coordenadas
cordAndarEste k (Jogador (y,x) direcao bool)               | bool == False && (Vazio, (y+1,x)) `elem` k && (Bloco, (y+1,x+1)) `elem` k = (y+1,x)
                                                           | bool == False && (Porta, (y+1,x)) `elem` k && (Bloco, (y+1,x+1)) `elem` k = (y+1,x)
                                                           | bool == False && (Vazio, (y+1,x)) `elem` k && (Caixa, (y+1,x+1)) `elem` k = (y+1,x)
                                                           | bool == False && (Porta, (y+1,x)) `elem` k && (Caixa, (y+1,x+1)) `elem` k = (y+1,x)
                                                           | bool == False && (Vazio, (y+1,x)) `elem` k && (Vazio, (y+1, x-1)) `elem` k = pcd
                                                           | bool == False && (Vazio, (y+1,x)) `elem` k && (Porta, (y+1, x-1)) `elem` k = (y+1,x-1)
                                                           | bool == True && (Vazio, (y+1,x)) `elem` k && (Vazio, (y+1, x+1)) `elem` k && (Vazio, (y+1,x-1)) `elem` k = pcd
                                                           | bool == True && (Vazio, (y+1,x)) `elem` k && (Porta, (y+1, x-1)) `elem` k && (Vazio, (y+1,x-1)) `elem` k = (y+1,x-1)
                                                           | bool == True  && (Vazio, (y+1,x)) `elem` k && (Bloco, (y+1,x+1)) `elem` k && (Vazio, (y+1,x-1)) `elem` k = (y+1,x)
                                                           | bool == True  && (Porta, (y+1,x)) `elem` k && (Bloco, (y+1,x+1)) `elem` k && (Vazio, (y+1,x-1)) `elem` k = (y+1,x)
                                                           | bool == True  && (Vazio, (y+1,x)) `elem` k && (Caixa, (y+1,x+1)) `elem` k && (Vazio, (y+1,x-1)) `elem` k = (y+1,x)
                                                           | bool == True  && (Porta, (y+1,x)) `elem` k && (Caixa, (y+1,x+1)) `elem` k && (Vazio, (y+1,x-1)) `elem` k = (y+1,x) 
                                                           | otherwise = (x,y) 
                                where  pcd = snd $ head $ (haChaoP k (y+1,x))  

-- | Função que define o bloco onde o jogador vai ficar em cima depois de cair.

haChaoP :: [(Peca, Coordenadas)] -> Coordenadas -> [(Peca, Coordenadas)] 
haChaoP [] (coluna, linha0) = []
haChaoP k (coluna, linha0) | linha0 > maxpecaY k = []
                           | (Bloco, (coluna, linha0)) `elem` k = [(Bloco, (coluna, linha0))]
                           | (Caixa, (coluna, linha0)) `elem` k = [(Caixa, (coluna, linha0))]
                           | (Porta, (coluna, linha0)) `elem` k = [(Porta, (coluna, linha0))]
                           | otherwise = haChaoP k (coluna, linha0 + 1)

{- | Esta função é importante e necessaria para defenir a função main e também utilizaremos para fazer o score do jogo-}

time :: Float -> World ->  World
time _ s = s

{- | Esta função como dito em cima é de extrema importância porque recebe uma imagem BMP do ficherio src que é um IO picture, porque temos que dar import,
e a transforma numa picture aplicável às funções que utilizam picture ou texture, esta ideia foi tida pois tinhamos duas hipótses ou faziamos tudo para IO
picture ou arranjavamosuma função que o fizesse o que loadImages faz, que é IO picture -> picture e faz isto através do return 
-}

loadImages :: IO Imagens
loadImages = do
  lvl1      <- loadBMP "lvl1.bmp"
  lvl2      <- loadBMP "lvl2.bmp"
  lvl3      <- loadBMP "lvl3.bmp"
  lvl4      <- loadBMP "lvl4.bmp"
  lvl5      <- loadBMP "lvl5.bmp"
  help      <- loadBMP "Help.bmp"
  menuHelp  <- loadBMP "menuHelp.bmp"
  jogar     <- loadBMP "Playar.bmp"
  exit      <- loadBMP "Exitar.bmp"
  superE   <- loadBMP "superE.bmp"
  superO   <- loadBMP "superO.bmp"
  caixa     <- loadBMP "Box.bmp"
  menu1 <- loadBMP "voltarmenuV.bmp"
  menu2 <- loadBMP "vmenuV.bmp"
  menu3 <- loadBMP "proximonivelV.bmp"
  return (Imagens lvl1 lvl2 lvl3 lvl4 lvl5 help menuHelp jogar exit superE superO caixa menu1 menu2 menu3)



{- | Temos a função que torna tudo que fizemos executável através da main criando assim o JOGO, onde recebe uma janela definida logo no inicio, tal como o fr,
o draw, o event e outras funções como time e estadoGlossInicial e um fundo em que a cor e cinzento escuro pois é o que fica melhor
-}

main :: IO ()
main = do
  vazio     <- loadBMP "Vazio.bmp"
  bloco     <- loadBMP "bloco.bmp"
  caixa     <- loadBMP "Box.bmp"
  porta     <- loadBMP "portal.bmp"
  imagens   <- loadImages
  play window (greyN 0.1) fr (estadoGlossInicial ( Controlador Jogar) [(Bloco,bloco),(Caixa, caixa),(Porta, porta),(Vazio,vazio)] imagens) draw event time


{- | Esta função vai ser a responsável por diversas coisas funcionarem ente si, menu, contruir mapa, jogador e vai ser executavel pela main pois assim
temos a tela inicial e todas as funções da tarefa5 executáveis pelo compilador. 
-}


estadoGlossInicial :: Menu -> Texture  -> Imagens -> World
estadoGlossInicial menu texture imagens = (menu, 0, texture, imagens)


{- | Diversos mapas e Jogos 
-}

estadoInicial :: Jogo
estadoInicial = Jogo m1r (Jogador (19, 11) Este False)


---
m1r :: Mapa
m1r =
  [       [Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Bloco, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Bloco, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Bloco ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Porta ,Vazio, Bloco, Caixa, Vazio, Caixa, Vazio, Caixa, Vazio, Vazio ,Bloco ,Vazio, Caixa, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco ,Bloco ,Bloco, Bloco, Bloco, Bloco]
        ]

jogo2:: Jogo
jogo2 = Jogo m2r (Jogador (1,2) Este True)

m2r :: Mapa
m2r = [ [Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Bloco, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Caixa ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Bloco, Bloco ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Porta, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Bloco, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Bloco, Vazio ,Bloco, Vazio, Vazio, Bloco, Vazio, Vazio, Vazio, Bloco, Bloco ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Bloco, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Bloco, Vazio ,Bloco, Vazio, Bloco, Bloco, Vazio, Caixa, Vazio, Bloco, Vazio ,Vazio ,Vazio, Vazio, Bloco, Bloco, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Caixa, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Caixa ,Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Caixa, Caixa, Bloco, Caixa ,Vazio ,Vazio, Bloco, Bloco, Bloco, Bloco, Vazio, Vazio, Vazio, Vazio, Caixa, Caixa, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco ,Bloco ,Bloco, Bloco, Bloco, Bloco]
        ]
--- 
jogo3 :: Jogo 
jogo3 = Jogo m7 (Jogador (21,9) Este False)

m7 :: Mapa
m7 = [    [Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Bloco, Bloco ,Bloco ,Bloco, Bloco ,Bloco, Bloco, Bloco, Vazio, Vazio, Vazio, Bloco, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Bloco, Bloco ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Bloco ,Vazio ,Vazio, Vazio ,Vazio, Caixa, Caixa, Caixa, Vazio, Vazio, Bloco, Bloco, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Bloco, Vazio, Bloco ,Caixa ,Vazio, Vazio ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Bloco ,Bloco ,Bloco, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Bloco ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Bloco, Bloco, Vazio ,Vazio ,Vazio, Bloco ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Bloco, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Caixa, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Bloco ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Bloco, Vazio, Caixa, Vazio, Caixa, Vazio, Caixa, Caixa, Bloco]
        , [Bloco, Vazio, Bloco, Vazio ,Vazio ,Vazio, Bloco ,Caixa, Caixa, Caixa, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Bloco, Bloco, Bloco, Bloco, Bloco, Vazio, Bloco, Bloco, Bloco]
        , [Bloco, Porta, Bloco, Vazio ,Caixa ,Vazio, Bloco ,Caixa, Caixa, Caixa, Caixa, Caixa, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Bloco, Bloco, Bloco, Bloco, Bloco, Vazio, Bloco, Bloco, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco ,Bloco ,Bloco, Bloco, Bloco, Bloco]
        ]

jogo4 :: Jogo
jogo4 = Jogo m9 (Jogador (2,11) Este False)

m9 :: Mapa
m9 = [    [Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Bloco, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Porta, Vazio, Bloco, Vazio, Vazio, Caixa, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Caixa, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Caixa, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Caixa, Caixa, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio ,Vazio ,Caixa, Vazio ,Vazio, Vazio, Bloco, Bloco, Bloco, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Caixa, Bloco]
        , [Bloco, Vazio, Vazio ,Bloco ,Bloco, Bloco ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Caixa, Caixa, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Caixa, Vazio, Vazio, Caixa, Vazio ,Vazio ,Caixa, Caixa, Caixa, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco]
        ]

jogo5 :: Jogo
jogo5 = Jogo m10 (Jogador (10,10) Oeste False)

m10 :: Mapa
m10 = [   [Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Porta, Vazio, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Bloco, Bloco, Vazio ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Vazio ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Caixa, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Bloco ,Vazio, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Vazio, Vazio, Vazio, Caixa, Caixa, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Bloco ,Bloco, Vazio ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio ,Vazio ,Vazio, Bloco, Caixa, Vazio, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Bloco ,Bloco, Bloco ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco, Vazio ,Vazio ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Bloco ,Bloco, Bloco ,Vazio, Vazio, Vazio, Vazio, Vazio, Vazio, Bloco, Bloco, Vazio ,Vazio ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Bloco ,Bloco, Bloco ,Vazio, Vazio, Caixa, Caixa, Vazio, Bloco, Bloco, Bloco, Vazio ,Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco]
        , [Bloco, Bloco, Bloco, Bloco ,Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco, Bloco ,Bloco ,Bloco, Bloco, Bloco, Bloco]
        ]
