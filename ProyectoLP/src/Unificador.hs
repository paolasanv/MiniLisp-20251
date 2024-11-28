module Unificador where

import Data.Maybe
import Lexer
import Parser
import Subexpresiones
import Restricciones

type Sustitucion = (Int,Tipo)

unificar :: [(Tipo,Tipo)] -> Tipo
unificar restricciones = case (unificar' restricciones [] n) of
    Left ex -> error ex
    Right t -> t 
  where (TipoDe n) = fst $ head restricciones

unificar' :: [(Tipo, Tipo)] ->[Sustitucion] -> Int -> Either String Tipo
unificar' [] ys n = case (lookup n ys) of
    Nothing -> Left "Expresión no definida"
    Just t ->  Right t
unificar' ((TNum, TNum):xs) ys n = unificar' xs ys n 
unificar' ((TBool, TBool):xs) ys n = unificar' xs ys n
unificar' ((TChar, TChar):xs) ys n = unificar' xs ys n
unificar' ((TString, TString):xs) ys n= unificar' xs ys n
unificar' ((TList, TList):xs) ys n = unificar' xs ys n
unificar' ((TipoDe x, TipoDe y):xs) ys n | (x==y) = unificar' xs ys n
unificar' ((TipoDe x,t):xs) ys n = unificar' l ((x,t):s) n
        where 
            s = sustituirSust (x,t) ys 
            l = sustituirPila (x,t) xs 
unificar' ((t,TipoDe y):xs) ys n = unificar' l ((y,t):s) n 
        where 
            s = sustituirSust (y,t) ys 
            l = sustituirPila (y,t) xs 
unificar' ((TFun x1 x2, TFun y1 y2):xs) ys n 
    | (tamConstructor (TFun x1 x2) 0) == (tamConstructor (TFun y1 y2) 0) = unificar' ((añadirConstructor (TFun x1 x2) (TFun y1 y2)) ++ xs) ys n
unificar' ((x,y):xs) _ _ = Left "Error de tipos" 

aplicarSust :: Tipo -> Int -> Tipo -> Tipo
aplicarSust TNum _ _= TNum 
aplicarSust TBool _ _= TBool
aplicarSust TChar _ _ = TChar
aplicarSust TString _ _ = TString
aplicarSust TList _ _ = TList 
aplicarSust (TipoDe n) x t
    | n == x = t
    | otherwise = TipoDe n
aplicarSust (TFun t1 t2) x t = TFun (aplicarSust t1 x t) (aplicarSust t2 x t) 

sustituirPila :: Sustitucion -> [(Tipo,Tipo)] -> [(Tipo,Tipo)] 
sustituirPila s [] = []
sustituirPila (n,t) ((t1,t2):xs) = (aplicarSust t1 n t,aplicarSust t2 n t):sustituirPila (n,t) xs 

sustituirSust :: Sustitucion -> [Sustitucion] -> [Sustitucion]
sustituirSust s [] = []
sustituirSust (n,t) ((m,t'):xs) = (m,aplicarSust t' n t):sustituirSust (n,t) xs 

tamConstructor :: Tipo -> Int -> Int 
tamConstructor TNum acc = 1 + acc 
tamConstructor TBool acc = 1 + acc 
tamConstructor TChar acc = 1 + acc 
tamConstructor TString acc = 1 + acc 
tamConstructor TList acc = 1 + acc 
tamConstructor (TipoDe n) acc = 1 + acc
tamConstructor (TFun t1 t2) acc = tamConstructor t2 (acc + tamt2)
      where tamt2 = tamConstructor t1 0

añadirConstructor :: Tipo -> Tipo -> [(Tipo,Tipo)]
añadirConstructor TNum i = [(TNum,i)]
añadirConstructor TBool i = [(TBool, i)]
añadirConstructor TChar i = [(TChar, i)]
añadirConstructor TString i = [(TString, i)]
añadirConstructor TList i = [(TList, i)]
añadirConstructor (TipoDe n) i = [(TipoDe n, i)]
añadirConstructor (TFun x1 x2) (TFun y1 y2) = añadirConstructor x1 y1 ++ añadirConstructor x2 y2
