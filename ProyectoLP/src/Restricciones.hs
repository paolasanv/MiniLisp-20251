module Restricciones where

import Data.List
import Lexer
import Parser
import Subexpresiones

data Tipo = TipoDe Int 
         | TNum
         | TBool
         | TChar
         | TString
         | TList 
         | TFun Tipo Tipo 

instance Show Tipo where
    show TNum = "type number"
    show TBool = "type bool"
    show TChar = "type char"
    show TString = "type string"
    show TList = "type list"
    show (TFun t1 t2) = show t1 ++ " -> " ++ show t2 
    show (TipoDe n) = case n of
        -1 -> "a"
        0 -> "b"
        _ -> "type " ++ show n

restricciones ::  [(Int,SASA)] -> [(Tipo,Tipo)]
restricciones subexpr = restricciones' subexpr []

restricciones' :: [(Int,SASA)] -> [(Tipo,Tipo)] -> [(Tipo,Tipo)]
restricciones' [] acc = acc
restricciones' ((n,IdS i):xs) l = restricciones' xs l
restricciones' ((n,(NumS m)):xs) l = restricciones' xs (l ++ [(TipoDe n, TNum)])
restricciones' ((n,(BooleanS b)):xs) l = restricciones' xs (l ++[(TipoDe n, TBool)])
restricciones' ((n,(CharS c)):xs) l = restricciones' xs (l ++[(TipoDe n, TChar)]) 
restricciones' ((n,(StringS s)):xs) l = restricciones' xs (l ++[(TipoDe n, TString)]) 
restricciones' ((n,(NullS)):xs) l = restricciones' xs (l ++[(TipoDe n, TList)])
restricciones' ((n,(Op1S o e)):xs) l 
    | o == "not" = restricciones' xs (l ++[(TipoDe n, TBool)] ++ [(TipoDe (n+1),TBool)]) 
    |otherwise = restricciones' xs (l ++[(TipoDe n, TNum)]++ [(TipoDe (n+1),TNum)])
restricciones' ((n,(Op2S o ys)):xs) l = case o of
    "or" ->  restricciones' xs (l ++[(TipoDe n, TBool)] ++ l2) -- ys debe ser bool
        where
            l2 = restriArgs ys xs TBool
    "and" ->  restricciones' xs (l ++[(TipoDe n, TBool)] ++ l2) -- ys debe ser bool
        where
            l2 = restriArgs ys xs TBool
    "<" ->  restricciones' xs (l ++[(TipoDe n, TBool)] ++l2) -- ys debe ser Num
        where
            l2 = restriArgs ys xs TNum
    ">" ->  restricciones' xs (l ++[(TipoDe n, TBool)] ++ l2) -- ys debe ser Num
        where
            l2 = restriArgs ys xs TNum
    "=" ->  restricciones' xs (l ++[(TipoDe n, TBool)] ++l2) -- ys debe ser Num
        where
            l2 = restriArgs ys xs TNum
    _ ->  restricciones' xs (l ++[(TipoDe n, TNum)] ++l2) -- ys debe ser Num
        where
            l2 = restriArgs ys xs TNum
restricciones' ((n,(AppFunS f ys)):xs) l = restricciones' xs (l ++ [(TipoDe tipoF, restriApp ys xs (TipoDe n))]) --[[f]] = [[ys]]->[[f ys]]
        where
            tipoF = lookup' f xs
restricciones' ((n,(IfS c t e)):xs) l = restricciones' xs (l ++ [(TipoDe n, TipoDe tipoT),(TipoDe n, TipoDe tipoE),(TipoDe (n+1),TBool),(TipoDe tipoT,TipoDe tipoE)])
        where
            tipoE = lookup' e xs 
            tipoT = lookup' t xs
restricciones' ((n,(StrAppendS ys)):xs) l = restricciones' xs (l ++ [(TipoDe n, TString)] ++ l2)
        where 
            l2 = restriEspecial ys xs TString []
restricciones' ((n,(StringRefS c m)):xs) l = restricciones' xs (l ++ [(TipoDe n, TChar), (TipoDe (lookup' c xs), TString), (TipoDe (lookup' m xs), TNum)])
restricciones' ((n,(ListS ys)):xs) l = restricciones' xs (l++[(TipoDe n, TList)])
restricciones' ((n,(ConsS a ys)):xs) l = restricciones' xs (l ++ [(TipoDe n, TList), (TipoDe (1 + lookup' a xs),TList)])
restricciones' ((n,(LengthS lst)):xs) l = restricciones' xs (l ++ [(TipoDe n,TNum), (TipoDe (n+1), TList)])
restricciones' ((n,(HeadS h)):xs) l = restricciones' xs (l ++ [(TipoDe n, TipoDe (n+2)),(TipoDe (lookup' h xs),TList)]) 
restricciones' ((n,(TailS t)):xs) l = restricciones' xs (l ++ [(TipoDe n, TList),(TipoDe (n+1), TList)])
restricciones' ((n,(ListAppendS ys)):xs) l = restricciones' xs (l ++ [(TipoDe n, TList)] ++ l2)
        where l2 = restriEspecial ys xs TList []
restricciones' ((n,(ReverseS lst)):xs) l = restricciones' xs (l ++ [(TipoDe n, TList),(TipoDe (n+1), TList)])
restricciones' ((n,(List2StrS lst)):xs) l = restricciones' xs (l ++ [(TipoDe n, TString), (TipoDe (n+1), TList)] ++ l2) 
        where 
            l2 = case lst of
                (ListS l) -> restriEspecial l xs TChar []
                _ -> []
restricciones' ((n,(FunS (y:ys) c)):xs) l = restricciones' xs (l++ l2 ++ l3)
        where 
            l3 = libresList (y:ys) (take (length (y:ys)) xs) (drop (length (y:ys)) xs) [] --hay que eliminar de xs las apariciones de ys
            l2 = [(TipoDe n, TFun (restriLambda ys xs (TipoDe (lookup' (IdS y) xs))) (TipoDe (lookup' c xs)))] --[[y:ys]] -> [[c]]
restricciones' ((n,(LetS "let" ys c)):xs) l = restricciones' xs (l ++ [(TipoDe n, TipoDe (lookup' c xs))] ++ l2 ++l3)
        where 
            l3 = libresList (map fst ys) ids (drop (m+1) xs) []
            ids = filter' (take m xs)  m []
            m = 2 * length ys
            l2 = restriLetId ys xs []
restricciones' ((n,(LetS "let*" ys c)):xs) l = restricciones' xs (l ++ [(TipoDe n, TipoDe (lookup' c xs))] ++ l2 ++ l3 ++ l4)
        where 
            l4 = libresList (map fst ys) ids (drop (m+1) xs) [] --vars del cuerpo
            l3 = libresList (map fst ys) ids (take m (tail xs)) [] --vars dentro de otras vars
            ids = filter' (take m xs)  m [] --tiene el numero de subexpr de las ids
            m = 2 * length ys
            l2 = restriLetId ys xs [] --identificadores (i,v) [i] = [v]
restricciones' ((n,(LetS "letrec" ys c)):xs) l = restricciones' xs (l ++ [(TipoDe n, TipoDe (lookup' c xs))] ++ l2 ++l3)
        where 
            l3 = libresList (map fst ys) ids (drop (m+1) xs) []
            ids = filter' (take m xs)  m []
            m = 2 * length ys
            l2 = restriLetId ys xs []
restricciones' ((n,(FilterS f lst)):xs) l = restricciones' xs (l ++ [(TipoDe n, TList), (TipoDe (n+1), TFun (TipoDe 0) TBool),(TipoDe (lookup' lst xs), TList)])
restricciones' ((n,(MapS f lst)):xs) l = restricciones' xs (l ++ [(TipoDe n, TList),(TipoDe (n+1), TFun (TipoDe (-1)) (TipoDe 0)), (TipoDe (lookup' lst xs), TList)])
restricciones' ((n,(CondS ys e)):xs) l = restricciones' xs (l ++ l6 ++ [(TipoDe n, TipoDe (lookup' e xs))] ++ l3 ++ l5 ++ [(TipoDe (lookup' e xs), TipoDe (lookup' h xs))])
        where 
            l6 = restriCond n l4 xs [] --tipo de cond = tipo de cada then
            l5 = restriEspecial l4 (tail xs) (TipoDe (lookup' h xs)) [] --todos los then son del mismo tipo
            h =  head l4
            l4 = map snd ys -- todos los then
            l3 = restriEspecial l2 xs TBool [] --todas las condiciones son bool
            l2 = map fst ys -- todas las condiciones

restriCond :: Int -> [SASA] -> [(Int,SASA)] -> [(Tipo,Tipo)] -> [(Tipo,Tipo)]
restriCond _ [] _ acc = acc 
restriCond n (x:xs) ys acc = restriCond n xs ys (acc ++ [(TipoDe (lookup' x ys),TipoDe n)])

lookup' :: SASA -> [(Int,SASA)] -> Int
lookup' i [] = -1
lookup' i ((j, v) : xs)
  | i == v = j
  | otherwise = lookup' i xs

filter' :: [(Int,SASA)] -> Int -> [(Int,SASA)] -> [(Int,SASA)] --se queda con las tuplas (n,IdS i)
filter' []  _ acc = acc
filter' ((m,x):xs) n acc = case x of 
    (IdS i) -> filter' xs (n-1) (acc ++ [(m,x)])
    _ -> filter' xs (n-1) acc

libresList :: [String] -> [(Int,SASA)] -> [(Int,SASA)] -> [(Tipo,Tipo)] -> [(Tipo,Tipo)]
libresList [] _ _ acc = acc -- xs es lista de id, zs contiene la enumeracion de las id, ys contiene las subexpr del cuerpo
libresList (x:xs) ((i,j):zs) ys acc = libresList xs zs ys (acc ++ [(TipoDe i, TipoDe m) | m <- l])
    where
       l = libres x ys [] --tail ys 

libres :: String  -> [(Int, SASA)] -> [Int] -> [Int] 
libres _ [] acc = acc 
libres i ((n,a):ys) acc =  case a of   
    (IdS s) -> if (i == s) then libres i ys (acc ++ [n])
                else libres i ys acc
    (LetS "let" ((x,v):xs) c) -> if (i == x) then []-- si son iguales ya no se sustituye en el cuerpo
                else libres i ys acc --pude "sustituir"
    (LetS "let*" ((x,v):xs) c) -> if (i==x) then libres i (subexpresiones' v (n+1) []) acc --sustituye en el value del id
                else libres i ys acc --sustituye en el cuerpo	
    (LetS "letrec" ((x,v):xs) c) -> if (i == x) then []
                else libres i ys acc
    _ -> libres i ys acc  

restriLetId :: [(String, SASA)] -> [(Int,SASA)] -> [(Tipo,Tipo)] -> [(Tipo,Tipo)]
restriLetId [] _ acc = acc
restriLetId (x:xs) ((n,a):(m,b):ys) acc = restriLetId xs ys (acc ++ [(TipoDe n, TipoDe m)]) 

restriArgs :: [SASA] -> [(Int,SASA)] -> Tipo -> [(Tipo,Tipo)]
restriArgs [] _  t = []
restriArgs (x:xs) ((n,v):ys)  t = [(TipoDe n, t)] ++ restriArgs xs ys t

-- Para cada id, se tiene que tipo de (lambda (x y z) c) es [[lambda]] = [[x]] -> [[y]] -> [[z]] -> [[c]]
restriLambda :: [String] -> [(Int,SASA)]-> Tipo -> Tipo 
restriLambda [] _ acc = acc
restriLambda (x:xs) ys acc = restriLambda xs ys (TFun acc (TipoDe (lookup' (IdS x) ys)))

restriApp :: [SASA] -> [(Int,SASA)] -> Tipo -> Tipo
restriApp [] _ acc = acc
restriApp (x:xs) ys acc = restriApp xs ys (TFun acc (TipoDe (lookup' x ys)))

restriEspecial :: [SASA] -> [(Int,SASA)] -> Tipo -> [(Tipo,Tipo)] -> [(Tipo,Tipo)]
restriEspecial [x] ys t acc = acc ++ [(TipoDe (lookup' x ys), t)]
restriEspecial (x:xs) ys t acc = restriEspecial xs ys t (acc ++ [(TipoDe (lookup' x ys), t)])
