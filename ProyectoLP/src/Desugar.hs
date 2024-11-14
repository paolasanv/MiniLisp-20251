module Desugar where

import Parser

data ASA = Num Double
        | Boolean Bool
        | Id String
        | Char Char 
        | Null
        | OpUnario String ASA
        | OpBinario String ASA ASA
        | Fun String ASA
        | AppFun ASA ASA
        | If ASA ASA ASA
        | String String
        | Cons ASA ASA
        | Filter ASA ASA

instance Show ASA where
  show (Num x) = show x
  show (Boolean True) = "#t"
  show (Boolean False) = "#f" 
  show (Id s) = s
  show (Char e) = "#|" ++ [e]
  show (Null) = "null"
  show (OpUnario "add1" asa) = "(add1 " ++ show asa ++ ")" 
  show (OpUnario "sub1" asa) = "(sub1 " ++ show asa ++ ")" 
  show (OpUnario "sqrt" asa) = "(sqrt " ++ show asa ++ ")" 
  show (OpUnario "not" asa) = "(not " ++ show asa ++ ")" 
  show (OpBinario "+" asa1 asa2) = "(+ " ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (OpBinario "-" asa1 asa2) = "(- " ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (OpBinario "*" asa1 asa2) = "(* " ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (OpBinario "/" asa1 asa2) = "(/ " ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (OpBinario "expt" asa1 asa2) = "(expt " ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (OpBinario "<" asa1 asa2) = "(< " ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (OpBinario ">" asa1 asa2) = "(> " ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (OpBinario "=" asa1 asa2) = "(= " ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (OpBinario "or" asa1 asa2) = "(or " ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (OpBinario "and" asa1 asa2) = "(and " ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (Fun i asa) = "(lambda (" ++ i  ++ ") " ++ show asa ++ ")" 
  show (AppFun asa1 asa2) =  "(" ++ show asa1 ++ " " ++ show asa2 ++ ")" 
  show (If asa1 asa2  asa3 ) = "(if " ++ show asa1 ++ " " ++ show asa2 ++ " " ++ show asa3 ++ ")"
  show (String xs) =  "(string " ++ showS xs++ ")" 
  show (Cons asa asa2) = "(cons " ++ show asa ++ " " ++ show asa2 ++ ")"  

desugar :: SASA -> ASA
desugar (NumS x) = Num x
desugar (BooleanS b) = Boolean b
desugar (IdS s) = Id s
desugar (CharS c) = Char c 
desugar (NullS) = Null
desugar (StringS xs) = String (toString xs [])
desugar (Op1S f x) = OpUnario f (desugar x)
desugar (Op2S "=" xs) = desugarBool "=" xs
desugar (Op2S "<" xs) = desugarBool "<" xs
desugar (Op2S ">" xs) = desugarBool ">" xs
desugar (Op2S f [x]) = desugar x 
desugar (Op2S f (x:y:xs)) = desugarOpBinario f (OpBinario f (desugar x) (desugar y)) xs
desugar (LetS "let" xs c) =  desugar $ AppFunS (FunS (map fst xs) c) (map snd xs)
desugar (LetS "let*" xs c) = desugarLetStar xs c
desugar (LetS "letrec" xs c) = desugar $ desugarLetRec xs c
desugar (FunS xs c) = curryAndDesugar xs c
desugar (AppFunS f xs) = desugarAppFun f (reverse xs)
desugar (IfS c t e) = If (desugar c) (desugar t) (desugar e)
desugar (CondS xs e) = desugarCond xs e
desugar (ConsS x [y]) = Cons (desugar x) (desugar y)
desugar (ConsS x xs) = Cons (desugar x) (desugarList xs)
desugar (ListS [x]) = Cons (desugar x) (Null)
desugar (ListS (x:xs)) = Cons (desugar x) (desugarList xs)
desugar (LengthS l)  = Num (lengthList (desugar l) 0) 
desugar (HeadS h) = case (desugar h) of
   (Cons a b) -> (Cons a b)
   (Null) -> error "¡Error! Lista vacía"
desugar (TailS t) = case (desugar t) of
  (Cons a b) -> b
  (Null) -> error "¡Error! Lista vacía"
desugar (ListAppendS [x]) = case (desugar x) of 
  (Cons a b)-> (Cons a b)
  _ -> error "Se esperaba una lista"
desugar (ListAppendS (x:xs)) =  append (desugar x) xs
desugar (ReverseS l) = reverseList (desugar l) Null 
desugar (StrAppendS xs) = String (desugarStrApp xs []) 
desugar (List2StrS l) = String (listToStr (desugar l) [])
desugar (StringRefS l n) = charAt s m 
      where 
        (String s) = (desugar l) 
        (Num m) = (desugar n)
desugar (MapS f l) = mapList (desugar f) (desugar l)
desugar (FilterS f l) = Filter (desugar f) (desugar l)

mapList :: ASA -> ASA -> ASA 
mapList f Null = Null 
mapList f (Cons a Null) = (Cons (AppFun f a) Null)  
mapList f (Cons a b) = (Cons (AppFun f a) (mapList f b))  
   
charAt :: String -> Double -> ASA 
charAt _ n | n < 0 = error "El número no puede ser negativo"
charAt [] n = error "El número es mayor al tamaño de la cadena"
charAt l 0 = Char (head l) 
charAt (x:xs) n = charAt xs (n-1) 
 
desugarStrApp :: [SASA] -> String -> String 
desugarStrApp [x] acc = case x of 
  (StringS s) -> acc ++ (toString s [])
  _ -> error "Se esperaba una cadena"
desugarStrApp (x:xs) acc = case x of
  (StringS s) -> desugarStrApp xs (acc ++ (toString s []))
  _ -> error "Se esperaba una cadena"

desugarList :: [SASA] -> ASA 
desugarList [x] = Cons (desugar x) (Null)
desugarList (x:xs) = Cons (desugar x) (desugarList xs)

desugarBool :: String -> [SASA] -> ASA
desugarBool _ [x] = Boolean True
desugarBool f [x,y] = OpBinario f (desugar x) (desugar y) 
desugarBool f (x:y:xs) = OpBinario "and" (OpBinario f (desugar x) (desugar y)) (desugarBool f (y:xs))

desugarOpBinario :: String -> ASA -> [SASA] -> ASA 
desugarOpBinario f a [] = a
desugarOpBinario f a [x] = OpBinario f a (desugar x)
desugarOpBinario f a (x:xs) = desugarOpBinario f (OpBinario f a (desugar x)) xs

desugarLetStar :: [(String,SASA)] -> SASA -> ASA
desugarLetStar [(p,v)] c = AppFun (Fun p (desugar c)) (desugar v) 
desugarLetStar ((p,v):xs) c = AppFun (Fun p (desugarLetStar xs c)) (desugar v) 

curryAndDesugar :: [String] -> SASA -> ASA 
curryAndDesugar [p] c = Fun p (desugar c) 
curryAndDesugar (x:xs) c = Fun x (curryAndDesugar xs c)

desugarAppFun :: SASA -> [SASA] -> ASA 
desugarAppFun f [a] = AppFun (desugar f) (desugar a)
desugarAppFun f (x:xs) = AppFun (desugarAppFun f xs) (desugar x)

desugarCond :: [(SASA,SASA)] -> SASA -> ASA
desugarCond [(c,t)] e = If (desugar c) (desugar t) (desugar e)  
desugarCond ((c,t):xs) e = If (desugar c) (desugar t) (desugarCond xs e) 

desugarLetRec :: [(String,SASA)] -> SASA -> SASA
desugarLetRec [(p,v)] c =  LetS "let" [(p,(AppFunS (IdS "Y") [(FunS [p] v)]))] c
desugarLetRec ((p,v):xs) c = LetS "let" [(p,(AppFunS (IdS "Y") [(FunS [p] v)]))] (desugarLetRec xs c)

toString :: [Char] -> String -> String 
toString [x] acc = [x] ++ acc 
toString (x:xs) acc = toString ([x]++acc) xs 

reverseList :: ASA -> ASA -> ASA 
reverseList Null acc = acc 
reverseList (Cons a b) acc = reverseList b (Cons a acc)
reverseList _ acc = error "Se esperaba una lista"

append :: ASA -> [SASA] ->ASA --Solo deberia recibir listas 
append asa [] = asa 
append (Cons h Null) (x:xs) = Cons h (append (desugar x) xs)
append (Cons h x) xs = Cons h (append x xs) 
append Null (x:xs) = append (desugar x) xs 

lengthList :: ASA -> Double -> Double
lengthList Null acc = acc 
lengthList (Cons h t) acc = case h of
  (Cons (Cons h2 t2) t3) -> lengthList t3 (acc + 1) 
  _ -> lengthList t (acc + 1) 

listToStr :: ASA -> String -> String
listToStr (Cons (Char a) Null) acc =  acc ++ [a]
listToStr (Cons (Char a) b) acc = listToStr b (acc++[a]) 
listToStr _ acc = error "La lista debe contener unicamente caracteres"
