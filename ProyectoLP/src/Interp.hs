module Interp where

import Lexer
import Desugar
import Parser

data Value =  NumV Double
           | BooleanV Bool
           | ExprV ASA Env
           | ClosureV String ASA Env
           | CharV Char 
           | NullV
           | StringV String
           | ConsV Value Value
           
type Env = [(String,Value)]

num :: Value -> Double
num (NumV n) = n
num _ = error "¡Error! Se esperaba un número"

bool :: Value -> Bool
bool (BooleanV b) = b
bool _ = error "¡Error! Se esperaba un valor de verdad"

instance Show Value where
  show (NumV n)= show n 
  show (BooleanV True) = "#t"
  show (BooleanV False) = "#f"
  show (ClosureV s asa e) = "#procedure"
  show (CharV c) = "#|" ++ [c]
  show (NullV) = "()"
  show (StringV s) = "\"" ++ s ++ "\"" 
  show (ConsV h t) = "(" ++ showListV (listValues (ConsV h t)) ++")"

listValues :: Value ->[Value] 
listValues (ConsV h NullV) = [h]
listValues (ConsV h t) = [h] ++ listValues t

showListV :: [Value] -> String 
showListV [x] = show x
showListV (x:xs) = show x ++ " " ++ showListV xs 

interp :: ASA -> Env -> Value
interp (Num n) env = NumV n
interp (Boolean b) env = BooleanV b 
interp (Id s) env =  deleteMaybe (error "Varible libre") (lookup s env)
interp (Char c) env = CharV c
interp (Null) env = NullV
interp (String xs) env = StringV xs
interp (Cons h t) env = ConsV (strict $ interp h env) (strict $ interp t env) 
interp (OpUnario "add1" expr) env = NumV (num (strict (interp expr env)) + 1) 
interp (OpUnario "sub1" expr) env = NumV (num (strict (interp expr env)) - 1) 
interp (OpUnario "sqrt" expr) env = NumV (sqrt (num (strict (interp expr env)))) 
interp (OpUnario "not" expr) env = BooleanV (not (bool (strict (interp expr env)))) 
interp (OpBinario "+" i d) env = NumV ((num (strict i')) + (num (strict d')))
  where
    i' = (interp i env)
    d' = (interp d env)
interp (OpBinario "-" i d) env = NumV ((num (strict i')) - (num (strict d')))
  where
    i' = (interp i env)
    d' = (interp d env)
interp (OpBinario "*" i d) env =NumV ((num (strict i')) * (num (strict d')))
  where
    i' = (interp i env)
    d' = (interp d env)
interp (OpBinario "/" i d) env = NumV ((num (strict i')) / (num (strict d')))
  where
    i' = (interp i env)
    d' = (interp d env)
interp (OpBinario "expt" i d) env = NumV ((num (strict i')) ** (num (strict d')))
  where
    i' = (interp i env)
    d' = (interp d env)
interp (OpBinario "<" i d) env = BooleanV ((num (strict i')) < (num (strict d')))
  where
    i' = (interp i env)
    d' = (interp d env)
interp (OpBinario ">" i d) env =  BooleanV ((num (strict i')) > (num (strict d')))
  where
    i' = (interp i env)
    d' = (interp d env)
interp (OpBinario "=" i d) env =  BooleanV ((num (strict i')) == (num (strict d')))
  where
    i' = (interp i env)
    d' = (interp d env)
interp (OpBinario "or" i d) env =  BooleanV ((bool (strict i')) || (bool (strict d')))
  where
    i' = (interp i env)
    d' = (interp d env)
interp (OpBinario "and" i d) env =   BooleanV ((bool (strict i')) && (bool (strict d')))
  where
    i' = (interp i env)
    d' = (interp d env)
interp (Fun p c) env = ClosureV p c env
interp (AppFun f a) env = interp (cuerpoClosure exprFun) (sustitucion: ambienteClosure exprFun)
  where 
    f' = interp f env
    exprFun = strict f'
    sustitucion = (paramClosure exprFun, ExprV a env) 
interp (If c t e) env = case bool(strict (interp c env)) of 
    True -> interp t env 
    False -> interp e env
interp (Length l) env = NumV (lengthList l 0)   
interp (Head l) env = case l of
   (Cons a b) -> interp a env
   (Null) -> error "¡Error! Lista vacía"
interp (Tail l) env = case l of
  (Cons a b) -> interp b env
  (Null) -> error "¡Error! Lista vacía"   
interp (ListAppend (x:xs)) env = interp (append x xs) env
interp (Reverse l) env = interp (reverseList l Null ) env
interp (StrAppend s) env = StringV (strApp s []) 
interp (List2Str l) env = StringV (listToStr l [])
interp (Filter f l) env = interpFilter f l env
interp (StringRef (String c) n) env = CharV $ charAt c  (num(interp n env))

strict :: Value -> Value
strict (NumV n) = NumV n
strict (BooleanV b) = BooleanV b
strict (ExprV a e) = strict (interp a e)
strict (ClosureV p c e) = ClosureV p c e
strict (CharV c) = CharV c 
strict (NullV) = NullV 
strict (StringV s) = StringV s    
strict (ConsV h t) = ConsV h t

cuerpoClosure :: Value -> ASA
cuerpoClosure (ClosureV _ c _) = c

ambienteClosure :: Value -> Env
ambienteClosure (ClosureV _ _ e) = e

paramClosure :: Value -> String
paramClosure (ClosureV p _ _) = p

deleteMaybe :: a -> Maybe a -> a
deleteMaybe d Nothing = d
deleteMaybe _ (Just x) = x 

interpFilter :: ASA -> ASA -> Env -> Value
interpFilter f Null env = NullV
interpFilter f (Cons a Null) env = case bool $ strict (interp (AppFun f a) env) of
  True -> ConsV (interp a env) NullV
  False -> NullV
interpFilter f (Cons a b) env = case bool $ strict(interp (AppFun f a) env) of
  True -> ConsV (interp a env) (interpFilter f b env)
  False -> (interpFilter f b env)

charAt :: String -> Double -> Char 
charAt _ n | n < 0 = error "El número no puede ser negativo"
charAt [] n = error "El número es mayor al tamaño de la cadena"
charAt l 0 =  head l 
charAt (x:xs) n = charAt xs (n-1) 

lengthList :: ASA -> Double -> Double
lengthList Null acc = acc 
lengthList (Cons h t) acc = case h of
  (Cons (Cons h2 t2) t3) -> lengthList t3 (acc + 1) 
  _ -> lengthList t (acc + 1) 

append :: ASA -> [ASA] ->ASA --Solo deberia recibir listas 
append asa [] = asa 
append (Cons h Null) (x:xs) = Cons h (append x xs)
append (Cons h x) xs = Cons h (append x xs) 
append Null (x:xs) = append x xs 

reverseList :: ASA -> ASA -> ASA 
reverseList Null acc = acc 
reverseList (Cons a b) acc = reverseList b (Cons a acc)
reverseList _ acc = error "Se esperaba una lista"

strApp :: [ASA] -> String -> String 
strApp [x] acc = case x of 
  (String s) -> acc ++ s
  _ -> error "Se esperaba una cadena"
strApp (x:xs) acc = case x of
  (String s) -> strApp xs (acc ++ s)
  _ -> error "Se esperaba una cadena"

listToStr :: ASA -> String -> String
listToStr Null acc = acc 
listToStr (Cons (Char a) Null) acc =  acc ++ [a]
listToStr (Cons (Char a) b) acc = listToStr b (acc++[a]) 
listToStr _ acc = error "La lista debe contener unicamente caracteres"

