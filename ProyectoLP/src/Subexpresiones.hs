module Subexpresiones where

import Data.List
import Lexer
import Parser

-- subexpresiones $ parser $ lexer "expr"
subexpresiones :: SASA -> [(Int,SASA)]
subexpresiones e = subexpresiones' e 0 []

--subexpresiones' (parser $ lexer "expr") 0 []
subexpresiones' :: SASA -> Int -> [(Int,SASA)] -> [(Int,SASA)]
subexpresiones' (NumS num) n l = l ++ [(n+1,(NumS num))] 
subexpresiones' (BooleanS b) n l = l ++ [(n+1,(BooleanS b))] 
subexpresiones' (IdS i) n l = l ++ [(n+1,(IdS i))] 
subexpresiones' (CharS c) n l = l ++ [(n+1,(CharS c))]
subexpresiones' (StringS s) n l =  subexpCadena s (n+1) (l ++ [(n+1,(StringS s))] )
subexpresiones' (NullS) n l = l ++ [(n+1, (NullS))]
subexpresiones' (Op1S o e) n l =  subexpresiones' e (n+1) (l ++ [(n+1,(Op1S o e))]) 
subexpresiones' (Op2S o xs) n l =  subexprList xs (n+1) (l ++ [(n+1,(Op2S o xs))]) 
subexpresiones' (FunS xs c) n l = subexpresiones' c n' ((l ++ [(n+1,(FunS xs c))]) ++ ids)
        where
         (n',i) = last ids 
         ids = subexprIDs xs (n+1) []  
subexpresiones' (AppFunS f xs) n l = subexprList xs n' ((l ++ [(n+1, (AppFunS f xs))]) ++ l2 )
        where 
         (n',i) = last l2
         l2 = subexpresiones' f (n+1) []       
subexpresiones' (LetS lets xs c) n l = subexpresiones' c n' ((l ++ [(n+1,(LetS lets xs c))]) ++ l2 ) 
        where 
          (n',i) = last l2
          l2 = subexprArgs xs (n+1) []       
subexpresiones' (IfS c t e) n l = ((l ++ [(n+1, (IfS c t e))]) ++ l2 )++ l3 ++ l4 
        where 
         l4 = subexpresiones' e n2 []   
         (n2, i2) = last l3    
         l3 = subexpresiones' t n1 []      
         (n1,i) = last l2 
         l2 = subexpresiones' c (n+1) []      
subexpresiones' (StrAppendS xs) n l =  subexprList xs (n+1) (l ++ [(n+1,(StrAppendS xs))])
subexpresiones' (StringRefS c m) n l = (l ++ [(n+1,(StringRefS c m))]) ++ l2 ++ l3 
        where 
        l3 = subexpresiones' m n' []
        (n',i) = last l2
        l2 = subexpresiones' c (n+1) [] 
subexpresiones' (ListS xs) n l =  subexprList xs (n+1) (l ++ [(n+1,(ListS xs))])
subexpresiones' (ConsS a b) n l = (l ++ [(n+1,(ConsS a b))] ++ l2 ++ l3) 
         where
         l3 = subexpresiones' b n' [] 
         (n',i) = last l2
         l2 = subexpresiones' a (n+1) []   
subexpresiones' (LengthS lst) n l =  subexpresiones' lst (n+1) (l ++ [(n+1,(LengthS lst))])
subexpresiones' (HeadS h) n l =  subexpresiones' h (n+1) (l ++ [(n+1,(HeadS h))])
subexpresiones' (TailS t) n l =  subexpresiones' t (n+1) (l ++ [(n+1,(TailS t))])
subexpresiones' (ListAppendS xs) n l =  subexprList xs (n+1) (l ++ [(n+1,(ListAppendS xs))])
subexpresiones' (ReverseS lst) n l =  subexpresiones' lst (n+1) (l ++ [(n+1,(ReverseS lst))])
subexpresiones' (List2StrS lst) n l = subexpresiones' lst (n+1) (l ++ [(n+1,(List2StrS lst))])
subexpresiones' (MapS f lst) n l = ((l ++ [(n+1, (MapS f lst))]) ++ l2 )++ l3
        where 
          l3 = subexpresiones' lst n' []      
          (n',i) = last l2      
          l2 = subexpresiones' f (n+1) []      
subexpresiones' (FilterS f lst) n l = ((l ++ [(n+1, (FilterS f lst))]) ++ l2 )++ l3
         where 
          l3 = subexpresiones' lst n' []      
          (n',i) = last l2      
          l2 = subexpresiones' f (n+1) []  
subexpresiones' (CondS xs e) n l = subexpresiones' e n' (l ++ [(n+1,(CondS xs e))] ++ l2)
          where 
          (n',i) = last l2      
          l2 = subexprCond xs (n+1) []

subexprList ::[SASA] -> Int -> [(Int,SASA)] -> [(Int,SASA)]
subexprList [] _ acc = acc
subexprList (x:xs) n l = subexprList xs n' (l ++ l2)   
        where 
         (n',e) = last l2 
         l2 = subexpresiones' x n []

subexprIDs :: [String] -> Int -> [(Int,SASA)] -> [(Int,SASA)]
subexprIDs [] _ acc = acc 
subexprIDs [x] n acc = acc ++ [(n+1, IdS x)] 
subexprIDs (x:xs) n l = subexprIDs xs (n+1) (l ++ [(n+1, IdS x)])        
          

subexpCadena :: [Char] -> Int -> [(Int,SASA)] -> [(Int,SASA)]
subexpCadena [] _ acc = acc 
subexpCadena (x:xs) n l = subexpCadena xs (n+1) (l ++ [(n+1,(CharS x))])

subexprArgs :: [(String,SASA)] -> Int -> [(Int,SASA)] -> [(Int,SASA)]
subexprArgs [] _ acc = acc
subexprArgs ((i,v):xs) n l = subexprArgs xs n' ((l ++ [(n+1,(IdS i))]) ++ l2) 
        where
         (n',i') = last l2         
         l2 = subexpresiones' v (n+1) []

subexprCond :: [(SASA,SASA)]  -> Int -> [(Int,SASA)]  -> [(Int,SASA)]
subexprCond [] n acc = acc
subexprCond ((c,e):xs) n acc = subexprCond xs n'' (acc ++ l1 ++ l2)
        where
        (n'',i') = last l2        
        l2 = subexpresiones' e n' []
        (n',i) = last l1        
        l1 = subexpresiones'  c n []
