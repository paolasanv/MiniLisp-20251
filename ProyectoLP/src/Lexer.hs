module Lexer where

import Data.Char

data Token = TokenNum Double
          | TokenBool Bool
          | TokenId String
          | TokenChar Char
          | TokenSuma
          | TokenResta
          | TokenMultiplicacion
          | TokenDivision
          | TokenSumaUno
          | TokenRestaUno
          | TokenRaiz
          | TokenExpt
          | TokenMenorQue
          | TokenMayorQue
          | TokenIgual
          | TokenNot
          | TokenOr
          | TokenAnd
          | TokenPA
          | TokenPC
          | TokenLet
          | TokenLetStar
          | TokenCA 
          | TokenCC 
          | TokenLambda
          | TokenIf
          | TokenCond 
          | TokenElse
          | TokenLetrec
          | TokenString
          | TokenList
          | TokenListNull
          | TokenCons
          | TokenListLength
          | TokenHead
          | TokenTail
          | TokenListAppend
          | TokenReverse
          | TokenStrAppend
          | TokenList2Str
          | TokenStrRef
          | TokenMap
          | TokenFilter

instance Show Token where
  show (TokenNum x) = show x
  show (TokenId  s) = s
  show (TokenChar c) = "#|" ++ [c]
  show (TokenBool False) = "#f"
  show (TokenBool True) = "#t"
  show TokenSuma = "+"
  show TokenResta = "-"
  show TokenMultiplicacion = "*"
  show TokenDivision = "/"
  show TokenSumaUno = "add1"
  show TokenRestaUno = "sub1"
  show TokenRaiz = "sqrt"
  show TokenExpt = "expt"
  show TokenMenorQue = "<"
  show TokenMayorQue = ">"
  show TokenIgual = "="
  show TokenNot = "not"
  show TokenOr = "or"
  show TokenAnd = "and"
  show TokenPA = "("
  show TokenPC = ")"
  show TokenLet = "let"
  show TokenLetStar = "let*"
  show TokenCA = "["
  show TokenCC = "]"
  show TokenLambda = "lambda"
  show TokenIf = "if"
  show TokenCond = "cond"
  show TokenElse = "else"
  show TokenLetrec = "letrec"
  show TokenString = "string"
  show TokenList = "list"
  show TokenListNull = "null"
  show TokenCons = "cons"
  show TokenListLength = "length"
  show TokenHead = "head"
  show TokenTail = "tail"
  show TokenListAppend = "append"
  show TokenReverse = "reverse"
  show TokenStrAppend = "string-append"
  show TokenList2Str = "list->string"
  show TokenStrRef = "string-ref"
  show TokenMap = "map"
  show TokenFilter = "filter"

lexer :: String -> [Token]
lexer [] = []
lexer (' ' : xs) = lexer xs
lexer ('(' : xs) = TokenPA : (lexer xs)
lexer (')' : xs) = TokenPC : (lexer xs)
lexer ('+' : xs) = TokenSuma : (lexer xs)
lexer ('-' : ' ': xs) = TokenResta : (lexer xs)
lexer ('*' : xs) = TokenMultiplicacion : (lexer xs)
lexer ('/' : xs) = TokenDivision : (lexer xs)
lexer ('a' : 'd' : 'd' : '1' : xs) = TokenSumaUno : (lexer xs)
lexer ('s' : 'u' : 'b' : '1' : xs) = TokenRestaUno : (lexer xs)
lexer ('s' : 'q' : 'r' : 't' : xs) = TokenRaiz : (lexer xs)
lexer ('e' : 'x' : 'p' : 't' : xs) = TokenExpt : (lexer xs)
lexer ('<' : xs) = TokenMenorQue : (lexer xs)
lexer ('>' : xs) = TokenMayorQue : (lexer xs)
lexer ('=' : xs) = TokenIgual : (lexer xs)
lexer ('n' : 'o' : 't' : xs) = TokenNot : (lexer xs)
lexer ('a' : 'n' : 'd' : xs) = TokenAnd : (lexer xs)
lexer ('o' : 'r' : xs) = TokenOr : (lexer xs)
lexer ('#' : 't' : xs) = (TokenBool True): (lexer xs)
lexer ('#' : 'f' : xs) = (TokenBool False) : (lexer xs)
lexer ('l':'e':'t':'r':'e':'c':xs) = TokenLetrec : (lexer xs)
lexer ('l' : 'e' : 't' : '*' : xs) = TokenLetStar : (lexer xs)
lexer ('l' : 'e' : 't' : xs) = TokenLet : (lexer xs)
lexer ('[' : xs) = TokenCA : (lexer xs)
lexer (']' : xs) = TokenCC : (lexer xs)
lexer ('l':'a':'m':'b':'d':'a':xs) = TokenLambda : (lexer xs)
lexer ('i':'f':xs) = TokenIf : (lexer xs)
lexer ('c':'o':'n':'d':xs) = TokenCond : (lexer xs)
lexer ('e':'l':'s':'e':xs) = TokenElse : (lexer xs)
lexer ('#' : '|': x : xs) 
  |isAlpha x = (TokenChar x) : (lexer xs)
  |isDigit x = (TokenChar x) : (lexer xs)
  | x == ' ' = (TokenChar x) : (lexer xs)
lexer ('s':'t':'r':'i':'n':'g':'-':'r':'e':'f':xs) = TokenStrRef : (lexer xs)
lexer ('s':'t':'r':'i':'n':'g':'-':'a':'p':'p':'e':'n':'d':xs) = TokenStrAppend : (lexer xs) 
lexer ('s':'t':'r':'i':'n':'g':xs) = TokenString : (lexer xs)
lexer ('l':'i':'s':'t':'-':'>':'s':'t':'r':'i':'n':'g':xs) = TokenList2Str : (lexer xs)
lexer ('l':'i':'s':'t':xs) = TokenList : (lexer xs)
lexer ('n':'u':'l':'l':xs) = TokenListNull : (lexer xs)
lexer ('c':'o':'n':'s':xs) = TokenCons : (lexer xs)
lexer ('l':'e':'n':'g':'t':'h':xs) = TokenListLength : (lexer xs)
lexer ('h':'e':'a':'d':xs) = TokenHead : (lexer xs)
lexer ('t':'a':'i':'l':xs) = TokenTail : (lexer xs)
lexer ('a':'p':'p':'e':'n':'d':xs) = TokenListAppend : (lexer xs)
lexer ('r':'e':'v':'e':'r':'s':'e':xs) = TokenReverse : (lexer xs)
lexer ('m':'a':'p':xs) = TokenMap : (lexer xs)
lexer ('f':'i':'l':'t':'e':'r':xs) = TokenFilter : (lexer xs)
lexer (x:xs)
  |isAlpha x = lexVar (x:xs)
  |isDigit x = TokenNum (read a) : (lexer b)
    where(a,b) = doubleSpan (x:xs) 
lexer ('-':y:ys)
  | isDigit y = TokenNum (read ('-':c)) : (lexer d)
    where (c,d) = doubleSpan (y:ys) 
lexer (_:xs) = error "Símbolo no válido/Error de sintaxis"

doubleSpan :: String -> (String,String)
doubleSpan xs = if null siguientesDigitos then (primerosDigitos,resto1)
                else (primerosDigitos ++ siguientesDigitos ++ epsilon, resto3)
  where
    (primerosDigitos, resto1) = span isDigit xs
    (siguientesDigitos, resto2) = case resto1 of
                                    ('.':ys) -> let (ds,r) = span isDigit ys in ('.':ds,r)
                                    _ -> ([],resto1)
    (epsilon, resto3) = case resto2 of
                          ('e':'-':ys) -> let (ds,r) = span isDigit ys in ('e':'-':ds,r)
                          ('e':ys) -> let (ds,r) = span isDigit ys in ('e':ds,r) 
                          _-> ([],resto2) 

lexVar :: String -> [Token]
lexVar s = (TokenId a) : lexer b
  where (a,b) = span isValid s

isValid :: Char -> Bool
isValid x  = if( (x `elem` ['-','_','¡','!','¿','?']) || (isAlpha x) || (isDigit x) ) then True else False
