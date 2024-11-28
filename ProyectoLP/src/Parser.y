{
module Parser where

import Lexer

import Data.List
}

%name parser
%tokentype { Token }
%error { parseError }

{- Definición de los tokens -}
			
%token 
      num             	{ TokenNum $$ }
      bool            	{ TokenBool $$ }
      id              	{ TokenId $$}
      char              { TokenChar $$} 
      null              { TokenListNull}
      '+'             	{ TokenSuma }
      '-'             	{ TokenResta }
      '*'             	{ TokenMultiplicacion }
      '/'             	{ TokenDivision }
      add1            	{ TokenSumaUno }
      sub1            	{ TokenRestaUno }
      sqrt            	{ TokenRaiz }
      expt            	{ TokenExpt }
      '<'             	{ TokenMenorQue }
      '>'             	{ TokenMayorQue }
      '='             	{ TokenIgual }
      not             	{ TokenNot }
      or              	{ TokenOr }
      and             	{ TokenAnd }
      '('             	{ TokenPA }
      ')'             	{ TokenPC }
      let             	{ TokenLet }
      letStar         	{ TokenLetStar}
      '['             	{ TokenCA } 
      ']'             	{ TokenCC } 
      lambda						{ TokenLambda }
      if 								{ TokenIf }
      cond 							{ TokenCond }
      else 							{ TokenElse }
      letrec            { TokenLetrec}
      string            { TokenString } 
      list              { TokenList}
      cons              { TokenCons}
      length            { TokenListLength}
      head              { TokenHead}
      tail              { TokenTail}
      append            { TokenListAppend }
      reverse           { TokenReverse}
      strAppend         { TokenStrAppend}
      list2str          { TokenList2Str}
      stringref         { TokenStrRef}
      map               { TokenMap}
      filter            { TokenFilter}
%%

{- Definición de la sintaxis concreta -}
SASA : num                             											{NumS $1}
    | bool                              										{BooleanS $1}
    | id                                										{IdS $1}
    | char                                                  {CharS $1}
    | null                                                  {NullS}
    | '(' OP1 SASA ')'                  							 			{Op1S $2 $3 }
    | '(' OP2 args ')'                  										{Op2S $2 $3 }
    | '(' LET '(' defs ')' SASA ')'      										{LetS $2 $4 $6}
    | '(' lambda '(' encabezado ')' SASA ')'								{FunS $4 $6}
    | '(' SASA args ')' 																		{AppFunS $2 $3}
    | '(' if SASA SASA SASA ')' 														{IfS $3 $4 $5}
    | '(' cond '(' condiciones ')'  '(' else SASA ')' ')'  	{CondS $4 $8} 	
    | '(' string caracteres ')'                             {StringS $3}
    | '(' list args ')'                                     {ListS $3}
    | '(' cons SASA SASA ')'                                {ConsS $3 $4}
    | '(' length SASA ')'                                   {LengthS $3}
    | '(' head SASA ')'                                     {HeadS $3}
    | '(' tail SASA ')'                                     {TailS $3}
    | '(' append args ')'                                   {ListAppendS $3}
    | '(' reverse SASA ')'                                  {ReverseS $3}
    | '(' strAppend args ')'                                {StrAppendS $3} 
    | '(' list2str SASA ')'                                 {List2StrS $3}
    | '(' stringref SASA SASA ')'                           {StringRefS $3 $4}
    | '(' map SASA SASA ')'                                 {MapS $3 $4}
    | '(' filter SASA SASA ')'                              {FilterS $3 $4}

OP1: add1 {"add1"}
  | sub1  {"sub1"}
  | sqrt  {"sqrt"}
  | not   {"not"}

OP2: '+'  {"+"}
  | '-'   {"-"}
  | '*'   {"*"}
  | '/'   {"/"}
  | '<'   {"<"}
  | '>'   {">"}
  | '='   {"="}
  | or    {"or"}
  | and   {"and"}
  | expt  {"expt"}

args: SASA 	 {[$1]}
  | SASA args	 {$1:$2}

LET : let      {"let"}
  | letStar    {"let*"}
  | letrec     {"letrec"}

defs: '[' id SASA ']'  			{[($2,$3)]}
  | '[' id SASA ']' defs 	{($2,$3) : $5}

encabezado: id 	{[$1]}
	| id encabezado {$1:$2} 

condiciones: '[' SASA SASA ']' 					{[($2, $3)]}
	| '[' SASA SASA ']' condiciones		    {($2,$3): $5}
	
caracteres : char   {[$1]}
  | char caracteres {$1:$2}

 
{

parseError :: [Token] -> a
parseError x = error "Parse error"

data SASA = NumS Double
        | BooleanS Bool
        | IdS String
        | CharS Char
        | StringS String
        | NullS
        | Op1S String SASA
        | Op2S String [SASA]
        | LetS String [(String,SASA)] SASA
        | FunS [String] SASA
        | AppFunS SASA [SASA]
        | IfS SASA SASA SASA
        | CondS [(SASA,SASA)] SASA
        | StrAppendS [SASA]
        | StringRefS SASA SASA
        | ListS [SASA]
        | ConsS SASA SASA
        | LengthS SASA
        | HeadS SASA
        | TailS SASA
        | ListAppendS [SASA]
        | ReverseS SASA
        | List2StrS SASA
        | MapS SASA SASA
        | FilterS SASA SASA
        deriving (Show,Eq)       
}
