module Repl where

import Parser
import Lexer
import Desugar
import Interp
import Subexpresiones
import Restricciones
import Unificador

import Control.Exception
import Control.Monad.Trans.Class
import Data.Char
import System.Console.Haskeline
import Text.Read (readMaybe)

combinadorY :: String
combinadorY = "(lambda (f) ((lambda (x) (f (x x))) (lambda (x) (f (x x)))))"

y :: Value
y = interp (desugar $ parser $ lexer combinadorY) []

repl :: InputT IO ()
repl = do
  minput <- getInputLine "> "
  case (words <$> minput, minput) of
    (Nothing, _) -> return ()
    (Just [], _) -> repl
    (Just [":q"], _) -> return ()
    (Just [":t"], _) -> do 
      lift $ putStrLn "El modo de uso es :t <expr> "
      repl
    (_, Just xs) -> do
      case (splitAt 3 xs) of
        (":t ", expr) ->  lift (catch (putStrLn $ show $ unificar $ restricciones $ subexpresiones $ parser $ lexer expr) (\(e :: ErrorCall) -> putStrLn $  displayException e)) >> repl
        _ -> lift (catch (putStrLn $ show $ strict $ interp (desugar $ expresion xs) [("Y", y)]) (\(e :: ErrorCall) -> putStrLn $ displayException e)) >> repl

main = do
  putStrLn "Mini-Lisp. Bienvenido :)" 
  runInputT defaultSettings repl

expresion :: String -> SASA
expresion e = case (unificar' r [] n) of 
        Left ex -> error ex
        Right v -> sasa
    where 
     (TipoDe n) = fst $ head r    
     r = restricciones $ subexpresiones sasa
     sasa = parser $ lexer e
