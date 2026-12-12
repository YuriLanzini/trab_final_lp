module Main where 

import Lexer
import Parser
import TypeChecker
import Interpreter

-- Semantica de grande passo: imprime Just v ou Nothing (erro de execucao)
main :: IO ()
main = do 
  s <- getContents 
  let e = typecheck (parser (lexer s)) 
  case inferType [] e of 
    Right TBool       -> print (evalBool e)
    Right TString     -> print (evalStr e)
    Right (TFun _ _)  -> mostra (evalExpr e)
    Right (TPair _ _) -> mostra (evalExpr e)
    _                 -> print (eval e)
  where mostra r = putStrLn (maybe "Nothing" (\v -> "Just " ++ pretty v) r)
