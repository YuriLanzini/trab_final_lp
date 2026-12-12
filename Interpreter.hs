module Interpreter where

import Lexer
import Parser

subst :: Expr -> Id -> Expr -> Expr 
subst (Var y) x v 
  | x == y    = v 
  | otherwise = Var y
subst (App e1 e2) x v = App (subst e1 x v) (subst e2 x v) 
subst (Lam y t body) x v 
  | x == y = Lam y t body 
  | otherwise = Lam y t (subst body x v)
subst (Sum e1 e2) x v = Sum (subst e1 x v) (subst e2 x v)
subst (Sub e1 e2) x v = Sub (subst e1 x v) (subst e2 x v)
subst (Mult e1 e2) x v = Mult (subst e1 x v) (subst e2 x v)
subst (Div e1 e2) x v = Div (subst e1 x v) (subst e2 x v)
subst (Pow e1 e2) x v = Pow (subst e1 x v) (subst e2 x v)
subst (Equal e1 e2) x v = Equal (subst e1 x v) (subst e2 x v)
subst (Less e1 e2) x v = Less (subst e1 x v) (subst e2 x v)
subst (And e1 e2) x v = And (subst e1 x v) (subst e2 x v)
subst (Or e1 e2) x v = Or (subst e1 x v) (subst e2 x v)
subst (Concat e1 e2) x v = Concat (subst e1 x v) (subst e2 x v)
-- let nao recursivo: e1 sempre sofre a substituicao

subst (Let y e1 e2) x v 
  | x == y    = Let y (subst e1 x v) e2 
  | otherwise = Let y (subst e1 x v) (subst e2 x v)
subst (Pair e1 e2) x v = Pair (subst e1 x v) (subst e2 x v)
subst (Fst e) x v = Fst (subst e x v)
subst (Snd e) x v = Snd (subst e x v)
subst (If e1 e2 e3) x v = If (subst e1 x v) (subst e2 x v) (subst e3 x v)
subst e _ _ = e 

-- ---------------------------------------------------------------
-- Semantica:
-- Nothing representa erro de execucao (divisao por zero, expoente
-- negativo)
-- E (&&) e OU (||) representa "curto-circuito", o 2o operando so e avaliado
-- se for necessario.
-- ---------------------------------------------------------------
data Val = VInt Int 
         | VBool Bool 
         | VStr String 
         | VLam Id Ty Expr 
         | VPair Val Val 
         deriving (Show, Eq)

evalV :: Expr -> Maybe Val 
evalV (Num n) = Just (VInt n)
evalV (Boolean b) = Just (VBool b)
evalV (Str s) = Just (VStr s)
evalV (Sum e1 e2) = do 
    v1 <- eval e1 
    v2 <- eval e2 
    return (VInt (v1 + v2))
evalV (Sub e1 e2) = do 
    v1 <- eval e1 
    v2 <- eval e2 
    return (VInt (v1 - v2))
evalV (Mult e1 e2) = do 
    v1 <- eval e1 
    v2 <- eval e2 
    return (VInt (v1 * v2))
evalV (Div e1 e2) = do 
    v1 <- eval e1 
    v2 <- eval e2 
    if v2 == 0 
      then Nothing 
      else return (VInt (v1 `div` v2))
evalV (Pow e1 e2) = do 
    v1 <- eval e1 
    v2 <- eval e2 
    if v2 < 0 
      then Nothing 
      else return (VInt (v1 ^ v2))
evalV (Less e1 e2) = do 
    v1 <- eval e1 
    v2 <- eval e2 
    return (VBool (v1 < v2))
-- Igualdade funciona para qualquer tipo basico (Int, Bool, String)
evalV (Equal e1 e2) = do 
    v1 <- evalV e1 
    v2 <- evalV e2 
    return (VBool (v1 == v2))
evalV (And e1 e2) = do 
    b1 <- evalBool e1 
    if b1 then fmap VBool (evalBool e2) else return (VBool False)
evalV (Or e1 e2) = do 
    b1 <- evalBool e1 
    if b1 then return (VBool True) else fmap VBool (evalBool e2)
evalV (Concat e1 e2) = do 
    s1 <- evalStr e1 
    s2 <- evalStr e2 
    return (VStr (s1 ++ s2))
evalV (If e1 e2 e3) = do 
    c <- evalBool e1 
    if c then evalV e2 else evalV e3 
-- Funcoes sao valores (por substituicao)
evalV (Lam x t body) = Just (VLam x t body)
-- Aplicacao call-by-value: avalia a funcao, depois o argumento, e
-- corpo com o argumento (ja avaliado) substituido.
evalV (App e1 e2) = do 
    f <- evalV e1 
    case f of 
      VLam x _ body -> do 
        arg <- evalV e2 
        evalV (subst body x (valToExpr arg))
      _ -> Nothing 
-- Pares: componentes avaliados da esquerda para a direita
evalV (Pair e1 e2) = do 
    v1 <- evalV e1 
    v2 <- evalV e2 
    return (VPair v1 v2)
evalV (Fst e) = do 
    p <- evalV e 
    case p of 
      VPair v1 _ -> Just v1 
      _          -> Nothing 
evalV (Snd e) = do 
    p <- evalV e 
    case p of 
      VPair _ v2 -> Just v2 
      _          -> Nothing 
-- Let (call-by-value): avalia e1 + corpo com o valor substituido
evalV (Let x e1 e2) = do 
    v1 <- evalV e1 
    evalV (subst e2 x (valToExpr v1))
-- Variavel livre: so em programas que nao passam pelo typecheck
evalV (Var _) = Nothing 

valToExpr :: Val -> Expr 
valToExpr (VInt n) = Num n 
valToExpr (VBool b) = Boolean b 
valToExpr (VStr s) = Str s 
valToExpr (VLam x t body) = Lam x t body 
valToExpr (VPair v1 v2) = Pair (valToExpr v1) (valToExpr v2) 

eval :: Expr -> Maybe Int 
eval e = case evalV e of 
           Just (VInt n) -> Just n 
           _             -> Nothing 

evalBool :: Expr -> Maybe Bool 
evalBool e = case evalV e of 
               Just (VBool b) -> Just b 
               _              -> Nothing 

-- Resultado do tipo funcao ou par: devolve o valor como expressao
evalExpr :: Expr -> Maybe Expr 
evalExpr e = fmap valToExpr (evalV e)

evalStr :: Expr -> Maybe String 
evalStr e = case evalV e of 
              Just (VStr s) -> Just s 
              _             -> Nothing
