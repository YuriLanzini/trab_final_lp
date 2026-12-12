module TypeChecker where 

import Lexer

type Ctx = [(Id, Ty)]

-- ---------------------------------------------------------------
-- Impressao amigavel de tipos e expressoes (p/ mensagens de erro)
-- ---------------------------------------------------------------
prettyTy :: Ty -> String
prettyTy TInt = "Int"
prettyTy TBool = "Bool"
prettyTy TString = "String"
prettyTy (TPair a b) = "(" ++ prettyTy a ++ ", " ++ prettyTy b ++ ")"
prettyTy (TFun a b) = left ++ " -> " ++ prettyTy b 
  where left = case a of 
                 TFun _ _ -> "(" ++ prettyTy a ++ ")"
                 _        -> prettyTy a

pretty :: Expr -> String
pretty (Num n) = show n
pretty (Boolean True) = "true"
pretty (Boolean False) = "false"
pretty (Str s) = show s
pretty (Var x) = x
pretty (Lam x t b) = "(\\" ++ x ++ ":" ++ prettyTy t ++ ". " ++ pretty b ++ ")"
pretty (App e1 e2) = "(" ++ pretty e1 ++ " " ++ pretty e2 ++ ")"
pretty (Sum e1 e2) = bin "+" e1 e2
pretty (Sub e1 e2) = bin "-" e1 e2
pretty (Mult e1 e2) = bin "*" e1 e2
pretty (Div e1 e2) = bin "/" e1 e2
pretty (Pow e1 e2) = bin "^" e1 e2
pretty (Equal e1 e2) = bin "==" e1 e2
pretty (Less e1 e2) = bin "<" e1 e2
pretty (And e1 e2) = bin "&&" e1 e2
pretty (Or e1 e2) = bin "||" e1 e2
pretty (Concat e1 e2) = bin "++" e1 e2
pretty (Let x e1 e2) = 
  "(let " ++ x ++ " = " ++ pretty e1 ++ " in " ++ pretty e2 ++ ")"
pretty (Pair e1 e2) = "(" ++ pretty e1 ++ ", " ++ pretty e2 ++ ")"
pretty (Fst e) = "(fst " ++ pretty e ++ ")"
pretty (Snd e) = "(snd " ++ pretty e ++ ")"
pretty (If e1 e2 e3) = 
  "(if " ++ pretty e1 ++ " then " ++ pretty e2 ++ " else " ++ pretty e3 ++ ")"

bin :: String -> Expr -> Expr -> String
bin op e1 e2 = "(" ++ pretty e1 ++ " " ++ op ++ " " ++ pretty e2 ++ ")"

-- "os operandos têm tipo X e Y"
operandos :: Ty -> Ty -> String
operandos t1 t2 = "os operandos têm tipo " ++ prettyTy t1 ++ " e " ++ prettyTy t2

-- ---------------------------------------------------------------
-- Verificador de tipos
-- ---------------------------------------------------------------
lookupType :: Id -> Ctx -> Either String Ty 
lookupType x ctx = case lookup x ctx of 
  Just t -> Right t 
  Nothing -> Left $ "Variável não declarada " ++ x 

-- Regra para operadores aritmeticos: Int, Int => Int
inferArith :: Ctx -> String -> Expr -> Expr -> Expr -> Either String Ty
inferArith ctx nome e e1 e2 = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TInt 
      else Left $ "Erro: " ++ nome ++ " exige dois inteiros, mas em " 
                  ++ pretty e ++ " " ++ operandos t1 t2

inferType :: Ctx -> Expr -> Either String Ty 
inferType _ (Num _) = Right TInt 
inferType _ (Boolean _) = Right TBool 
inferType _ (Str _) = Right TString 
inferType ctx (Var x) = lookupType x ctx 
inferType ctx (Lam x tArg body) = do
  let ctx' = (x, tArg) : ctx 
  tBody <- inferType ctx' body 
  return (TFun tArg tBody)
inferType ctx e@(App e1 e2) = do 
    tFun <- inferType ctx e1 
    tArg <- inferType ctx e2 
    case tFun of 
      (TFun tIn tOut) -> 
        if tIn == tArg 
          then Right tOut 
          else Left $ "Erro: tipo de argumento incorreto em " ++ pretty e 
                      ++ ". Esperado: " ++ prettyTy tIn 
                      ++ ", recebido: " ++ prettyTy tArg 
      _ -> Left $ "Erro: tentativa de aplicar algo que não é função em " 
                  ++ pretty e ++ " (" ++ pretty e1 ++ " tem tipo " ++ prettyTy tFun ++ ")"
-- Aritmeticos: Gamma |- e1 : Int,  Gamma |- e2 : Int  =>  Gamma |- e1 op e2 : Int
inferType ctx e@(Sum e1 e2) = inferArith ctx "Soma" e e1 e2
inferType ctx e@(Sub e1 e2) = inferArith ctx "Subtração" e e1 e2
inferType ctx e@(Mult e1 e2) = inferArith ctx "Multiplicação" e e1 e2
inferType ctx e@(Div e1 e2) = inferArith ctx "Divisão" e e1 e2
inferType ctx e@(Pow e1 e2) = inferArith ctx "Potência" e e1 e2
-- Menor que: Gamma |- e1 : Int,  Gamma |- e2 : Int  =>  Gamma |- e1 < e2 : Bool
inferType ctx e@(Less e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TBool 
      else Left $ "Erro: Menor que (<) exige dois inteiros, mas em " 
                  ++ pretty e ++ " " ++ operandos t1 t2
-- E / OU: Gamma |- e1 : Bool,  Gamma |- e2 : Bool  =>  Gamma |- e1 && e2 : Bool
inferType ctx e@(And e1 e2) = inferLogic ctx "E (&&)" e e1 e2
inferType ctx e@(Or e1 e2) = inferLogic ctx "OU (||)" e e1 e2
-- Concatenacao: Gamma |- e1 : String,  Gamma |- e2 : String  =>  Gamma |- e1 ++ e2 : String
inferType ctx e@(Concat e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TString && t2 == TString 
      then Right TString 
      else Left $ "Erro: Concatenação (++) exige duas strings, mas em " 
                  ++ pretty e ++ " " ++ operandos t1 t2
-- Igualdade: Gamma |- e1 : T,  Gamma |- e2 : T,  T in {Int, Bool, String}
--            =>  Gamma |- e1 == e2 : Bool
inferType ctx e@(Equal e1 e2) = do 
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2 
    if t1 /= t2 
      then Left $ "Erro: Comparação (==) exige operandos do mesmo tipo, mas em " 
                  ++ pretty e ++ " " ++ operandos t1 t2
      else if comparavel t1 
             then Right TBool 
             else Left $ "Erro: Comparação (==) não é definida para o tipo " 
                         ++ prettyTy t1 ++ ", em " ++ pretty e
-- Let: Gamma |- e1 : T1,  Gamma, x:T1 |- e2 : T2  =>  Gamma |- let x = e1 in e2 : T2
-- (e1 e avaliada no contexto original: o let nao e recursivo)
inferType ctx (Let x e1 e2) = do 
    t1 <- inferType ctx e1 
    inferType ((x, t1) : ctx) e2 
-- Par: Gamma |- e1 : T1,  Gamma |- e2 : T2  =>  Gamma |- (e1, e2) : (T1, T2)
inferType ctx (Pair e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    return (TPair t1 t2)
-- Projecoes: Gamma |- e : (T1, T2)  =>  Gamma |- fst e : T1  /  Gamma |- snd e : T2
inferType ctx e@(Fst e1) = do 
    t <- inferType ctx e1 
    case t of 
      TPair t1 _ -> Right t1 
      _ -> Left $ "Erro: fst exige um par, mas em " ++ pretty e 
                  ++ " o operando tem tipo " ++ prettyTy t
inferType ctx e@(Snd e1) = do 
    t <- inferType ctx e1 
    case t of 
      TPair _ t2 -> Right t2 
      _ -> Left $ "Erro: snd exige um par, mas em " ++ pretty e 
                  ++ " o operando tem tipo " ++ prettyTy t
inferType ctx e@(If e1 e2 e3) = do 
    tCond <- inferType ctx e1 
    tThen <- inferType ctx e2 
    tElse <- inferType ctx e3 
    if tCond /= TBool 
      then Left $ "Erro: a condição do 'if' deve ser Booleana, mas em " 
                  ++ pretty e ++ " ela tem tipo " ++ prettyTy tCond
      else if tThen /= tElse 
             then Left $ "Erro: Ramos do 'if' devem ter o mesmo tipo, mas em " 
                         ++ pretty e ++ " eles têm tipo " ++ prettyTy tThen 
                         ++ " e " ++ prettyTy tElse
             else Right tThen 

-- Tipos comparaveis com ==: Int, Bool, String e pares de tipos comparaveis
comparavel :: Ty -> Bool
comparavel TInt = True
comparavel TBool = True
comparavel TString = True
comparavel (TPair a b) = comparavel a && comparavel b
comparavel _ = False

inferLogic :: Ctx -> String -> Expr -> Expr -> Expr -> Either String Ty
inferLogic ctx nome e e1 e2 = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TBool && t2 == TBool 
      then Right TBool 
      else Left $ "Erro: " ++ nome ++ " exige dois booleanos, mas em " 
                  ++ pretty e ++ " " ++ operandos t1 t2

typecheck :: Expr -> Expr 
typecheck e = case inferType [] e of 
                Right _  -> e 
                Left err -> error ("Type error: " ++ err)
