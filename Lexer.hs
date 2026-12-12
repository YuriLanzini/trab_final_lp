module Lexer where 

import Data.Char (isDigit, isSpace, isAlpha, isAlphaNum)

type Id = String

data Token = TokNum Int 
           | TokSum
           | TokSub
           | TokMult
           | TokDiv
           | TokPow
           | TokOpenPar
           | TokClosePar
           | TokEq
           | TokLess
           | TokAnd
           | TokOr
           | TokConcat
           | TokStr String
           | TokIf
           | TokThen
           | TokElse
           | TokTrue
           | TokFalse
           | TokLam
           | TokColon
           | TokDot
           | TokArrow
           | TokVar String
           | TokTInt
           | TokTBool
           | TokTString
           | TokLet
           | TokIn
           | TokAssign
           | TokComma
           | TokFst
           | TokSnd
           deriving (Show, Eq)

data Expr = Num Int 
          | Boolean Bool
          | Str String
          | Sum Expr Expr 
          | Sub Expr Expr 
          | Mult Expr Expr 
          | Div Expr Expr 
          | Pow Expr Expr 
          | Equal Expr Expr 
          | Less Expr Expr 
          | And Expr Expr 
          | Or Expr Expr 
          | Concat Expr Expr 
          | If Expr Expr Expr 
          | Var Id 
          | Lam Id Ty Expr
          | App Expr Expr 
          | Let Id Expr Expr 
          | Pair Expr Expr 
          | Fst Expr 
          | Snd Expr 
          deriving (Show, Eq)

data Ty = TInt 
        | TBool 
        | TString
        | TFun Ty Ty
        | TPair Ty Ty
        deriving (Show, Eq)

lexer :: String -> [Token]
lexer [] = []
lexer ('+':'+':cs) = TokConcat : lexer cs
lexer ('+':cs) = TokSum : lexer cs 
lexer ('-':'>':cs) = TokArrow : lexer cs
lexer ('-':cs) = TokSub : lexer cs
lexer ('*':cs) = TokMult : lexer cs
lexer ('/':cs) = TokDiv : lexer cs
lexer ('^':cs) = TokPow : lexer cs
lexer ('=':'=':cs) = TokEq : lexer cs
lexer ('=':cs) = TokAssign : lexer cs
lexer ('<':cs) = TokLess : lexer cs
lexer ('&':'&':cs) = TokAnd : lexer cs
lexer ('|':'|':cs) = TokOr : lexer cs
lexer ('(':cs) = TokOpenPar : lexer cs
lexer (')':cs) = TokClosePar : lexer cs
lexer ('"':cs) = lexStr cs
lexer ('\\':cs) = TokLam : lexer cs
lexer (':':cs) = TokColon : lexer cs
lexer (',':cs) = TokComma : lexer cs
lexer ('.':cs) = TokDot : lexer cs
lexer (c:cs) | isSpace c = lexer cs 
             | isDigit c = lexNum (c:cs)
             | isAlpha c = lexKw (c:cs)
             | otherwise = error ("Erro lexico: caracter invalido '" ++ [c] ++ "'")

lexNum :: String -> [Token]
lexNum cs = case span isDigit cs of 
              (numStr, rest) -> TokNum (read numStr) : lexer rest 

lexStr :: String -> [Token]
lexStr cs = case span (/= '"') cs of 
              (str, '"':rest) -> TokStr str : lexer rest
              _               -> error "Erro lexico: string nao terminada"

-- Palavras reservadas, nomes de tipos e identificadores (variaveis)
lexKw :: String -> [Token]
lexKw cs = case span isIdChar cs of
             ("if",     rest) -> TokIf      : lexer rest
             ("then",   rest) -> TokThen    : lexer rest
             ("else",   rest) -> TokElse    : lexer rest
             ("fst",    rest) -> TokFst     : lexer rest
             ("snd",    rest) -> TokSnd     : lexer rest
             ("let",    rest) -> TokLet     : lexer rest
             ("in",     rest) -> TokIn      : lexer rest
             ("true",   rest) -> TokTrue    : lexer rest
             ("false",  rest) -> TokFalse   : lexer rest
             ("Int",    rest) -> TokTInt    : lexer rest
             ("Bool",   rest) -> TokTBool   : lexer rest
             ("String", rest) -> TokTString : lexer rest
             (w,        rest) -> TokVar w   : lexer rest

isIdChar :: Char -> Bool
isIdChar c = isAlphaNum c || c == '_'
