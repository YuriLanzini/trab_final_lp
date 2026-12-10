{
module Parser where
import Lexer 
}

%name parser
%tokentype { Token }
%error { parseError }

%token 
    num     { TokNum $$ }
    '+'     { TokSum }
    '-'     { TokSub }
    '*'     { TokMult }
    '/'     { TokDiv }
    '^'     { TokPow }
    '=='    { TokEq }
    '='     { TokAssign }
    ','     { TokComma }
    'fst'   { TokFst }
    'snd'   { TokSnd }
    'let'   { TokLet }
    'in'    { TokIn }
    '<'     { TokLess }
    '&&'    { TokAnd }
    '||'    { TokOr }
    '++'    { TokConcat }
    str     { TokStr $$ }
    'if'    { TokIf }
    'then'  { TokThen }
    'else'  { TokElse }
    'true'  { TokTrue }
    'false' { TokFalse }
    lam     { TokLam }
    ':'     { TokColon }
    '.'     { TokDot }
    '->'    { TokArrow }
    var     { TokVar $$ }
    'Int'   { TokTInt }
    'Bool'  { TokTBool }
    'String' { TokTString }
    '('     { TokOpenPar }
    ')'     { TokClosePar }

%nonassoc 'else' '.' 'in'
%left '||'
%left '&&'
%nonassoc '==' '<'
%right '++'
%left '+' '-'
%left '*' '/'
%right '^'
%right '->'

%% 

Exp : Exp '+' Exp       { Sum $1 $3 }
    | Exp '-' Exp       { Sub $1 $3 }
    | Exp '*' Exp       { Mult $1 $3 }
    | Exp '/' Exp       { Div $1 $3 }
    | Exp '^' Exp       { Pow $1 $3 }
    | Exp '==' Exp      { Equal $1 $3 }
    | Exp '<' Exp       { Less $1 $3 }
    | Exp '&&' Exp      { And $1 $3 }
    | Exp '||' Exp      { Or $1 $3 }
    | Exp '++' Exp      { Concat $1 $3 }
    | 'if' Exp 'then' Exp 'else' Exp { If $2 $4 $6 }
    | lam var ':' Type '.' Exp       { Lam $2 $4 $6 }
    | 'let' var '=' Exp 'in' Exp     { Let $2 $4 $6 }
    | App               { $1 }

-- Aplicacao por justaposicao, associativa a esquerda: f a b = (f a) b
App : App Atom          { App $1 $2 }
    | 'fst' Atom        { Fst $2 }
    | 'snd' Atom        { Snd $2 }
    | Atom              { $1 }

Atom : num              { Num $1 }
     | str              { Str $1 }
     | 'true'           { Boolean True }
     | 'false'          { Boolean False }
     | var              { Var $1 }
     | '(' Exp ')'      { $2 }
     | '(' Exp ',' Exp ')'  { Pair $2 $4 }

-- Tipos: Int, Bool, String e funcoes (-> associa a direita)
Type : 'Int'            { TInt }
     | 'Bool'           { TBool }
     | 'String'         { TString }
     | Type '->' Type   { TFun $1 $3 }
     | '(' Type ')'     { $2 }
     | '(' Type ',' Type ')' { TPair $2 $4 }

{ 
parseError :: [Token] -> a 
parseError []      = error "Erro sintatico: fim inesperado da entrada"
parseError (t:_)   = error ("Erro sintatico: token inesperado " ++ show t)
}

