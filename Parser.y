{
-- Trabalho Final de LP 2026-2: tuplas no interpretador da aula.
-- O que mudou neste arquivo (o resto e o codigo da aula):
--   linhas 25-48   %token: tokens que faltavam (-, booleanos, relacionais, if, variaveis, lambda, let, tipos)
--   linhas 49-51   TUPLAS: tokens ',' fst e snd
--   linhas 53-60   precedencia: linhas novas; a da aula (%left '+') ganhou o '-'
--   linhas 66-79   Exp: regras novas (-, &&, ||, not, relacionais, if, lambda, let)
--   linhas 81-86   AppExp: aplicacao de funcao; TUPLAS nas linhas 84-85 (fst e snd)
--   linhas 88-93   Atom: num e '(' Exp ')' vieram de Exp; TUPLAS na linha 93: '(' Exp ',' Exp ')' gera Pair
--   linhas 95-103  Type e AType: sintaxe dos tipos; TUPLAS na linha 103: (T1, T2) gera TPair
module Parser where
import Lexer 
}

%name parser
%tokentype { Token }
%error { parseError }

%token 
    num     { TokNum $$ }
    '+'     { TokSum }
    '*'     { TokMult }
    '('     { TokOpenPar }
    ')'     { TokClosePar }
    '-'     { TokSub }
    true    { TokTrue }
    false   { TokFalse }
    '&&'    { TokAnd }
    '||'    { TokOr }
    not     { TokNot }
    '=='    { TokEq }
    '!='    { TokNeq }
    '<'     { TokLt }
    '<='    { TokLe }
    '>'     { TokGt }
    '>='    { TokGe }
    if      { TokIf }
    then    { TokThen }
    else    { TokElse }
    var     { TokVar $$ }
    '\\'    { TokLam }
    ':'     { TokColon }
    '->'    { TokArrow }
    let     { TokLet }
    '='     { TokAssign }
    in      { TokIn }
    Int     { TokTInt }
    Bool    { TokTBool }
    ','     { TokComma }
    fst     { TokFst }
    snd     { TokSnd }

-- cada linha abaixo liga mais forte que a anterior
%right '->' in else
%left '||'
%left '&&'
%nonassoc not
%nonassoc '==' '!=' '<' '<=' '>' '>='
%left '+' '-'
%left '*'

%% 

Exp : Exp '+' Exp       { Sum $1 $3 }
    | Exp '*' Exp       { Mult $1 $3 }
    | Exp '-' Exp       { Sub $1 $3 }
    | Exp '&&' Exp      { And $1 $3 }
    | Exp '||' Exp      { Or $1 $3 }
    | not Exp           { Not $2 }
    | Exp '==' Exp      { Equal $1 $3 }
    | Exp '!=' Exp      { NotEqual $1 $3 }
    | Exp '<' Exp       { Lt $1 $3 }
    | Exp '<=' Exp      { Le $1 $3 }
    | Exp '>' Exp       { Gt $1 $3 }
    | Exp '>=' Exp      { Ge $1 $3 }
    | if Exp then Exp else Exp     { If $2 $4 $6 }
    | '\\' var ':' AType '->' Exp  { Lam $2 $4 $6 }
    | let var '=' Exp in Exp       { Let $2 $4 $6 }
    | AppExp            { $1 }

-- Aplicacao de funcao: f x y = (f x) y. Como nao tem operador para
-- colocar no %left, ela fica num nivel separado, abaixo de Exp.
AppExp : AppExp Atom    { App $1 $2 }
       | fst Atom       { Fst $2 }
       | snd Atom       { Snd $2 }
       | Atom           { $1 }

Atom : num                    { Num $1 }
     | true                   { Boolean True }
     | false                  { Boolean False }
     | var                    { Var $1 }
     | '(' Exp ')'            { $2 }
     | '(' Exp ',' Exp ')'    { Pair $2 $4 }

-- Tipos. Na anotacao do lambda so entra um tipo simples (AType), senao nao
-- daria para saber se o -> e do tipo ou do lambda. Ex.: \f : (Int -> Int) -> f 1
Type : AType '->' Type        { TFun $1 $3 }
     | AType                  { $1 }

AType : Int                   { TInt }
      | Bool                  { TBool }
      | '(' Type ')'          { $2 }
      | '(' Type ',' Type ')' { TPair $2 $4 }

{ 
parseError :: [Token] -> a 
parseError _ = error "Erro sintatico!"
}

