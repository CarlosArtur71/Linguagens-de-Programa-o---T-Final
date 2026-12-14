-- Trabalho Final de LP 2026-2: tuplas no interpretador da aula.
-- O que mudou neste arquivo (o resto é o código da aula):
--   linha 16       import: + isAlpha e isAlphaNum (para ler palavras)
--   linhas 25-48   tokens que faltavam: -, booleanos, relacionais, if, variáveis, lambda, let, tipos
--   linhas 49-52   TUPLAS: tokens TokComma, TokFst e TokSnd
--   linhas 64-73   Expr: Sub, And, Or, Not, relacionais e Let
--   linhas 74-77   TUPLAS: Expr ganhou Pair, Fst e Snd
--   linha 83       TUPLAS: tipo TPair
--   linhas 88-96   lexer: comentário -- e símbolos de dois caracteres
--   linhas 101-106 lexer: símbolos de um caractere (-, <, >, =, \, :)
--   linha 107      TUPLAS: a vírgula vira TokComma
--   linha 110      lexer: palavra que começa com letra vai para lexWord
--   linhas 117-136 lexWord e keyword (novas); TUPLAS nas linhas 134-135 (fst e snd)
module Lexer where 

import Data.Char (isDigit, isSpace, isAlpha, isAlphaNum)

type Id = String

data Token = TokNum Int 
           | TokSum
           | TokMult
           | TokOpenPar
           | TokClosePar
           | TokSub
           | TokTrue
           | TokFalse
           | TokAnd
           | TokOr
           | TokNot
           | TokEq
           | TokNeq
           | TokLt
           | TokLe
           | TokGt
           | TokGe
           | TokIf
           | TokThen
           | TokElse
           | TokVar Id
           | TokLam
           | TokColon
           | TokArrow
           | TokLet
           | TokAssign
           | TokIn
           | TokTInt
           | TokTBool
           -- tuplas
           | TokComma
           | TokFst
           | TokSnd
           deriving (Show, Eq)

data Expr = Num Int 
          | Boolean Bool
          | Sum Expr Expr 
          | Mult Expr Expr 
          | Equal Expr Expr 
          | If Expr Expr Expr 
          | Var Id 
          | Lam Id Ty Expr
          | App Expr Expr 
          | Sub Expr Expr
          | And Expr Expr
          | Or Expr Expr
          | Not Expr
          | NotEqual Expr Expr
          | Lt Expr Expr
          | Le Expr Expr
          | Gt Expr Expr
          | Ge Expr Expr
          | Let Id Expr Expr     -- let x = e1 in e2
          -- tuplas
          | Pair Expr Expr       -- (e1, e2)
          | Fst Expr             -- fst e
          | Snd Expr             -- snd e
          deriving (Show, Eq)

data Ty = TInt 
        | TBool 
        | TFun Ty Ty
        | TPair Ty Ty            -- (T1, T2)
        deriving (Show, Eq)

lexer :: String -> [Token]
lexer [] = []
lexer ('-':'-':cs) = lexer (dropWhile (/= '\n') cs)   -- comentário até o fim da linha
-- símbolos de dois caracteres vêm antes dos de um caractere
lexer ('-':'>':cs) = TokArrow : lexer cs
lexer ('=':'=':cs) = TokEq : lexer cs
lexer ('!':'=':cs) = TokNeq : lexer cs
lexer ('<':'=':cs) = TokLe : lexer cs
lexer ('>':'=':cs) = TokGe : lexer cs
lexer ('&':'&':cs) = TokAnd : lexer cs
lexer ('|':'|':cs) = TokOr : lexer cs
lexer ('+':cs) = TokSum : lexer cs 
lexer ('*':cs) = TokMult : lexer cs
lexer ('(':cs) = TokOpenPar : lexer cs
lexer (')':cs) = TokClosePar : lexer cs
lexer ('-':cs) = TokSub : lexer cs
lexer ('<':cs) = TokLt : lexer cs
lexer ('>':cs) = TokGt : lexer cs
lexer ('=':cs) = TokAssign : lexer cs
lexer ('\\':cs) = TokLam : lexer cs
lexer (':':cs) = TokColon : lexer cs
lexer (',':cs) = TokComma : lexer cs
lexer (c:cs) | isSpace c = lexer cs 
             | isDigit c = lexNum (c:cs)
             | isAlpha c = lexWord (c:cs)
             | otherwise = error ("Erro lexico: caracter invalido '" ++ [c] ++ "'")

lexNum :: String -> [Token]
lexNum cs = case span isDigit cs of 
              (numStr, rest) -> TokNum (read numStr) : lexer rest 

-- Lê uma palavra inteira e decide se é palavra reservada ou variável
lexWord :: String -> [Token]
lexWord cs = case span isIdChar cs of 
               (word, rest) -> keyword word : lexer rest 
  where isIdChar c = isAlphaNum c || c == '_' || c == '\''

keyword :: String -> Token
keyword "true"  = TokTrue
keyword "false" = TokFalse
keyword "not"   = TokNot
keyword "if"    = TokIf
keyword "then"  = TokThen
keyword "else"  = TokElse
keyword "let"   = TokLet
keyword "in"    = TokIn
keyword "Int"   = TokTInt
keyword "Bool"  = TokTBool
keyword "fst"   = TokFst
keyword "snd"   = TokSnd
keyword w       = TokVar w
