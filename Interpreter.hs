-- Trabalho Final de LP 2026-2: tuplas no interpretador da aula.
-- O que mudou neste arquivo (o resto é o código da aula):
--   linhas 26-40   subst: casos novos; TUPLAS nas linhas 38-40
--   linhas 43-46   eval: agora devolve Expr (o último passo do execute)
--   linhas 48-55   isValue (nova); TUPLAS na linha 54
--   linhas 72-74   step da aplicação: call-by-value (avalia o argumento antes)
--   linhas 76-116  step: casos novos (-, booleanos, relacionais, if, let)
--   linhas 117-125 TUPLAS: step de Pair, Fst e Snd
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
subst (Mult e1 e2) x v = Mult (subst e1 x v) (subst e2 x v)
subst (Equal e1 e2) x v = Equal (subst e1 x v) (subst e2 x v)
subst (If e1 e2 e3) x v = If (subst e1 x v) (subst e2 x v) (subst e3 x v)
subst (Sub e1 e2) x v = Sub (subst e1 x v) (subst e2 x v)
subst (And e1 e2) x v = And (subst e1 x v) (subst e2 x v)
subst (Or e1 e2) x v = Or (subst e1 x v) (subst e2 x v)
subst (NotEqual e1 e2) x v = NotEqual (subst e1 x v) (subst e2 x v)
subst (Lt e1 e2) x v = Lt (subst e1 x v) (subst e2 x v)
subst (Le e1 e2) x v = Le (subst e1 x v) (subst e2 x v)
subst (Gt e1 e2) x v = Gt (subst e1 x v) (subst e2 x v)
subst (Ge e1 e2) x v = Ge (subst e1 x v) (subst e2 x v)
subst (Not e) x v = Not (subst e x v)
subst (Let y e1 e2) x v 
  | x == y    = Let y (subst e1 x v) e2     -- o let redefine x, então não entra em e2
  | otherwise = Let y (subst e1 x v) (subst e2 x v)
subst (Pair e1 e2) x v = Pair (subst e1 x v) (subst e2 x v)
subst (Fst e) x v = Fst (subst e x v)
subst (Snd e) x v = Snd (subst e x v)
subst e _ _ = e 

-- Agora o resultado pode ser número, booleano, função ou tupla, então
-- eval devolve uma Expr: o último passo da execução (small-step).
eval :: Expr -> Expr 
eval e = last (execute e)

-- Valores: expressões que não reduzem mais. Um par só é valor
-- quando as duas componentes já são valores.
isValue :: Expr -> Bool 
isValue (Num _) = True 
isValue (Boolean _) = True 
isValue (Lam _ _ _) = True 
isValue (Pair e1 e2) = isValue e1 && isValue e2 
isValue _ = False 

step :: Expr -> Expr 
step (Sum (Num n1) (Num n2)) = Num (n1 + n2)
step (Sum (Num n1) e2) = 
    let e2' = step e2 
     in Sum (Num n1) e2' 
step (Sum e1 e2) = 
    let e1' = step e1 
     in Sum e1' e2 
step (Mult (Num n1) (Num n2)) = Num (n1 * n2)
step (Mult (Num n1) e2) = 
    let e2' = step e2 
     in Mult (Num n1) e2' 
step (Mult e1 e2) = 
    let e1' = step e1 
     in Mult e1' e2 
step (App (Lam x t body) arg) 
  | isValue arg = subst body x arg                -- beta-redução
  | otherwise   = App (Lam x t body) (step arg)   -- call-by-value: avalia o argumento antes
step (App e1 e2) = App (step e1) e2
step (Sub (Num n1) (Num n2)) = Num (n1 - n2)
step (Sub (Num n1) e2) = 
    let e2' = step e2 
     in Sub (Num n1) e2' 
step (Sub e1 e2) = 
    let e1' = step e1 
     in Sub e1' e2 
step (And (Boolean False) _) = Boolean False
step (And (Boolean True) e2) = e2
step (And e1 e2) = And (step e1) e2
step (Or (Boolean True) _) = Boolean True
step (Or (Boolean False) e2) = e2
step (Or e1 e2) = Or (step e1) e2
step (Not (Boolean b)) = Boolean (not b)
step (Not e) = Not (step e)
step (Equal e1 e2) 
  | not (isValue e1) = Equal (step e1) e2
  | not (isValue e2) = Equal e1 (step e2)
  | otherwise        = Boolean (e1 == e2)
step (NotEqual e1 e2) 
  | not (isValue e1) = NotEqual (step e1) e2
  | not (isValue e2) = NotEqual e1 (step e2)
  | otherwise        = Boolean (e1 /= e2)
step (Lt (Num n1) (Num n2)) = Boolean (n1 < n2)
step (Lt (Num n1) e2) = Lt (Num n1) (step e2)
step (Lt e1 e2) = Lt (step e1) e2
step (Le (Num n1) (Num n2)) = Boolean (n1 <= n2)
step (Le (Num n1) e2) = Le (Num n1) (step e2)
step (Le e1 e2) = Le (step e1) e2
step (Gt (Num n1) (Num n2)) = Boolean (n1 > n2)
step (Gt (Num n1) e2) = Gt (Num n1) (step e2)
step (Gt e1 e2) = Gt (step e1) e2
step (Ge (Num n1) (Num n2)) = Boolean (n1 >= n2)
step (Ge (Num n1) e2) = Ge (Num n1) (step e2)
step (Ge e1 e2) = Ge (step e1) e2
step (If (Boolean True) e2 _) = e2
step (If (Boolean False) _ e3) = e3
step (If e1 e2 e3) = If (step e1) e2 e3
step (Let x e1 e2) 
  | isValue e1 = subst e2 x e1
  | otherwise  = Let x (step e1) e2
-- tuplas: primeiro a componente da esquerda, depois a da direita
step (Pair e1 e2) 
  | not (isValue e1) = Pair (step e1) e2
  | not (isValue e2) = Pair e1 (step e2)
-- fst/snd só pegam a componente quando o par inteiro já é valor
step (Fst (Pair v1 v2)) | isValue v1 && isValue v2 = v1
step (Snd (Pair v1 v2)) | isValue v1 && isValue v2 = v2
step (Fst e) = Fst (step e)
step (Snd e) = Snd (step e)
step e = e 

execute :: Expr -> [Expr]
execute e | step e == e = [e] 
          | otherwise   = e : execute (step e) 