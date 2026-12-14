-- Trabalho Final de LP 2026-2: tuplas no interpretador da aula.
-- O que mudou neste arquivo (o resto é o código da aula):
--   linhas 43-48   Mult (o "Fazer para Mult" da aula)
--   linhas 52-54   Equal: agora compara Int, Bool e tuplas (exercício 5 da aula 3)
--   linhas 64-100  novos: Sub, And, Or, Not, NotEqual, <, <=, >, >= e Let
--   linhas 102-115 TUPLAS: regras de Pair, Fst e Snd
--   linhas 117-131 funções auxiliares compInt e comparavel
module TypeChecker where 

import Lexer

type Ctx = [(Id, Ty)]

lookupType :: Id -> Ctx -> Either String Ty 
lookupType x ctx = case lookup x ctx of 
  Just t -> Right t 
  Nothing -> Left $ "Variável não declarada " ++ x 

inferType :: Ctx -> Expr -> Either String Ty 
inferType _ (Num _) = Right TInt 
inferType _ (Boolean _) = Right TBool 
inferType ctx (Var x) = lookupType x ctx 
inferType ctx (Lam x tArg body) = do
  let ctx' = (x, tArg) : ctx 
  tBody <- inferType ctx' body 
  return (TFun tArg tBody)
inferType ctx (App e1 e2) = do 
    tFun <- inferType ctx e1 
    tArg <- inferType ctx e2 
    case tFun of 
      (TFun tIn tOut) -> 
        if tIn == tArg 
          then Right tOut 
          else Left $ "Tipo de argumento incorreto. Esperado: " 
                      ++ show tIn ++ " Recebido: " ++ show tArg 
      _ -> Left "Erro: Tentativa de aplicar algo que não é função."  
inferType ctx (Sum e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TInt 
      else Left "Erro: Soma exige dois inteiros"
inferType ctx (Mult e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TInt 
      else Left "Erro: Multiplicação exige dois inteiros"
inferType ctx (Equal e1 e2) = do 
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2 
    if t1 == t2 && comparavel t1 
      then Right TBool 
      else Left "Erro: Comparação exige dois valores do mesmo tipo (sem funções)"
inferType ctx (If e1 e2 e3) = do 
    tCond <- inferType ctx e1 
    tThen <- inferType ctx e2 
    tElse <- inferType ctx e3 
    if tCond /= TBool 
      then Left "Erro: a condição do 'if' deve ser Booleana"
      else if tThen /= tElse 
             then Left "Erro: Ramos do 'if' devem ter o mesmo tipo"
             else Right tThen 
inferType ctx (Sub e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TInt 
      else Left "Erro: Subtração exige dois inteiros"
inferType ctx (And e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TBool && t2 == TBool 
      then Right TBool 
      else Left "Erro: && exige dois booleanos"
inferType ctx (Or e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TBool && t2 == TBool 
      then Right TBool 
      else Left "Erro: || exige dois booleanos"
inferType ctx (Not e) = do 
    t <- inferType ctx e 
    if t == TBool 
      then Right TBool 
      else Left "Erro: not exige um booleano"
inferType ctx (NotEqual e1 e2) = do 
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2 
    if t1 == t2 && comparavel t1 
      then Right TBool 
      else Left "Erro: Comparação exige dois valores do mesmo tipo (sem funções)"
inferType ctx (Lt e1 e2) = compInt ctx e1 e2
inferType ctx (Le e1 e2) = compInt ctx e1 e2
inferType ctx (Gt e1 e2) = compInt ctx e1 e2
inferType ctx (Ge e1 e2) = compInt ctx e1 e2
-- let x = e1 in e2: o tipo de e1 entra no contexto para checar e2
inferType ctx (Let x e1 e2) = do 
    t1 <- inferType ctx e1 
    inferType ((x, t1) : ctx) e2 
-- tuplas
inferType ctx (Pair e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    return (TPair t1 t2)
inferType ctx (Fst e) = do 
    t <- inferType ctx e 
    case t of 
      (TPair t1 _) -> Right t1 
      _ -> Left $ "Erro: fst exige uma tupla. Recebido: " ++ show t 
inferType ctx (Snd e) = do 
    t <- inferType ctx e 
    case t of 
      (TPair _ t2) -> Right t2 
      _ -> Left $ "Erro: snd exige uma tupla. Recebido: " ++ show t 

-- <, <=, > e >= recebem dois inteiros e devolvem um booleano
compInt :: Ctx -> Expr -> Expr -> Either String Ty 
compInt ctx e1 e2 = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TBool 
      else Left "Erro: <, <=, > e >= exigem dois inteiros"

-- == e != valem para Int, Bool e tuplas desses tipos. Funções não se comparam.
comparavel :: Ty -> Bool 
comparavel TInt = True 
comparavel TBool = True 
comparavel (TPair t1 t2) = comparavel t1 && comparavel t2 
comparavel _ = False 

typecheck :: Expr -> Expr 
typecheck e = case inferType [] e of 
                Right _  -> e 
                Left err -> error ("Type error: " ++ err)
