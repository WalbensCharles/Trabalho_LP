module TypeChecker where

import Lexer

type Ctx = [(Id, Ty)]

lookupType :: Id -> Ctx -> Either String Ty
lookupType x ctx = case lookup x ctx of
  Just t  -> Right t
  Nothing -> Left $ "Variavel nao declarada: " ++ x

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
                    ++ show tIn ++ ", Recebido: " ++ show tArg
    _ -> Left "Erro: Tentativa de aplicar algo que nao e funcao."

inferType ctx (Let x e1 e2) = do
  t1 <- inferType ctx e1
  let ctx' = (x, t1) : ctx
  inferType ctx' e2

inferType ctx (Sum e1 e2) = do
  t1 <- inferType ctx e1
  t2 <- inferType ctx e2
  if t1 == TInt && t2 == TInt
    then Right TInt
    else Left "Erro: Soma exige dois inteiros."

inferType ctx (Mult e1 e2) = do
  t1 <- inferType ctx e1
  t2 <- inferType ctx e2
  if t1 == TInt && t2 == TInt
    then Right TInt
    else Left "Erro: Multiplicacao exige dois inteiros."

inferType ctx (Equal e1 e2) = do
  t1 <- inferType ctx e1
  t2 <- inferType ctx e2
  if t1 == t2 && (t1 == TInt || t1 == TBool)
    then Right TBool
    else Left "Erro: Igualdade exige dois operandos do mesmo tipo (Int ou Bool)."

inferType ctx (If e1 e2 e3) = do
  tCond <- inferType ctx e1
  tThen <- inferType ctx e2
  tElse <- inferType ctx e3
  if tCond /= TBool
    then Left "Erro: A condicao do 'if' deve ser Booleana."
    else if tThen /= tElse
           then Left $ "Erro: Ramos do 'if' devem ter o mesmo tipo. Then: "
                       ++ show tThen ++ ", Else: " ++ show tElse
           else Right tThen

inferType ctx (Tuple e1 e2) = do
  t1 <- inferType ctx e1
  t2 <- inferType ctx e2
  return (TTuple t1 t2)

inferType ctx (Fst e) = do
  t <- inferType ctx e
  case t of
    (TTuple t1 _) -> Right t1
    _             -> Left $ "Erro: 'fst' exige uma tupla, mas recebeu: " ++ show t

inferType ctx (Snd e) = do
  t <- inferType ctx e
  case t of
    (TTuple _ t2) -> Right t2
    _             -> Left $ "Erro: 'snd' exige uma tupla, mas recebeu: " ++ show t

typecheck :: Expr -> Expr
typecheck e = case inferType [] e of
                Right _  -> e
                Left err -> error ("Type error: " ++ err)