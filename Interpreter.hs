module Interpreter where

import Lexer
import Parser

isValue :: Expr -> Bool
isValue (Num _)      = True
isValue (Boolean _)  = True
isValue (Lam _ _ _)  = True
isValue (Tuple e1 e2) = isValue e1 && isValue e2
isValue _            = False

subst :: Expr -> Id -> Expr -> Expr
subst (Var y) x v
  | x == y    = v
  | otherwise = Var y
subst (App e1 e2) x v = App (subst e1 x v) (subst e2 x v)
subst (Lam y t body) x v
  | x == y    = Lam y t body
  | otherwise = Lam y t (subst body x v)
subst (Let y e1 e2) x v
  | x == y    = Let y (subst e1 x v) e2
  | otherwise = Let y (subst e1 x v) (subst e2 x v)
subst (Sum e1 e2) x v   = Sum (subst e1 x v) (subst e2 x v)
subst (Mult e1 e2) x v  = Mult (subst e1 x v) (subst e2 x v)
subst (Equal e1 e2) x v = Equal (subst e1 x v) (subst e2 x v)
subst (If e1 e2 e3) x v = If (subst e1 x v) (subst e2 x v) (subst e3 x v)
subst (Tuple e1 e2) x v = Tuple (subst e1 x v) (subst e2 x v)
subst (Fst e) x v       = Fst (subst e x v)
subst (Snd e) x v       = Snd (subst e x v)
subst e _ _             = e

step :: Expr -> Expr
step (Sum (Num n1) (Num n2)) = Num (n1 + n2)
step (Sum (Num n1) e2)       = Sum (Num n1) (step e2)
step (Sum e1 e2)             = Sum (step e1) e2

step (Mult (Num n1) (Num n2)) = Num (n1 * n2)
step (Mult (Num n1) e2)       = Mult (Num n1) (step e2)
step (Mult e1 e2)             = Mult (step e1) e2

step (Equal (Num n1) (Num n2))         = Boolean (n1 == n2)
step (Equal (Boolean b1) (Boolean b2)) = Boolean (b1 == b2)
step (Equal v1 e2) | isValue v1        = Equal v1 (step e2)
step (Equal e1 e2)                     = Equal (step e1) e2

step (If (Boolean True) e2 _)  = e2
step (If (Boolean False) _ e3) = e3
step (If e1 e2 e3)             = If (step e1) e2 e3

step (App (Lam x _ body) v2) | isValue v2 = subst body x v2
step (App v1 e2)             | isValue v1 = App v1 (step e2)
step (App e1 e2)                          = App (step e1) e2

step (Let x v1 e2) | isValue v1 = subst e2 x v1
step (Let x e1 e2)              = Let x (step e1) e2

step (Tuple v1 e2) | isValue v1 = Tuple v1 (step e2)
step (Tuple e1 e2)              = Tuple (step e1) e2

step (Fst (Tuple v1 v2)) | isValue v1 && isValue v2 = v1
step (Fst e)                                        = Fst (step e)

step (Snd (Tuple v1 v2)) | isValue v1 && isValue v2 = v2
step (Snd e)                                        = Snd (step e)

step e = e

execute :: Expr -> [Expr]
execute e | step e == e = [e]
          | otherwise   = e : execute (step e)

eval :: Expr -> Expr
eval e = last (execute e)