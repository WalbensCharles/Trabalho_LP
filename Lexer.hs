module Lexer where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)

type Id = String

data Token = TokNum Int
           | TokBool Bool
           | TokId Id
           | TokSum
           | TokMult
           | TokEqual
           | TokIf
           | TokThen
           | TokElse
           | TokLam
           | TokColon
           | TokArrow
           | TokLet
           | TokAssign
           | TokIn
           | TokComma
           | TokFst
           | TokSnd
           | TokTInt
           | TokTBool
           | TokOpenPar
           | TokClosePar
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
          | Let Id Expr Expr
          | Tuple Expr Expr
          | Fst Expr
          | Snd Expr
          deriving (Show, Eq)

data Ty = TInt
        | TBool
        | TFun Ty Ty
        | TTuple Ty Ty
        deriving (Show, Eq)

lexer :: String -> [Token]
lexer [] = []
lexer ('=':'=':cs) = TokEqual : lexer cs
lexer ('-':'>':cs) = TokArrow : lexer cs
lexer ('+':cs) = TokSum : lexer cs
lexer ('*':cs) = TokMult : lexer cs
lexer ('(':cs) = TokOpenPar : lexer cs
lexer (')':cs) = TokClosePar : lexer cs
lexer ('\\':cs) = TokLam : lexer cs
lexer (':':cs) = TokColon : lexer cs
lexer ('=':cs) = TokAssign : lexer cs
lexer (',':cs) = TokComma : lexer cs
lexer (c:cs) | isSpace c = lexer cs
             | isDigit c = lexNum (c:cs)
             | isAlpha c = lexId (c:cs)
             | otherwise = error ("Erro lexico: caracter invalido '" ++ [c] ++ "'")

lexNum :: String -> [Token]
lexNum cs = case span isDigit cs of
              (numStr, rest) -> TokNum (read numStr) : lexer rest

lexId :: String -> [Token]
lexId cs = case span isAlphaNum cs of
             ("true", rest)  -> TokBool True : lexer rest
             ("false", rest) -> TokBool False : lexer rest
             ("if", rest)    -> TokIf : lexer rest
             ("then", rest)  -> TokThen : lexer rest
             ("else", rest)  -> TokElse : lexer rest
             ("let", rest)   -> TokLet : lexer rest
             ("in", rest)    -> TokIn : lexer rest
             ("fst", rest)   -> TokFst : lexer rest
             ("snd", rest)   -> TokSnd : lexer rest
             ("Int", rest)   -> TokTInt : lexer rest
             ("Bool", rest)  -> TokTBool : lexer rest
             (idStr, rest)   -> TokId idStr : lexer rest