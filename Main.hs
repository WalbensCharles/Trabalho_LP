module Main where

import Lexer
import Parser
import TypeChecker
import Interpreter

run :: String -> Expr
run = eval . typecheck . parser . lexer
runSteps :: String -> [Expr]
runSteps = execute . typecheck . parser . lexer
main :: IO ()
main = getContents >>= print . run